;;; bangumi.el --- Your collection on Bangumi (bgm.tv)  -*- lexical-binding: t; -*-

;;; Commentary:

;; `bangumi' lists your collection on Bangumi (https://bgm.tv): what you
;; watch, want to watch, have watched, and so on.  From the list you can
;; change the status, rating, comment and tags of a subject, and mark
;; episodes as watched.  Press `?' there for a menu.
;;
;; The functions `bangumi-request' and `bangumi-get-…'/`bangumi-update-…'
;; wrap the API (https://bangumi.github.io/api/).
;;
;; It needs an access token from https://next.bgm.tv/demo/access-token in
;; auth-source, as in ~/.authinfo:
;;
;;     machine api.bgm.tv login apikey password TOKEN
;;
;; Discussions of subjects and groups, comments on subjects and episodes,
;; and reviews can be read with `bangumi-topics', `bangumi-groups',
;; `bangumi-comments', `bangumi-episode-comments' and `bangumi-reviews'.
;; They come from the newer API of next.bgm.tv, which is the private API
;; of that site and may change.
;;
;; TODO: A Gnus backend (nnbangumi) for discussions, with groups, topics
;; as threads and replies as followups, so that they are read like news.
;; Posting is left out for now: the API requires a Cloudflare Turnstile
;; token for every post, which only a browser can get.

;;; Code:

(require 'auth-source)
(require 'url)
(require 'url-http)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)

(defgroup bangumi nil
  "Your collection on Bangumi."
  :group 'applications)

(defcustom bangumi-api-server "https://api.bgm.tv"
  "The server of the API."
  :type 'string)

(defcustom bangumi-next-server "https://next.bgm.tv"
  "The server of the newer API, for discussions and comments.
It takes the same token as `bangumi-api-server'."
  :type 'string)

(defcustom bangumi-web-server "https://bgm.tv"
  "The server of the web site, for opening pages."
  :type 'string)

(defcustom bangumi-user-agent "bangumi.el (GNU Emacs)"
  "The User-Agent of requests.  Bangumi asks that every client sets one."
  :type 'string)

(defcustom bangumi-default-subject-type 'anime
  "The type of subjects that `bangumi' lists first."
  :type '(choice (const book) (const anime) (const music) (const game)
                 (const real)))

(defcustom bangumi-default-collection-type 'doing
  "The status of subjects that `bangumi' lists first, or nil for all."
  :type '(choice (const wish) (const done) (const doing) (const on-hold)
                 (const dropped) (const :tag "All" nil)))

(defcustom bangumi-show-detail t
  "Whether `bangumi' shows the details of the subject at point beside it."
  :type 'boolean)

(defcustom bangumi-detail-width 52
  "Width of the window with the details of a subject."
  :type 'natnum)

(defcustom bangumi-cover-size '(26 . 18)
  "Maximum size of covers in a terminal, as (COLUMNS . LINES).
In a graphical frame, the cover is as wide as 7 times COLUMNS pixels."
  :type '(cons natnum natnum))

(defface bangumi-detail-title '((t :inherit bold :height 1.2))
  "Face for the title in the details of a subject.")

(defface bangumi-detail-label '((t :inherit shadow))
  "Face for labels in the details of a subject.")

(defface bangumi-done '((t :inherit success))
  "Face for episodes that were watched.")

(defface bangumi-dropped '((t :inherit shadow :strike-through t))
  "Face for episodes that were dropped.")

;;;; Types

(defconst bangumi-subject-types
  '((book . 1) (anime . 2) (music . 3) (game . 4) (real . 6))
  "Types of subjects and their numbers in the API.")

(defconst bangumi-collection-types
  '((wish . 1) (done . 2) (doing . 3) (on-hold . 4) (dropped . 5))
  "Statuses of subjects in a collection and their numbers in the API.")

(defconst bangumi-episode-collection-types
  '((none . 0) (wish . 1) (done . 2) (dropped . 3))
  "Statuses of episodes and their numbers in the API.")

(defconst bangumi--episode-prefixes
  '((0 . "") (1 . "SP") (2 . "OP") (3 . "ED") (4 . "PV") (5 . "MAD") (6 . "Other"))
  "Prefixes for the numbers of episodes, by the type of episode.")

(defun bangumi--number (alist symbol)
  "Return the number of SYMBOL in ALIST."
  (or (alist-get symbol alist) (error "Unknown type: %s" symbol)))

(defun bangumi--symbol (alist number)
  "Return the symbol for NUMBER in ALIST."
  (car (rassq number alist)))

(defun bangumi--collection-label (type)
  "Return a label for TYPE, a symbol of `bangumi-collection-types'."
  (pcase type
    ('wish "Wish") ('done "Done") ('doing "Doing")
    ('on-hold "On hold") ('dropped "Dropped") ('nil "All")))

(defun bangumi--read-collection-type (prompt &optional allow-all)
  "Read a status with PROMPT.  If ALLOW-ALL, \"All\" is nil."
  (let* ((types (append (mapcar #'car bangumi-collection-types)
                        (and allow-all '(nil))))
         (labels (mapcar (lambda (type)
                           (cons (bangumi--collection-label type) type))
                         types)))
    (cdr (assoc (completing-read prompt labels nil t) labels))))

;;;; API

(defun bangumi--host ()
  "Return the host of the API, for auth-source."
  (url-host (url-generic-parse-url bangumi-api-server)))

(defun bangumi--token ()
  "Return the access token from auth-source, or nil if there is none.
Only public data can be read without one."
  (auth-source-pick-first-password :host (bangumi--host) :user "apikey"))

(defun bangumi--response ()
  "Return the response in the current buffer, as made by `url-retrieve'.
That is a cons of the HTTP status and the JSON of the body as an alist,
or nil if the body is empty or not JSON."
  (goto-char (or (bound-and-true-p url-http-end-of-headers) (point-min)))
  (let ((text (decode-coding-string
               (buffer-substring-no-properties (point) (point-max)) 'utf-8)))
    (cons (bound-and-true-p url-http-response-status)
          (and (not (string-blank-p text))
               (ignore-errors
                 (json-parse-string text :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil))))))

(defun bangumi--check (response)
  "Return the JSON of RESPONSE, or signal an error if it failed."
  (pcase-let ((`(,status . ,json) response))
    (when (eql status 401)
      ;; Read the token again next time, in case it was changed.
      (auth-source-forget+ :host (bangumi--host)))
    (if (and status (<= 200 status 299))
        json
      (error "Bangumi: %s"
             (cond ((eql status 401)
                    (format "%s.  Get a token from \
https://next.bgm.tv/demo/access-token and put \"machine %s login apikey \
password TOKEN\" in auth-source"
                            (or (and (consp json) (alist-get 'description json))
                                "Unauthorized")
                            (bangumi--host)))
                   ((and (consp json) (alist-get 'description json))
                    (format "%s (HTTP %s)" (alist-get 'description json) status))
                   (status (format "HTTP %s" status))
                   (t "no response"))))))

(defun bangumi--bytes (string)
  "Return STRING as UTF-8 bytes.
The `url' library sends the request as one string, which must not be
multibyte; strings read from a file with non-ASCII text are, even when
they are ASCII."
  (if (multibyte-string-p string) (encode-coding-string string 'utf-8) string))

(cl-defun bangumi-request (method path &key params body then server)
  "Call the API with METHOD, a symbol like `get', on PATH.
PARAMS is an alist of query parameters; those that are nil are left
out.  BODY is sent as JSON; it is given to `json-serialize', so arrays
must be vectors.  Return the response as an alist, or nil if it is
empty.  If THEN is non-nil, call it with the response instead,
asynchronously.  SERVER is `bangumi-api-server' by default.  This
uses the built-in `url' library."
  (let* ((query (seq-filter #'cdr params))
         (url (concat (or server bangumi-api-server) path
                      (and query
                           (concat "?" (url-build-query-string
                                        (mapcar (lambda (param)
                                                  (list (car param) (cdr param)))
                                                query))))))
         (url (bangumi--bytes url))
         (url-request-method (bangumi--bytes (upcase (symbol-name method))))
         (token (bangumi--token))
         (url-request-extra-headers
          (mapcar (lambda (header)
                    (cons (bangumi--bytes (car header))
                          (bangumi--bytes (cdr header))))
                  `(,@(and token `(("Authorization" . ,(concat "Bearer " token))))
                    ("Accept" . "application/json")
                    ,@(and body '(("Content-Type" . "application/json"))))))
         (url-request-data (and body (bangumi--bytes (json-serialize body))))
         (url-user-agent (bangumi--bytes bangumi-user-agent))
         ;; On 401, report it instead of asking for a password.
         (url-request-noninteractive t))
    (if then
        (url-retrieve
         url
         (lambda (_status)
           (let ((response (bangumi--response)))
             (kill-buffer)
             (condition-case error
                 (funcall then (bangumi--check response))
               (error (message "%s" (error-message-string error))))))
         nil t t)
      (let ((buffer (url-retrieve-synchronously url t t 30)))
        (unless buffer
          (error "Bangumi: no response from %s" bangumi-api-server))
        (bangumi--check (with-current-buffer buffer
                          (prog1 (bangumi--response)
                            (kill-buffer))))))))

(defvar bangumi--username nil
  "The name of the user, once known.")

(defun bangumi-get-me ()
  "Return the user who owns the token."
  (bangumi-request 'get "/v0/me"))

(defun bangumi--username ()
  "Return the name of the user who owns the token."
  (or bangumi--username
      (setq bangumi--username (alist-get 'username (bangumi-get-me)))))

(defun bangumi-get-subject (subject-id)
  "Return the subject SUBJECT-ID."
  (bangumi-request 'get (format "/v0/subjects/%d" subject-id)))

(defun bangumi-get-calendar ()
  "Return what airs on each day of the week."
  (bangumi-request 'get "/calendar"))

(defun bangumi-search (keyword &optional subject-type)
  "Return subjects that match KEYWORD, of SUBJECT-TYPE if non-nil."
  (alist-get 'data
             (bangumi-request
              'post "/v0/search/subjects"
              :params '((limit . 25))
              :body `((keyword . ,keyword)
                      ,@(and subject-type
                             `((filter (type . [,(bangumi--number
                                                   bangumi-subject-types
                                                   subject-type)]))))))))

(cl-defun bangumi--fetch-pages (path params then &key server max (limit 50))
  "Call THEN with all items of the paged list at PATH with PARAMS.
The items are fetched LIMIT at a time, asynchronously, from SERVER as
in `bangumi-request'.  If MAX is non-nil, stop after that many."
  (let ((found nil))
    (cl-labels
        ((fetch (offset)
           (bangumi-request
            'get path
            :server server
            :params `(,@params (limit . ,limit) (offset . ,offset))
            :then (lambda (response)
                    (setq found (append found (alist-get 'data response)))
                    (if (and (< (+ offset limit) (or (alist-get 'total response) 0))
                             (or (null max) (< (+ offset limit) max)))
                        (fetch (+ offset limit))
                      (funcall then found))))))
      (fetch 0))))

(defun bangumi-get-collections (subject-type collection-type then)
  "Call THEN with the collection of SUBJECT-TYPE and COLLECTION-TYPE.
COLLECTION-TYPE nil means all.  THEN gets a list of collections."
  (bangumi--fetch-pages
   (format "/v0/users/%s/collections" (url-hexify-string (bangumi--username)))
   `((subject_type . ,(bangumi--number bangumi-subject-types subject-type))
     (type . ,(and collection-type
                   (bangumi--number bangumi-collection-types collection-type))))
   then))

(defun bangumi-browse-subjects (subject-type year month then)
  "Call THEN with the subjects of SUBJECT-TYPE that started in YEAR and MONTH."
  (bangumi--fetch-pages
   "/v0/subjects"
   `((type . ,(bangumi--number bangumi-subject-types subject-type))
     (year . ,year) (month . ,month) (sort . "rank"))
   then))

(defun bangumi-get-collection (subject-id)
  "Return the collection of SUBJECT-ID, or nil if it is not collected."
  (condition-case nil
      (bangumi-request 'get (format "/v0/users/%s/collections/%d"
                                    (url-hexify-string (bangumi--username))
                                    subject-id))
    (error nil)))

(defun bangumi-update-collection (subject-id &rest fields)
  "Add SUBJECT-ID to the collection or change it, with FIELDS.
FIELDS is a plist of :type (a symbol of `bangumi-collection-types'),
:rate (0 to 10, 0 for none), :comment, :tags (a list of strings),
:private, :ep_status and :vol_status (for books)."
  (let (body)
    (cl-loop for (key value) on fields by #'cddr
             do (push (cons (intern (substring (symbol-name key) 1))
                            (pcase key
                              (:type (bangumi--number bangumi-collection-types
                                                      value))
                              (:tags (vconcat value))
                              (:private (if value t :false))
                              (_ value)))
                      body))
    (bangumi-request 'post (format "/v0/users/-/collections/%d" subject-id)
                     :body (nreverse body))))

(defun bangumi-get-episodes (subject-id)
  "Return the episodes of SUBJECT-ID with their status, in order.
Each is an alist with `episode' and `type', the status."
  (let ((offset 0) (limit 100) episodes total)
    (while (progn
             (let ((response (bangumi-request
                              'get (format "/v0/users/-/collections/%d/episodes"
                                           subject-id)
                              :params `((limit . ,limit) (offset . ,offset)))))
               (setq episodes (append episodes (alist-get 'data response))
                     total (or (alist-get 'total response) 0)
                     offset (+ offset limit)))
             (< offset total)))
    episodes))

(defun bangumi-update-episodes (subject-id episode-ids type)
  "Set the status of EPISODE-IDS of SUBJECT-ID to TYPE.
TYPE is a symbol of `bangumi-episode-collection-types'."
  (when episode-ids
    (bangumi-request 'patch (format "/v0/users/-/collections/%d/episodes"
                                    subject-id)
                     :body `((episode_id . ,(vconcat episode-ids))
                             (type . ,(bangumi--number
                                       bangumi-episode-collection-types type))))))

;;;; Helpers

(defun bangumi--title (subject)
  "Return the title of SUBJECT, in Chinese if it has one."
  (let ((cn (or (alist-get 'name_cn subject) (alist-get 'nameCN subject))))
    (if (and cn (not (string-empty-p cn))) cn (alist-get 'name subject))))

(defun bangumi--episodic-p (collection)
  "Return non-nil if the progress of COLLECTION is kept per episode.
For books, it is the number of chapters and volumes read instead."
  (memq (bangumi--symbol bangumi-subject-types
                         (alist-get 'subject_type collection))
        '(anime real)))

(defun bangumi--main-episodes (episodes)
  "Return the main EPISODES, not specials, openings and so on."
  (seq-filter (lambda (episode)
                (eql (alist-get 'type (alist-get 'episode episode)) 0))
              episodes))

(defun bangumi--episode-done-p (episode)
  "Return non-nil if EPISODE was watched."
  (eql (alist-get 'type episode)
       (bangumi--number bangumi-episode-collection-types 'done)))

(defun bangumi--progress (collection)
  "Return the progress of COLLECTION, like \"3/12\"."
  (let* ((subject (alist-get 'subject collection))
         (eps (alist-get 'eps subject)))
    (if (eq (bangumi--symbol bangumi-subject-types
                             (alist-get 'subject_type collection))
            'book)
        (format "%d/%s" (or (alist-get 'vol_status collection) 0)
                (let ((volumes (alist-get 'volumes subject)))
                  (if (and volumes (> volumes 0)) volumes "?")))
      (format "%d/%s" (or (alist-get 'ep_status collection) 0)
              (if (and eps (> eps 0)) eps "?")))))

(defun bangumi--date (string)
  "Return the date in STRING, an ISO time, or \"\"."
  (if (and string (>= (length string) 10)) (substring string 0 10) ""))

;;;; The list of the collection

(defvar-local bangumi--subject-type nil
  "The type of subjects listed.")
(defvar-local bangumi--collection-type nil
  "The status of subjects listed, or nil for all.")
(defvar bangumi--detail-hidden nil
  "Non-nil if the details were hidden with `bangumi-toggle-detail'.")

(defvar-local bangumi--source nil
  "What the list shows: nil for your collection, `airing' for what airs
this week, or (season YEAR MONTH) for subjects that started then.")

(defvar-local bangumi--collections nil
  "Hash table from the IDs of the subjects listed to their collections.")

(defun bangumi--entry (collection)
  "Return the line of the list for COLLECTION.
A subject that is not collected has no `type'."
  (let* ((subject (alist-get 'subject collection))
         (rate (alist-get 'rate collection))
         (score (alist-get 'score subject))
         (type (alist-get 'type collection)))
    (list (alist-get 'subject_id collection)
          (vector (bangumi--title subject)
                  (if type
                      (bangumi--collection-label
                       (bangumi--symbol bangumi-collection-types type))
                    "")
                  (if type
                      (bangumi--progress collection)
                    (let ((eps (alist-get 'eps subject)))
                      (if (and eps (> eps 0)) (format "-/%d" eps) "")))
                  (if (and rate (> rate 0)) (number-to-string rate) "")
                  (if (and score (> score 0)) (format "%.1f" score) "")
                  (or (alist-get 'date subject) "")
                  (pcase bangumi--source
                    ('airing (or (alist-get 'weekday collection) ""))
                    (`(season . ,_)
                     (let ((rank (alist-get 'rank subject)))
                       (if (and rank (> rank 0)) (number-to-string rank) "")))
                    (_ (bangumi--date (alist-get 'updated_at collection))))))))

(defun bangumi--sort-numbers (column)
  "Return a predicate that sorts the list by the number at the start of COLUMN."
  (lambda (a b)
    (< (string-to-number (aref (cadr a) column))
       (string-to-number (aref (cadr b) column)))))

(defvar-keymap bangumi-mode-map
  :parent tabulated-list-mode-map
  "RET" #'bangumi-browse
  "E"   #'bangumi-episodes
  "D"   #'bangumi-topics
  "C"   #'bangumi-comments
  "R"   #'bangumi-reviews
  "v"   #'bangumi-toggle-detail
  "s"   #'bangumi-set-status
  "r"   #'bangumi-rate
  "c"   #'bangumi-comment
  "t"   #'bangumi-set-tags
  "+"   #'bangumi-watch-next
  "-"   #'bangumi-unwatch-last
  "e"   #'bangumi-set-progress
  "f"   #'bangumi-filter-status
  "T"   #'bangumi-filter-type
  "a"   #'bangumi-add
  "?"   #'bangumi-menu)

(define-derived-mode bangumi-mode tabulated-list-mode "Bangumi"
  "Major mode for your collection on Bangumi.

\\{bangumi-mode-map}"
  :interactive nil
  (setq tabulated-list-padding 2)
  (setq-local revert-buffer-function #'bangumi--revert)
  (add-hook 'post-command-hook #'bangumi--detail-follow nil t)
  (tabulated-list-init-header))

(defun bangumi--setup (source)
  "Set up the list to show SOURCE, as in `bangumi--source'."
  (setq bangumi--source source
        bangumi--collections (make-hash-table))
  (let ((last (pcase source
                ('airing '("Day" 4 bangumi--sort-weekdays))
                (`(season . ,_) `("Rank" 5 ,(bangumi--sort-numbers 6)
                                  :right-align t))
                (_ '("Updated" 10 t)))))
    (setq tabulated-list-format
          (vector '("Title" 40 t)
                  '("Status" 8 t)
                  `("Progress" 8 ,(bangumi--sort-numbers 2) :right-align t)
                  `("Rate" 4 ,(bangumi--sort-numbers 3) :right-align t)
                  `("Score" 5 ,(bangumi--sort-numbers 4) :right-align t)
                  '("Aired" 10 t)
                  last)
          tabulated-list-sort-key
          (pcase source
            ('airing '("Day"))
            (`(season . ,_) '("Score" . t))
            (_ '("Updated" . t)))))
  (tabulated-list-init-header))

(defconst bangumi--weekdays ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"])

(defun bangumi--sort-weekdays (a b)
  "Return non-nil if A airs earlier in the week than B."
  (cl-flet ((day (entry) (or (seq-position bangumi--weekdays (aref (cadr entry) 6))
                             7)))
    (< (day a) (day b))))

(defun bangumi--season-name (year month)
  "Return the name of the season that starts in MONTH of YEAR."
  (format "%d %s" year (pcase month
                         (1 "Winter") (4 "Spring") (7 "Summer") (10 "Autumn"))))

(defun bangumi--update-mode-name ()
  "Show what is listed in the mode line."
  (setq mode-name
        (pcase bangumi--source
          ('airing "Bangumi[Airing]")
          (`(season ,year ,month)
           (format "Bangumi[%s]" (bangumi--season-name year month)))
          (_ (format "Bangumi[%s %s]"
                     (bangumi--collection-label bangumi--collection-type)
                     bangumi--subject-type))))
  (force-mode-line-update))

(defun bangumi--subject-collection (subject &rest extra)
  "Return a collection for SUBJECT that is not collected.
SUBJECT is as returned by browsing or the calendar; make it look like
the subjects in collections.  EXTRA is added to the collection."
  (let ((rating (alist-get 'rating subject)))
    `((subject_id . ,(alist-get 'id subject))
      (subject_type . ,(alist-get 'type subject))
      ,@extra
      (subject (score . ,(alist-get 'score rating))
               (rank . ,(or (alist-get 'rank subject) (alist-get 'rank rating)))
               (collection_total . ,(or (alist-get 'total rating)
                                        (alist-get 'total (alist-get 'collection subject))))
               (date . ,(or (alist-get 'date subject) (alist-get 'air_date subject)))
               (eps . ,(or (alist-get 'eps subject) (alist-get 'total_episodes subject)))
               (short_summary . ,(let ((summary (or (alist-get 'summary subject) "")))
                                   (truncate-string-to-width summary 400 nil nil "…")))
               ,@subject))))

(defun bangumi--fetch-source (then)
  "Call THEN with the collections to list for `bangumi--source'.
For subjects of a season or the week, also fetch your collection, so
that those that you collected show your status and progress."
  (pcase bangumi--source
    ('nil (bangumi-get-collections bangumi--subject-type bangumi--collection-type
                                   then))
    (source
     (bangumi-get-collections
      'anime nil
      (lambda (mine)
        (let ((index (make-hash-table)))
          (dolist (collection mine)
            (puthash (alist-get 'subject_id collection) collection index))
          (cl-flet ((merge (subject &rest extra)
                      (let ((collection (gethash (alist-get 'id subject) index)))
                        (if collection
                            (append extra collection)
                          (apply #'bangumi--subject-collection subject extra)))))
            (pcase source
              ('airing
               (funcall then
                        (cl-loop for day in (bangumi-get-calendar)
                                 for name = (alist-get 'en (alist-get 'weekday day))
                                 append (mapcar (lambda (subject)
                                                  (merge subject `(weekday . ,name)))
                                                (alist-get 'items day)))))
              (`(season ,year ,month)
               (let ((months (list month (+ month 1) (+ month 2)))
                     (found nil))
                 (cl-labels
                     ((next ()
                        (if (null months)
                            (funcall then (mapcar #'merge found))
                          (bangumi-browse-subjects
                           'anime year (pop months)
                           (lambda (subjects)
                             (setq found (append found subjects))
                             (next))))))
                   (next))))))))))))

(defun bangumi--revert (&rest _)
  "Fetch what is listed again and list it."
  (let ((buffer (current-buffer)))
    (bangumi--update-mode-name)
    (message "Fetching from Bangumi…")
    (bangumi--fetch-source
     (lambda (collections)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq bangumi--collections (make-hash-table))
           (dolist (collection collections)
             (puthash (alist-get 'subject_id collection) collection
                      bangumi--collections))
           (bangumi--render)
           (message "Fetching from Bangumi…done (%d)"
                    (length collections))))))))

(defun bangumi--render ()
  "List the collections, keeping the point on the same subject."
  (setq tabulated-list-entries
        (mapcar #'bangumi--entry (hash-table-values bangumi--collections)))
  (tabulated-list-print t)
  (bangumi--detail-update t))

;;;###autoload
(defun bangumi (&optional subject-type collection-type)
  "List your collection on Bangumi.
With a prefix argument, ask for SUBJECT-TYPE and COLLECTION-TYPE.
Otherwise, list `bangumi-default-collection-type' of
`bangumi-default-subject-type'."
  (interactive
   (and current-prefix-arg
        (list (intern (completing-read "Type: " bangumi-subject-types nil t))
              (bangumi--read-collection-type "Status: " t))))
  (bangumi--show
   "*Bangumi*" nil
   (lambda ()
     (unless bangumi--subject-type
       (setq bangumi--subject-type bangumi-default-subject-type
             bangumi--collection-type bangumi-default-collection-type))
     (when subject-type
       (setq bangumi--subject-type subject-type
             bangumi--collection-type collection-type)))))

(defun bangumi--show (name source &optional setup)
  "Show the list called NAME of SOURCE, after calling SETUP in it."
  (with-current-buffer (get-buffer-create name)
    (unless (derived-mode-p 'bangumi-mode)
      (bangumi-mode)
      (bangumi--setup source))
    (when setup
      (funcall setup))
    (revert-buffer)
    (pop-to-buffer-same-window (current-buffer))
    (when (and bangumi-show-detail (not bangumi--detail-hidden))
      (bangumi--detail-window t))))

(defun bangumi--current-season ()
  "Return the current season as (YEAR MONTH)."
  (let ((now (decode-time)))
    (list (decoded-time-year now)
          (1+ (* 3 (/ (1- (decoded-time-month now)) 3))))))

(defun bangumi--read-season ()
  "Read a season, and return it as (YEAR MONTH)."
  (pcase-let* ((`(,year ,month) (bangumi--current-season))
               (seasons nil))
    ;; From the next season back over ten years.
    (let ((y year) (m (+ month 3)))
      (when (> m 10) (setq m 1 y (1+ y)))
      (dotimes (_ 42)
        (push (cons (bangumi--season-name y m) (list y m)) seasons)
        (setq m (- m 3))
        (when (< m 1) (setq m 10 y (1- y)))))
    (setq seasons (nreverse seasons))
    (cdr (assoc (completing-read "Season: " seasons nil t nil nil
                                 (bangumi--season-name year month))
                seasons))))

;;;###autoload
(defun bangumi-season (year month)
  "List the anime that started airing in the season of YEAR and MONTH.
Interactively, ask for the season; the default is the current one."
  (interactive (bangumi--read-season))
  (bangumi--show (format "*Bangumi: %s*" (bangumi--season-name year month))
                 `(season ,year ,month)))

;;;###autoload
(defun bangumi-airing ()
  "List the anime that air this week, by weekday."
  (interactive)
  (bangumi--show "*Bangumi: Airing*" 'airing))

(defun bangumi--collection-at-point ()
  "Return the collection at point."
  (or (and bangumi--collections
           (gethash (tabulated-list-get-id) bangumi--collections))
      (user-error "No subject here")))

(defun bangumi--refresh-subject (subject-id)
  "Fetch the collection of SUBJECT-ID again and show it in the lists."
  (let ((collection (bangumi-get-collection subject-id)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'bangumi-mode) bangumi--collections)
          (let ((old (gethash subject-id bangumi--collections)))
            (cond (collection
                   (when (or old (null bangumi--source))
                     (puthash subject-id
                              ;; Keep the weekday of the calendar.
                              (append (and (alist-get 'weekday old)
                                           `((weekday . ,(alist-get 'weekday old))))
                                      collection)
                              bangumi--collections)))
                  ((null bangumi--source)
                   (remhash subject-id bangumi--collections)))
            (bangumi--render)))))))

(defun bangumi-set-status (type)
  "Set the status of the subject at point to TYPE."
  (interactive (list (bangumi--read-collection-type "Status: ")) bangumi-mode)
  (let ((id (alist-get 'subject_id (bangumi--collection-at-point))))
    (bangumi-update-collection id :type type)
    (bangumi--refresh-subject id)
    (message "Status: %s" (bangumi--collection-label type))))

(defun bangumi-rate (rate)
  "Rate the subject at point with RATE, from 1 to 10, or 0 for none."
  (interactive
   (list (let ((rate (read-number "Rate (0 for none): "
                                  (alist-get 'rate (bangumi--collection-at-point)))))
           (if (<= 0 rate 10) rate (user-error "The rate must be from 0 to 10"))))
   bangumi-mode)
  (let ((id (alist-get 'subject_id (bangumi--collection-at-point))))
    (bangumi-update-collection id :rate rate)
    (bangumi--refresh-subject id)))

(defun bangumi-comment (comment)
  "Set the comment on the subject at point to COMMENT."
  (interactive
   (list (read-string "Comment: "
                      (alist-get 'comment (bangumi--collection-at-point))))
   bangumi-mode)
  (let ((id (alist-get 'subject_id (bangumi--collection-at-point))))
    (bangumi-update-collection id :comment comment)
    (bangumi--refresh-subject id)))

(defun bangumi-set-tags (tags)
  "Set the tags of the subject at point to TAGS, a list of strings."
  (interactive
   (let ((collection (bangumi--collection-at-point)))
     (list (completing-read-multiple
            "Tags: "
            (mapcar (lambda (tag) (alist-get 'name tag))
                    (alist-get 'tags (alist-get 'subject collection)))
            nil nil
            (string-join (alist-get 'tags collection) ","))))
   bangumi-mode)
  (let ((id (alist-get 'subject_id (bangumi--collection-at-point))))
    (bangumi-update-collection id :tags tags)
    (bangumi--refresh-subject id)))

(defun bangumi--set-progress (collection count)
  "Mark the first COUNT main episodes of COLLECTION as watched, and no more.
For a book, set the number of volumes read to COUNT."
  (let ((id (alist-get 'subject_id collection)))
    (if (not (bangumi--episodic-p collection))
        (bangumi-update-collection id :vol_status count)
      (let* ((episodes (bangumi--main-episodes (bangumi-get-episodes id)))
             (watched (seq-take episodes count))
             (unwatched (seq-drop episodes count)))
        (when (> count (length episodes))
          (user-error "There are only %d episodes" (length episodes)))
        (bangumi-update-episodes
         id (mapcar (lambda (episode) (alist-get 'id (alist-get 'episode episode)))
                    (seq-remove #'bangumi--episode-done-p watched))
         'done)
        (bangumi-update-episodes
         id (mapcar (lambda (episode) (alist-get 'id (alist-get 'episode episode)))
                    (seq-filter #'bangumi--episode-done-p unwatched))
         'none)))
    (bangumi--refresh-subject id)))

(defun bangumi--watched-count (collection)
  "Return the progress of COLLECTION as a number."
  (or (alist-get (if (bangumi--episodic-p collection) 'ep_status 'vol_status)
                 collection)
      0))

(defun bangumi-watch-next ()
  "Mark the next episode of the subject at point as watched.
For a book, add a volume."
  (interactive nil bangumi-mode)
  (let ((collection (bangumi--collection-at-point)))
    (if (not (bangumi--episodic-p collection))
        (bangumi--set-progress collection
                               (1+ (bangumi--watched-count collection)))
      (let* ((id (alist-get 'subject_id collection))
             (next (seq-find (lambda (episode)
                               (not (bangumi--episode-done-p episode)))
                             (bangumi--main-episodes (bangumi-get-episodes id)))))
        (unless next
          (user-error "All episodes were watched"))
        (bangumi-update-episodes
         id (list (alist-get 'id (alist-get 'episode next))) 'done)
        (bangumi--refresh-subject id)
        (message "Watched episode %s"
                 (alist-get 'sort (alist-get 'episode next)))))))

(defun bangumi-unwatch-last ()
  "Mark the last episode watched of the subject at point as not watched.
For a book, remove a volume."
  (interactive nil bangumi-mode)
  (let ((collection (bangumi--collection-at-point)))
    (if (not (bangumi--episodic-p collection))
        (bangumi--set-progress collection
                               (max 0 (1- (bangumi--watched-count collection))))
      (let* ((id (alist-get 'subject_id collection))
             (last (car (last (seq-filter
                               #'bangumi--episode-done-p
                               (bangumi--main-episodes
                                (bangumi-get-episodes id)))))))
        (unless last
          (user-error "No episode was watched"))
        (bangumi-update-episodes
         id (list (alist-get 'id (alist-get 'episode last))) 'none)
        (bangumi--refresh-subject id)
        (message "Unwatched episode %s"
                 (alist-get 'sort (alist-get 'episode last)))))))

(defun bangumi-set-progress (count)
  "Mark the first COUNT episodes of the subject at point as watched.
Later ones are marked as not watched.  For a book, set the volumes read."
  (interactive
   (list (read-number "Watched up to: "
                      (bangumi--watched-count (bangumi--collection-at-point))))
   bangumi-mode)
  (bangumi--set-progress (bangumi--collection-at-point) count))

(defun bangumi-filter-status (type)
  "List the subjects with status TYPE, or all if nil."
  (interactive (list (bangumi--read-collection-type "Show: " t)) bangumi-mode)
  (when bangumi--source
    (user-error "This is not your collection; see `bangumi'"))
  (setq bangumi--collection-type type)
  (revert-buffer))

(defun bangumi-filter-type (type)
  "List the subjects of TYPE, like `anime' or `book'."
  (interactive
   (list (intern (completing-read "Type: " bangumi-subject-types nil t)))
   bangumi-mode)
  (when bangumi--source
    (user-error "This is not your collection; see `bangumi'"))
  (setq bangumi--subject-type type)
  (revert-buffer))

(defun bangumi-add (keyword)
  "Search Bangumi for KEYWORD, and add the subject chosen to the collection."
  (interactive "sSearch Bangumi: ")
  (let* ((subject-type (or bangumi--subject-type bangumi-default-subject-type))
         (subjects (bangumi-search keyword subject-type))
         (choices (mapcar (lambda (subject)
                            (cons (format "%s  %s  (%s)"
                                          (bangumi--title subject)
                                          (propertize (or (alist-get 'name subject) "")
                                                      'face 'shadow)
                                          (or (alist-get 'date subject) "?"))
                                  subject))
                          subjects)))
    (unless choices
      (user-error "Nothing found for %s" keyword))
    (let* ((subject (cdr (assoc (completing-read "Subject: " choices nil t)
                                choices)))
           (type (bangumi--read-collection-type "Status: "))
           (id (alist-get 'id subject)))
      (bangumi-update-collection id :type type)
      (bangumi--refresh-subject id)
      (message "Added %s as %s" (bangumi--title subject)
               (bangumi--collection-label type)))))

(defun bangumi-browse ()
  "Open the page of the subject at point."
  (interactive nil bangumi-mode)
  (browse-url (format "%s/subject/%d" bangumi-web-server
                      (alist-get 'subject_id (bangumi--collection-at-point)))))

;;;; Details of the subject at point

(defvar bangumi--detail-timer nil
  "Timer that shows the subject at point in the details.")

(defvar-local bangumi--detail-subject nil
  "The ID of the subject shown in the details buffer.")

(defvar-local bangumi--detail-cover nil
  "Marker of the place for the cover in the details buffer.")

(define-derived-mode bangumi-detail-mode special-mode "Bangumi-Detail"
  "Major mode for the details of a subject on Bangumi."
  :interactive nil
  (setq-local truncate-lines nil
              word-wrap t))

(defun bangumi--detail-buffer ()
  "Return the buffer with details."
  (let ((buffer (get-buffer-create "*Bangumi Detail*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bangumi-detail-mode)
        (bangumi-detail-mode)))
    buffer))

(defun bangumi--list-window (&optional frame)
  "Return a window of FRAME that shows a list of Bangumi, or nil."
  (seq-find (lambda (window)
              (with-current-buffer (window-buffer window)
                (derived-mode-p 'bangumi-mode)))
            (window-list frame 'no-minibuf)))

(defun bangumi--detail-window (&optional create frame)
  "Return the window of FRAME with details, or nil.
If CREATE, show the details beside the list, if one is shown."
  (or (get-buffer-window "*Bangumi Detail*" (or frame (selected-frame)))
      (and create
           (when-let* ((list (bangumi--list-window frame)))
             ;; A window right of the list, for the details only.  When
             ;; it is deleted while the list is shown, as by
             ;; `delete-other-windows', `bangumi--detail-sync' shows it
             ;; again.
             (let ((window (display-buffer-in-direction
                            (bangumi--detail-buffer)
                            `((window . ,list)
                              (direction . right)
                              (window-width . ,bangumi-detail-width)
                              (preserve-size . (t . nil))
                              (dedicated . t)))))
               window)))))

(defun bangumi--detail-close (&optional frame)
  "Close the details in FRAME, and remove the cover."
  (when-let* ((window (bangumi--detail-window nil frame)))
    (when (window-deletable-p window)
      (delete-window window)))
  (unless (get-buffer-window "*Bangumi Detail*" t)
    (when-let* ((buffer (get-buffer "*Bangumi Detail*")))
      (with-current-buffer buffer
        ;; Remove the cover from the terminal, and its file.
        (when (fboundp 'kitty-gfx--remove-buffer-graphics)
          (kitty-gfx--remove-buffer-graphics)))
      (kill-buffer buffer))))

(defun bangumi--detail-sync (frame)
  "Show the details in FRAME if and only if a list is shown there.
For `window-buffer-change-functions': switching to a list shows them,
burying or killing it closes them.  A list of episodes keeps them."
  ;; Change the windows after the hook, not during it.
  (run-at-time
   0 nil
   (lambda ()
     (when (frame-live-p frame)
       (let ((list (bangumi--list-window frame))
             (detail (bangumi--detail-window nil frame)))
         (cond ((and list (not detail) bangumi-show-detail
                     (not bangumi--detail-hidden))
                (with-selected-frame frame
                  (bangumi--detail-window t frame)
                  (bangumi--detail-update t (window-buffer list))))
               ((and detail (not list)
                     (not (seq-some (lambda (window)
                                      (with-current-buffer (window-buffer window)
                                        (derived-mode-p 'bangumi-episodes-mode)))
                                    (window-list frame 'no-minibuf))))
                (bangumi--detail-close frame))))))))

(add-hook 'window-buffer-change-functions #'bangumi--detail-sync)

(defun bangumi-toggle-detail ()
  "Show or hide the details of the subject at point.
They stay hidden until shown with this command again."
  (interactive nil bangumi-mode)
  (if (bangumi--detail-window)
      (progn (setq bangumi--detail-hidden t)
             (bangumi--detail-close))
    (setq bangumi--detail-hidden nil)
    (bangumi--detail-window t)
    (bangumi--detail-update t)))

(defun bangumi--detail-follow ()
  "Show the subject at point in the details, soon.
For `post-command-hook'."
  (when (and (bangumi--detail-window)
             (not (eql (tabulated-list-get-id)
                       (buffer-local-value 'bangumi--detail-subject
                                           (bangumi--detail-buffer)))))
    (when (timerp bangumi--detail-timer)
      (cancel-timer bangumi--detail-timer))
    ;; Wait for the point to rest, not to fetch a cover for every line.
    (setq bangumi--detail-timer
          (run-with-idle-timer 0.2 nil #'bangumi--detail-update nil
                               (current-buffer)))))

(defun bangumi--detail-update (&optional force buffer)
  "Show the subject at point of BUFFER in the details, if they are shown.
Unless FORCE, do nothing if the subject is shown already."
  (with-current-buffer (or buffer (current-buffer))
    (when (and (derived-mode-p 'bangumi-mode) (bangumi--detail-window))
      (let ((collection (and bangumi--collections
                             (gethash (tabulated-list-get-id)
                                      bangumi--collections))))
        (when (or force
                  (not (eql (alist-get 'subject_id collection)
                            (buffer-local-value 'bangumi--detail-subject
                                                (bangumi--detail-buffer)))))
          (bangumi--detail-render collection))))))

(defun bangumi--clean (text)
  "Return TEXT without carriage returns.
Bangumi has text with Windows line ends, which would show as ^M."
  (string-replace "\r" "" (format "%s" text)))

(defun bangumi--detail-field (label value)
  "Insert a line with LABEL and VALUE, if VALUE is not empty."
  (when (and value (not (equal value "")))
    (insert (propertize (string-pad label 9) 'face 'bangumi-detail-label)
            (bangumi--clean value) "\n")))

(defun bangumi--detail-render (collection)
  "Show COLLECTION in the details buffer, and fetch its cover."
  (with-current-buffer (bangumi--detail-buffer)
    (let ((inhibit-read-only t)
          (subject (alist-get 'subject collection)))
      (when (fboundp 'kitty-gfx--remove-buffer-graphics)
        (kitty-gfx--remove-buffer-graphics))
      (erase-buffer)
      (setq bangumi--detail-subject (alist-get 'subject_id collection))
      (if (not collection)
          (insert (propertize "Nothing here." 'face 'shadow))
        (setq bangumi--detail-cover (point-marker))
        (insert " \n\n")
        (insert (propertize (bangumi--title subject) 'face 'bangumi-detail-title)
                "\n")
        (unless (equal (alist-get 'name subject) (bangumi--title subject))
          (insert (propertize (alist-get 'name subject) 'face 'shadow) "\n"))
        (insert "\n")
        (let ((rate (alist-get 'rate collection))
              (score (alist-get 'score subject))
              (rank (alist-get 'rank subject)))
          (bangumi--detail-field
           "Status" (bangumi--collection-label
                     (bangumi--symbol bangumi-collection-types
                                      (alist-get 'type collection))))
          (bangumi--detail-field "Progress" (bangumi--progress collection))
          (bangumi--detail-field "Rated" (and rate (> rate 0) rate))
          (bangumi--detail-field
           "Score" (and score (> score 0)
                        (concat (format "%.1f" score)
                                (and rank (> rank 0) (format "  (#%d)" rank))
                                (let ((total (alist-get 'collection_total subject)))
                                  (and total (format "  %d people" total)))))))
        (bangumi--detail-field "Aired" (alist-get 'date subject))
        (bangumi--detail-field
         "Tags" (string-join (seq-take (mapcar (lambda (tag) (alist-get 'name tag))
                                               (alist-get 'tags subject))
                                       8)
                             "  "))
        (bangumi--detail-field "Mine" (string-join (alist-get 'tags collection) "  "))
        (bangumi--detail-field "Comment" (alist-get 'comment collection))
        (when-let* ((summary (alist-get 'short_summary subject))
                    ((not (string-blank-p summary))))
          (insert "\n" (string-trim (bangumi--clean summary)) "\n"))
        (goto-char (point-min))
        (when-let* ((images (alist-get 'images subject))
                    (url (or (alist-get 'common images) (alist-get 'medium images)
                             (alist-get 'large images))))
          (bangumi--fetch-cover url bangumi--detail-subject))))))

(defun bangumi--cover-file (url)
  "Return the file for the cover at URL, in `temporary-file-directory'.
Covers are kept there, so they are fetched once, and the system clears
them as it does other temporary files."
  (let ((directory (expand-file-name (format "bangumi-covers-%d" (user-uid))
                                     temporary-file-directory)))
    (make-directory directory t)
    (set-file-modes directory #o700)
    (expand-file-name (concat (md5 url) (or (file-name-extension url t) ".jpg"))
                      directory)))

(defun bangumi--fetch-cover (url subject-id)
  "Fetch the cover at URL, and show it if SUBJECT-ID is still shown."
  (let ((file (bangumi--cover-file url)))
    (if (file-exists-p file)
        (bangumi--show-cover file subject-id)
      (let ((url-request-method "GET")
            (url-request-extra-headers nil)
            (url-request-data nil)
            (url-user-agent (bangumi--bytes bangumi-user-agent))
            (url-request-noninteractive t))
        (url-retrieve
         (bangumi--bytes url)
         (lambda (status)
           (let ((data (and (not (plist-get status :error))
                            (eql (bound-and-true-p url-http-response-status) 200)
                            (progn
                              (set-buffer-multibyte nil)
                              (goto-char (point-min))
                              (and (re-search-forward "\r?\n\r?\n" nil t)
                                   (buffer-substring-no-properties
                                    (point) (point-max)))))))
             (kill-buffer)
             (when data
               ;; Write it under another name first, so that a file of
               ;; this name is always whole.
               (let ((temp (make-temp-file file nil ".part"))
                     (coding-system-for-write 'no-conversion))
                 (write-region data nil temp nil 'silent)
                 (rename-file temp file t))
               (bangumi--show-cover file subject-id))))
         nil t t)))))

(defun bangumi--show-cover (file subject-id)
  "Show the cover in FILE in the details, if they show SUBJECT-ID."
  (when-let* ((buffer (get-buffer "*Bangumi Detail*"))
              (window (get-buffer-window buffer)))
    (with-current-buffer buffer
      (when (and (eql subject-id bangumi--detail-subject)
                 (markerp bangumi--detail-cover))
        (let ((inhibit-read-only t)
              (start (marker-position bangumi--detail-cover)))
          (cond
           ((display-images-p (window-frame window))
            (put-text-property
             start (1+ start) 'display
             (create-image file nil nil
                           :max-width (* 7 (car bangumi-cover-size))
                           :max-height (* 16 (cdr bangumi-cover-size)))))
           ((and (bound-and-true-p kitty-graphics-mode)
                 (fboundp 'kitty-gfx-display-image))
            (ignore-errors
              (kitty-gfx-display-image
               file start (1+ start)
               (min (car bangumi-cover-size)
                    (- (window-body-width window) 2))
               (cdr bangumi-cover-size))))))))))

;;;; Episodes

(defvar-local bangumi--subject-id nil
  "The subject whose episodes are listed.")
(defvar-local bangumi--subject-title nil
  "The title of the subject whose episodes are listed.")
(defvar-local bangumi--episodes nil
  "Hash table from the IDs of the episodes listed to their data.")

(defun bangumi--episode-entry (episode)
  "Return the line for EPISODE, with its status."
  (let* ((data (alist-get 'episode episode))
         (status (bangumi--symbol bangumi-episode-collection-types
                                  (alist-get 'type episode)))
         (face (pcase status ('done 'bangumi-done) ('dropped 'bangumi-dropped))))
    (list (alist-get 'id data)
          (vector (format "%s%s"
                          (alist-get (alist-get 'type data) bangumi--episode-prefixes "")
                          (alist-get 'sort data))
                  (or (alist-get 'airdate data) "")
                  (propertize (bangumi--title data) 'face face)
                  (propertize (pcase status
                                ('done "Watched") ('wish "Wish")
                                ('dropped "Dropped") (_ ""))
                              'face face)))))

(defvar-keymap bangumi-episodes-mode-map
  :parent tabulated-list-mode-map
  "RET" #'bangumi-episode-toggle-watched
  "w"   #'bangumi-episode-toggle-watched
  "W"   #'bangumi-episode-watched-up-to
  "d"   #'bangumi-episode-drop
  "u"   #'bangumi-episode-unmark
  "b"   #'bangumi-episode-browse
  "C"   #'bangumi-episode-comments)

(define-derived-mode bangumi-episodes-mode tabulated-list-mode "Bangumi-Episodes"
  "Major mode for the episodes of a subject on Bangumi.

\\{bangumi-episodes-mode-map}"
  :interactive nil
  (setq tabulated-list-format
        [("#" 6 nil :right-align t)
         ("Aired" 10 nil)
         ("Title" 50 nil)
         ("Status" 8 nil)]
        tabulated-list-padding 2)
  (setq-local revert-buffer-function #'bangumi--revert-episodes)
  (tabulated-list-init-header))

(defun bangumi--revert-episodes (&rest _)
  "Fetch the episodes again and list them."
  (let ((episodes (bangumi-get-episodes bangumi--subject-id)))
    (setq bangumi--episodes (make-hash-table))
    (dolist (episode episodes)
      (puthash (alist-get 'id (alist-get 'episode episode)) episode
               bangumi--episodes))
    (setq tabulated-list-entries (mapcar #'bangumi--episode-entry episodes))
    (tabulated-list-print t)))

(defun bangumi-episodes (subject-id &optional title)
  "List the episodes of SUBJECT-ID, called TITLE."
  (interactive
   (let ((collection (bangumi--collection-at-point)))
     (list (alist-get 'subject_id collection)
           (bangumi--title (alist-get 'subject collection))))
   bangumi-mode)
  (with-current-buffer (get-buffer-create
                        (format "*Bangumi: %s*" (or title subject-id)))
    (bangumi-episodes-mode)
    (setq bangumi--subject-id subject-id
          bangumi--subject-title title)
    (revert-buffer)
    (pop-to-buffer (current-buffer))))

(defun bangumi--episode-at-point ()
  "Return the episode at point."
  (or (gethash (tabulated-list-get-id) bangumi--episodes)
      (user-error "No episode here")))

(defun bangumi--mark-episodes (episode-ids type)
  "Set the status of EPISODE-IDS to TYPE, and show it."
  (bangumi-update-episodes bangumi--subject-id episode-ids type)
  (revert-buffer)
  (bangumi--refresh-subject bangumi--subject-id))

(defun bangumi-episode-toggle-watched ()
  "Mark the episode at point as watched, or as not watched if it was."
  (interactive nil bangumi-episodes-mode)
  (let ((episode (bangumi--episode-at-point)))
    (bangumi--mark-episodes (list (tabulated-list-get-id))
                            (if (bangumi--episode-done-p episode) 'none 'done))
    (forward-line 1)))

(defun bangumi-episode-watched-up-to ()
  "Mark the main episodes up to the one at point as watched."
  (interactive nil bangumi-episodes-mode)
  (let* ((sort (alist-get 'sort (alist-get 'episode (bangumi--episode-at-point))))
         (episodes (seq-filter
                    (lambda (episode)
                      (and (not (bangumi--episode-done-p episode))
                           (<= (alist-get 'sort (alist-get 'episode episode)) sort)))
                    (bangumi--main-episodes
                     (hash-table-values bangumi--episodes)))))
    (bangumi--mark-episodes
     (mapcar (lambda (episode) (alist-get 'id (alist-get 'episode episode)))
             episodes)
     'done)))

(defun bangumi-episode-drop ()
  "Mark the episode at point as dropped."
  (interactive nil bangumi-episodes-mode)
  (bangumi--mark-episodes (list (tabulated-list-get-id)) 'dropped))

(defun bangumi-episode-unmark ()
  "Remove the status of the episode at point."
  (interactive nil bangumi-episodes-mode)
  (bangumi--mark-episodes (list (tabulated-list-get-id)) 'none))

(defun bangumi-episode-browse ()
  "Open the page of the episode at point."
  (interactive nil bangumi-episodes-mode)
  (browse-url (format "%s/ep/%d" bangumi-web-server (tabulated-list-get-id))))

;;;; Discussions and comments

(defface bangumi-author '((t :inherit font-lock-keyword-face))
  "Face for the authors of posts and comments.")

(defface bangumi-quote '((t :inherit shadow))
  "Face for quotes in posts.")

(defface bangumi-mask '((t :inherit default :inverse-video t))
  "Face for spoilers, which Bangumi hides until they are hovered.")

(defun bangumi--next (path &optional params)
  "Return the response to getting PATH with PARAMS from the newer API."
  (bangumi-request 'get path :server bangumi-next-server :params params))

(defun bangumi--time (seconds)
  "Return the time SECONDS, since the epoch, as text."
  (if (numberp seconds) (format-time-string "%Y-%m-%d %H:%M" seconds) ""))

(defun bangumi--user-name (user)
  "Return the name of USER, as shown on Bangumi."
  (let ((nickname (alist-get 'nickname user)))
    (if (and nickname (not (string-empty-p nickname)))
        nickname
      (alist-get 'username user))))

(defun bangumi--link (text url)
  "Return TEXT as a button that opens URL."
  (propertize text
              'face 'link
              'mouse-face 'highlight
              'help-echo url
              'bangumi-url url
              'keymap (define-keymap
                        "RET" #'bangumi-follow-link
                        "<mouse-2>" #'bangumi-follow-link
                        "<follow-link>" 'mouse-face)))

(defun bangumi-follow-link (&optional event)
  "Open the link at point, or at EVENT."
  (interactive (list last-nonmenu-event))
  (let ((pos (if (mouse-event-p event) (posn-point (event-start event)) (point))))
    (browse-url (get-text-property pos 'bangumi-url))))

(defun bangumi--bbcode (text)
  "Return TEXT, in Bangumi's BBCode, with faces and links instead of tags."
  (with-temp-buffer
    (insert (bangumi--clean text))
    (cl-flet ((tag (regexp function)
                (goto-char (point-min))
                (while (re-search-forward regexp nil t)
                  (let ((start (match-beginning 0))
                        (new (funcall function)))
                    (replace-match "" t t)
                    (goto-char start)
                    (insert new)))))
      ;; Inner tags first, so that their text is kept in outer ones.
      (tag "\\[url=\\([^]]+\\)\\]\\(\\(?:.\\|\n\\)*?\\)\\[/url\\]"
           (lambda () (bangumi--link (match-string 2) (match-string 1))))
      (tag "\\[url\\]\\(.*?\\)\\[/url\\]"
           (lambda () (bangumi--link (match-string 1) (match-string 1))))
      (tag "\\[img\\(?:=[^]]*\\)?\\]\\(.*?\\)\\[/img\\]"
           (lambda () (bangumi--link "[image]" (match-string 1))))
      (dolist (style '(("b" . bold) ("i" . italic) ("u" . underline)
                       ("s" . (:strike-through t)) ("mask" . bangumi-mask)
                       ("code" . fixed-pitch)))
        (tag (format "\\[%s\\]\\(\\(?:.\\|\n\\)*?\\)\\[/%s\\]" (car style) (car style))
             (lambda ()
               (let ((inner (match-string 1)))
                 (add-face-text-property 0 (length inner) (cdr style) t inner)
                 inner))))
      (tag "\\[quote\\]\\(\\(?:.\\|\n\\)*?\\)\\[/quote\\]"
           (lambda ()
             (let ((inner (string-trim (match-string 1))))
               (concat (propertize (replace-regexp-in-string "^" "│ " inner)
                                   'face 'bangumi-quote)
                       "\n"))))
      ;; Tags that only change the look, like size and color.
      (tag "\\[/?\\(?:size\\|color\\|align\\|left\\|right\\|center\\|font\\)\\(?:=[^]]*\\)?\\]"
           (lambda () "")))
    (string-trim (buffer-string))))

;;;;; Topics

(defvar-local bangumi--topics-source nil
  "Whose topics are listed: (subject ID TITLE) or (group NAME TITLE).")

(defvar-keymap bangumi-topics-mode-map
  :parent tabulated-list-mode-map
  "RET" #'bangumi-topics-open
  "b"   #'bangumi-topics-browse)

(define-derived-mode bangumi-topics-mode tabulated-list-mode "Bangumi-Topics"
  "Major mode for the topics of a subject or group on Bangumi.

\\{bangumi-topics-mode-map}"
  :interactive nil
  (setq tabulated-list-format
        `[("Title" 56 t)
          ("Author" 16 t)
          ("Replies" 7 ,(lambda (a b) (< (string-to-number (aref (cadr a) 2))
                                         (string-to-number (aref (cadr b) 2))))
           :right-align t)
          ("Updated" 16 t)]
        tabulated-list-padding 2
        tabulated-list-sort-key '("Updated" . t))
  (setq-local revert-buffer-function #'bangumi--revert-topics)
  (tabulated-list-init-header))

(defun bangumi--revert-topics (&rest _)
  "Fetch the topics again and list them."
  (let ((buffer (current-buffer)))
    (pcase-let ((`(,kind ,id ,_) bangumi--topics-source))
      (message "Fetching topics…")
      (bangumi--fetch-pages
       (if (eq kind 'subject)
           (format "/p1/subjects/%d/topics" id)
         (format "/p1/groups/%s/topics" (url-hexify-string id)))
       nil
       (lambda (topics)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq tabulated-list-entries
                   (mapcar (lambda (topic)
                             (list (alist-get 'id topic)
                                   (vector (bangumi--clean (alist-get 'title topic))
                                           (bangumi--user-name (alist-get 'creator topic))
                                           (number-to-string
                                            (or (alist-get 'replyCount topic) 0))
                                           (bangumi--time (alist-get 'updatedAt topic)))))
                           topics))
             (tabulated-list-print t)
             (message "Fetching topics…done (%d)" (length topics)))))
       :server bangumi-next-server
       :max 200))))

(defun bangumi--show-topics (source)
  "List the topics of SOURCE, as in `bangumi--topics-source'."
  (with-current-buffer (get-buffer-create
                        (format "*Bangumi Topics: %s*" (nth 2 source)))
    (bangumi-topics-mode)
    (setq bangumi--topics-source source)
    (revert-buffer)
    (pop-to-buffer (current-buffer))))

(defun bangumi-topics (subject-id title)
  "List the discussion of SUBJECT-ID, called TITLE."
  (interactive
   (let ((collection (bangumi--collection-at-point)))
     (list (alist-get 'subject_id collection)
           (bangumi--title (alist-get 'subject collection))))
   bangumi-mode)
  (bangumi--show-topics (list 'subject subject-id title)))

(defun bangumi-topics-open ()
  "Read the topic at point."
  (interactive nil bangumi-topics-mode)
  (if-let* ((id (tabulated-list-get-id)))
      (bangumi-topic (car bangumi--topics-source) id)
    (user-error "No topic here")))

(defun bangumi-topics-browse ()
  "Open the topic at point, or the board if there is none, on the web."
  (interactive nil bangumi-topics-mode)
  (pcase-let ((`(,kind ,id ,_) bangumi--topics-source)
              (topic (tabulated-list-get-id)))
    (browse-url (cond (topic (format "%s/%s/topic/%d" bangumi-web-server kind topic))
                      ((eq kind 'subject)
                       (format "%s/subject/%d/board" bangumi-web-server id))
                      (t (format "%s/group/%s/forum" bangumi-web-server id))))))

;;;;; Threads: topics, episode comments and reviews

(defvar-local bangumi--thread nil
  "What the thread buffer shows, a plist.
`:fetch' is a function that returns a plist with `:title',
`:subtitle', `:body' (text before the posts, or nil) and `:posts'.
`:url' is the page of the thread on the web.  `:title' and `:subtitle'
are those last shown.")

(defvar-keymap bangumi-thread-mode-map
  :parent special-mode-map
  "n"   #'bangumi-thread-next-post
  "p"   #'bangumi-thread-previous-post
  "b"   #'bangumi-thread-browse
  "TAB" #'forward-button)

(define-derived-mode bangumi-thread-mode special-mode "Bangumi-Thread"
  "Major mode for reading a thread on Bangumi: a topic, the comments on
an episode, or a review with its comments.

\\{bangumi-thread-mode-map}"
  :interactive nil
  (setq-local truncate-lines nil
              word-wrap t)
  (setq-local revert-buffer-function #'bangumi--revert-thread))

(defun bangumi--insert-post (post number depth)
  "Insert POST, called NUMBER like \"#3\" or \"#3-1\", at DEPTH.
Its replies follow, one level deeper."
  (let* ((indent (make-string (* 4 depth) ?\s))
         (body-indent (concat indent "  "))
         (content (alist-get 'content post)))
    (insert (propertize indent 'bangumi-post (alist-get 'id post))
            (propertize number 'face 'shadow 'bangumi-post (alist-get 'id post))
            "  "
            (propertize (bangumi--user-name (or (alist-get 'creator post)
                                                (alist-get 'user post)))
                        'face 'bangumi-author)
            "  "
            (propertize (bangumi--time (alist-get 'createdAt post)) 'face 'shadow)
            "\n")
    (let ((start (point)))
      (insert (if (and (equal content "") (not (eql (alist-get 'state post) 0)))
                  (propertize "(deleted)" 'face 'shadow)
                (bangumi--bbcode (or content "")))
              "\n\n")
      (add-text-properties start (point)
                           `(line-prefix ,body-indent wrap-prefix ,body-indent)))
    (let ((index 0))
      (dolist (reply (alist-get 'replies post))
        (setq index (1+ index))
        (bangumi--insert-post reply (format "%s-%d" number index) (1+ depth))))))

(defun bangumi--revert-thread (&rest _)
  "Fetch the thread again and show it."
  (let ((thread (funcall (plist-get bangumi--thread :fetch)))
        (inhibit-read-only t))
    (setq bangumi--thread (plist-put (plist-put bangumi--thread
                                                :title (plist-get thread :title))
                                     :subtitle (plist-get thread :subtitle)))
    (erase-buffer)
    (insert (propertize (bangumi--clean (plist-get thread :title))
                        'face 'bangumi-detail-title)
            "\n")
    (when-let* ((subtitle (plist-get thread :subtitle)))
      (insert (propertize (bangumi--clean subtitle) 'face 'shadow) "\n"))
    (insert "\n")
    (when-let* ((body (plist-get thread :body)))
      (insert (bangumi--bbcode body) "\n\n"
              (propertize (make-string 40 ?─) 'face 'shadow) "\n\n"))
    (let ((index 0))
      (dolist (post (plist-get thread :posts))
        (setq index (1+ index))
        (bangumi--insert-post post (format "#%d" index) 0)))
    (unless (plist-get thread :posts)
      (insert (propertize "No comments." 'face 'shadow) "\n"))
    (goto-char (point-min))))

(defun bangumi--show-thread (fetch url)
  "Show the thread that FETCH returns, at URL on the web.
See `bangumi--thread'."
  (with-current-buffer (generate-new-buffer "*Bangumi Thread*")
    (bangumi-thread-mode)
    (setq bangumi--thread (list :fetch fetch :url url))
    (revert-buffer)
    (rename-buffer (format "*Bangumi: %s*"
                           (buffer-substring-no-properties
                            (point-min) (line-end-position)))
                   t)
    (pop-to-buffer (current-buffer))))

(defun bangumi-topic (kind id)
  "Read the topic ID of KIND, `subject' or `group'."
  (bangumi--show-thread
   (lambda ()
     (let ((topic (bangumi--next (format "/p1/%ss/-/topics/%d" kind id))))
       (list :title (alist-get 'title topic)
             :subtitle (if-let* ((group (alist-get 'group topic)))
                           (alist-get 'title group)
                         (bangumi--title (alist-get 'subject topic)))
             :posts (alist-get 'replies topic))))
   (format "%s/%s/topic/%d" bangumi-web-server kind id)))

(defun bangumi--episode-name (episode)
  "Return the name of EPISODE, with its number, like \"SP1 Title\"."
  (format "%s%s %s"
          (alist-get (alist-get 'type episode) bangumi--episode-prefixes "")
          (alist-get 'sort episode)
          (bangumi--title episode)))

(defun bangumi-episode-comments (id &optional title subject)
  "Read the comments on the episode ID, called TITLE, of SUBJECT.
Interactively, the episode at point.  Without TITLE and SUBJECT, they
are fetched."
  (interactive
   (let ((data (alist-get 'episode (bangumi--episode-at-point))))
     (list (alist-get 'id data) (bangumi--episode-name data) bangumi--subject-title))
   bangumi-episodes-mode)
  (bangumi--show-thread
   (lambda ()
     (unless title
       (let ((episode (bangumi--next (format "/p1/episodes/%d" id))))
         (setq title (bangumi--episode-name episode)
               subject (bangumi--title
                        (bangumi--next (format "/p1/subjects/%d"
                                               (alist-get 'subjectID episode)))))))
     (list :title title
           :subtitle subject
           :posts (bangumi--next (format "/p1/episodes/%d/comments" id))))
   (format "%s/ep/%d" bangumi-web-server id)))

(defun bangumi-blog (id)
  "Read the blog entry ID, as a review, with its comments."
  (bangumi--show-thread
   (lambda ()
     (let ((entry (bangumi--next (format "/p1/blogs/%d" id))))
       (list :title (alist-get 'title entry)
             :subtitle (format "%s  %s"
                               (bangumi--user-name (alist-get 'user entry))
                               (bangumi--time (alist-get 'createdAt entry)))
             :body (alist-get 'content entry)
             :posts (bangumi--next (format "/p1/blogs/%d/comments" id)))))
   (format "%s/blog/%d" bangumi-web-server id)))

(defun bangumi-thread-next-post (count)
  "Move to the next post, or COUNT posts."
  (interactive "p" bangumi-thread-mode bangumi-comments-mode)
  (dotimes (_ (abs count))
    (let ((pos (if (> count 0)
                   (next-single-property-change
                    (next-single-property-change (point) 'bangumi-post nil (point-max))
                    'bangumi-post)
                 (previous-single-property-change
                  (or (previous-single-property-change (point) 'bangumi-post)
                      (point-min))
                  'bangumi-post))))
      (when pos (goto-char pos))))
  (beginning-of-line))

(defun bangumi-thread-previous-post (count)
  "Move to the previous post, or COUNT posts."
  (interactive "p" bangumi-thread-mode bangumi-comments-mode)
  (bangumi-thread-next-post (- count)))

(defun bangumi-thread-browse ()
  "Open the thread on the web."
  (interactive nil bangumi-thread-mode)
  (browse-url (plist-get bangumi--thread :url)))

;;;;; Reviews of a subject

(defvar-local bangumi--reviews-subject nil
  "The subject whose reviews are listed, as (ID TITLE).")

(defvar-keymap bangumi-reviews-mode-map
  :parent tabulated-list-mode-map
  "RET" #'bangumi-reviews-open
  "b"   #'bangumi-reviews-browse)

(define-derived-mode bangumi-reviews-mode tabulated-list-mode "Bangumi-Reviews"
  "Major mode for the reviews of a subject on Bangumi.

\\{bangumi-reviews-mode-map}"
  :interactive nil
  (setq tabulated-list-format
        `[("Title" 50 t)
          ("Author" 16 t)
          ("Replies" 7 ,(lambda (a b) (< (string-to-number (aref (cadr a) 2))
                                         (string-to-number (aref (cadr b) 2))))
           :right-align t)
          ("Date" 10 t)
          ("Summary" 0 nil)]
        tabulated-list-padding 2)
  (setq-local revert-buffer-function #'bangumi--revert-reviews)
  (tabulated-list-init-header))

(defun bangumi--revert-reviews (&rest _)
  "Fetch the reviews again and list them."
  (let ((buffer (current-buffer)))
    (message "Fetching reviews…")
    (bangumi--fetch-pages
     (format "/p1/subjects/%d/reviews" (car bangumi--reviews-subject))
     nil
     (lambda (reviews)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq tabulated-list-entries
                 (mapcar (lambda (review)
                           (let ((entry (alist-get 'entry review)))
                             (list (alist-get 'id entry)
                                   (vector (bangumi--clean (alist-get 'title entry))
                                           (bangumi--user-name (alist-get 'user review))
                                           (number-to-string
                                            (or (alist-get 'replies entry) 0))
                                           (if-let* ((time (alist-get 'createdAt entry)))
                                               (format-time-string "%Y-%m-%d" time)
                                             "")
                                           (propertize
                                            (replace-regexp-in-string
                                             "[ \n]+" " "
                                             (bangumi--clean (or (alist-get 'summary entry) "")))
                                            'face 'shadow)))))
                         reviews))
           (tabulated-list-print t)
           (message "Fetching reviews…done (%d)" (length reviews)))))
     :server bangumi-next-server
     :limit 20
     :max 200)))

(defun bangumi-reviews (subject-id title)
  "List the reviews of SUBJECT-ID, called TITLE."
  (interactive
   (let ((collection (bangumi--collection-at-point)))
     (list (alist-get 'subject_id collection)
           (bangumi--title (alist-get 'subject collection))))
   bangumi-mode)
  (with-current-buffer (get-buffer-create (format "*Bangumi Reviews: %s*" title))
    (bangumi-reviews-mode)
    (setq bangumi--reviews-subject (list subject-id title))
    (revert-buffer)
    (pop-to-buffer (current-buffer))))

(defun bangumi-reviews-open ()
  "Read the review at point."
  (interactive nil bangumi-reviews-mode)
  (if-let* ((id (tabulated-list-get-id)))
      (bangumi-blog id)
    (user-error "No review here")))

(defun bangumi-reviews-browse ()
  "Open the review at point, or all reviews, on the web."
  (interactive nil bangumi-reviews-mode)
  (browse-url (if-let* ((id (tabulated-list-get-id)))
                  (format "%s/blog/%d" bangumi-web-server id)
                (format "%s/subject/%d/reviews" bangumi-web-server
                        (car bangumi--reviews-subject)))))

;;;;; Comments on a subject

(defvar-local bangumi--comments-subject nil
  "The subject whose comments are shown, as (ID TITLE).")

(defvar-keymap bangumi-comments-mode-map
  :parent special-mode-map
  "n" #'bangumi-thread-next-post
  "p" #'bangumi-thread-previous-post
  "b" #'bangumi-comments-browse)

(define-derived-mode bangumi-comments-mode special-mode "Bangumi-Comments"
  "Major mode for the comments on a subject on Bangumi."
  :interactive nil
  (setq-local truncate-lines nil
              word-wrap t)
  (setq-local revert-buffer-function #'bangumi--revert-comments))

(defun bangumi--revert-comments (&rest _)
  "Fetch the comments again and show them."
  (let ((buffer (current-buffer)))
    (message "Fetching comments…")
    (bangumi--fetch-pages
     (format "/p1/subjects/%d/comments" (car bangumi--comments-subject))
     nil
     (lambda (comments)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (propertize (cadr bangumi--comments-subject)
                                 'face 'bangumi-detail-title)
                     "\n\n")
             (dolist (comment comments)
               (let ((rate (alist-get 'rate comment)))
                 (insert (propertize (bangumi--user-name (alist-get 'user comment))
                                     'face 'bangumi-author 'bangumi-post t)
                         (if (and rate (> rate 0)) (format "  ★%d" rate) "")
                         "  "
                         (propertize (bangumi--time (alist-get 'updatedAt comment))
                                     'face 'shadow)
                         "\n"))
               (let ((start (point)))
                 (insert (bangumi--bbcode (alist-get 'comment comment)) "\n\n")
                 (add-text-properties start (point)
                                      '(line-prefix "  " wrap-prefix "  "))))
             (goto-char (point-min)))
           (message "Fetching comments…done (%d)" (length comments)))))
     :server bangumi-next-server
     :max 200)))

(defun bangumi-comments (subject-id title)
  "Show the comments on SUBJECT-ID, called TITLE."
  (interactive
   (let ((collection (bangumi--collection-at-point)))
     (list (alist-get 'subject_id collection)
           (bangumi--title (alist-get 'subject collection))))
   bangumi-mode)
  (with-current-buffer (get-buffer-create (format "*Bangumi Comments: %s*" title))
    (bangumi-comments-mode)
    (setq bangumi--comments-subject (list subject-id title))
    (revert-buffer)
    (pop-to-buffer (current-buffer))))

(defun bangumi-comments-browse ()
  "Open the comments on the web."
  (interactive nil bangumi-comments-mode)
  (browse-url (format "%s/subject/%d/comments" bangumi-web-server
                      (car bangumi--comments-subject))))

;;;;; Groups

(defvar-keymap bangumi-groups-mode-map
  :parent tabulated-list-mode-map
  "RET" #'bangumi-groups-open
  "b"   #'bangumi-groups-browse)

(define-derived-mode bangumi-groups-mode tabulated-list-mode "Bangumi-Groups"
  "Major mode for your groups on Bangumi."
  :interactive nil
  (setq tabulated-list-format [("Group" 40 t) ("Members" 8 nil :right-align t)]
        tabulated-list-padding 2)
  (setq-local revert-buffer-function #'bangumi--revert-groups)
  (tabulated-list-init-header))

(defun bangumi--revert-groups (&rest _)
  "Fetch your groups again and list them."
  (let ((buffer (current-buffer)))
    (bangumi--fetch-pages
     (format "/p1/users/%s/groups" (url-hexify-string (bangumi--username)))
     nil
     (lambda (groups)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq tabulated-list-entries
                 (mapcar (lambda (group)
                           (list (alist-get 'name group)
                                 (vector (bangumi--clean (alist-get 'title group))
                                         (number-to-string
                                          (or (alist-get 'members group) 0)))))
                         groups))
           (tabulated-list-print t))))
     :server bangumi-next-server)))

;;;###autoload
(defun bangumi-groups ()
  "List the groups that you joined on Bangumi."
  (interactive)
  (with-current-buffer (get-buffer-create "*Bangumi Groups*")
    (bangumi-groups-mode)
    (revert-buffer)
    (pop-to-buffer-same-window (current-buffer))))

(defun bangumi-groups-open ()
  "List the topics of the group at point."
  (interactive nil bangumi-groups-mode)
  (let ((name (tabulated-list-get-id)))
    (bangumi--show-topics
     (list 'group name (aref (tabulated-list-get-entry) 0)))))

(defun bangumi-groups-browse ()
  "Open the group at point on the web."
  (interactive nil bangumi-groups-mode)
  (browse-url (format "%s/group/%s" bangumi-web-server (tabulated-list-get-id))))

;;;;; Links

;;;###autoload
(defun bangumi-open-url (url)
  "Show URL, a page on Bangumi, in Emacs if it can, or else on the web.
Topics, episodes, reviews and the comments on subjects are shown in
Emacs.  Return non-nil if it was."
  (interactive "sBangumi URL: ")
  (let ((path (url-filename (url-generic-parse-url url))))
    (pcase path
      ((rx bos "/" (let kind (or "subject" "group")) "/topic/" (let id (+ digit)))
       (bangumi-topic (intern kind) (string-to-number id)) t)
      ((rx bos "/ep/" (let id (+ digit)))
       (bangumi-episode-comments (string-to-number id)) t)
      ((rx bos "/blog/" (let id (+ digit)))
       (bangumi-blog (string-to-number id)) t)
      ((rx bos "/subject/" (let id (+ digit)) "/comments")
       (let ((id (string-to-number id)))
         (bangumi-comments id (bangumi--title
                               (bangumi--next (format "/p1/subjects/%d" id)))))
       t)
      (_ (browse-url url) nil))))

;;;; Menu

(transient-define-prefix bangumi-menu ()
  "Commands for your collection on Bangumi."
  [["Subject"
    ("s" "Status" bangumi-set-status)
    ("r" "Rate" bangumi-rate)
    ("c" "Comment" bangumi-comment)
    ("t" "Tags" bangumi-set-tags)
    ("RET" "Open in browser" bangumi-browse)
    ("v" "Detail pane" bangumi-toggle-detail)]
   ["Progress"
    ("+" "Watch next episode" bangumi-watch-next :transient t)
    ("-" "Unwatch last episode" bangumi-unwatch-last :transient t)
    ("e" "Watched up to…" bangumi-set-progress)
    ("E" "Episodes" bangumi-episodes)]
   ["Discussion"
    ("D" "Topics" bangumi-topics)
    ("C" "Comments" bangumi-comments)
    ("R" "Reviews" bangumi-reviews)
    ("G" "My groups" bangumi-groups)]
   ["List"
    ("f" "Status shown" bangumi-filter-status)
    ("T" "Type shown" bangumi-filter-type)
    ("a" "Search and add" bangumi-add)
    ("m" "My collection" bangumi)
    ("S" "A season" bangumi-season)
    ("A" "Airing this week" bangumi-airing)
    ("g" "Refresh" revert-buffer)]])

(provide 'bangumi)
;;; bangumi.el ends here
