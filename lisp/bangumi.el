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

(cl-defun bangumi-request (method path &key params body then)
  "Call the API with METHOD, a symbol like `get', on PATH.
PARAMS is an alist of query parameters; those that are nil are left
out.  BODY is sent as JSON; it is given to `json-serialize', so arrays
must be vectors.  Return the response as an alist, or nil if it is
empty.  If THEN is non-nil, call it with the response instead,
asynchronously.  This uses the built-in `url' library."
  (let* ((query (seq-filter #'cdr params))
         (url (concat bangumi-api-server path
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

(defun bangumi--fetch-pages (path params then)
  "Call THEN with all items of the paged list at PATH with PARAMS.
The items are fetched 50 at a time, asynchronously."
  (let ((limit 50) (found nil))
    (cl-labels
        ((fetch (offset)
           (bangumi-request
            'get path
            :params `(,@params (limit . ,limit) (offset . ,offset))
            :then (lambda (response)
                    (setq found (append found (alist-get 'data response)))
                    (if (< (+ offset limit) (or (alist-get 'total response) 0))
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
  (let ((cn (alist-get 'name_cn subject)))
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

(defun bangumi--fetch-cover (url subject-id)
  "Fetch the cover at URL, and show it if SUBJECT-ID is still shown."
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
           (bangumi--show-cover data url subject-id))))
     nil t t)))

(defun bangumi--show-cover (data url subject-id)
  "Show the cover DATA from URL in the details, if they show SUBJECT-ID."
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
             (create-image data nil t
                           :max-width (* 7 (car bangumi-cover-size))
                           :max-height (* 16 (cdr bangumi-cover-size)))))
           ((and (bound-and-true-p kitty-graphics-mode)
                 (fboundp 'kitty-gfx-display-image))
            ;; It shows files only, so write a temporary one, which it
            ;; deletes with the image.
            (let ((file (make-temp-file "bangumi-cover-" nil
                                        (or (file-name-extension url t) ".jpg"))))
              (let ((coding-system-for-write 'no-conversion))
                (write-region data nil file nil 'silent))
              (let ((overlay (ignore-errors
                               (kitty-gfx-display-image
                                file start (1+ start)
                                (min (car bangumi-cover-size)
                                     (- (window-body-width window) 2))
                                (cdr bangumi-cover-size)))))
                (if (overlayp overlay)
                    (overlay-put overlay 'kitty-gfx-delete-file file)
                  (delete-file file)))))))))))

;;;; Episodes

(defvar-local bangumi--subject-id nil
  "The subject whose episodes are listed.")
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
  "b"   #'bangumi-episode-browse)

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
    (setq bangumi--subject-id subject-id)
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
