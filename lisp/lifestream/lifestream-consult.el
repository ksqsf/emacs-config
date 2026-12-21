;;; lifestream-consult.el --- Recent documents in consult-buffer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This adds recent documents to `consult-buffer': mail, web pages, notes and
;; so on, see `lifestream-consult-kinds'.  Type "l SPC" there to see only
;; these.  Files that `consult-buffer' offers anyway are left out.
;;
;; Lifestream loads this file after Consult.  To turn it off, set
;; `lifestream-consult-buffer' to nil.

;;; Code:

(require 'lifestream-view)

(defvar consult-buffer-sources)
(defvar consult--buffer-display)
(defvar recentf-list)
;; Declared here since `lifestream-consult--documents' binds it.  If the
;; native compiler took it for a lexical variable, that would do nothing.
(defvar lifestream--providers)

(defcustom lifestream-consult-limit 100
  "How many recent documents to look at for `consult-buffer'."
  :group 'lifestream
  :type 'natnum)

(defcustom lifestream-consult-kinds '("file" "note" "mail" "web" "feed")
  "Kinds of documents to offer in `consult-buffer'.
Providers of other kinds are not asked for documents, as that may be slow."
  :group 'lifestream
  :type '(repeat string))

(defvar lifestream-consult--history nil)

(defun lifestream-consult--documents ()
  "Return the documents to offer, latest first."
  (lifestream--flush-quietly)
  (let ((known (make-hash-table :test #'equal)))
    (dolist (file (append (bound-and-true-p recentf-list)
                          (delq nil (mapcar #'buffer-file-name (buffer-list)))))
      (puthash (expand-file-name file) t known))
    (cl-remove-if
     (lambda (doc)
       (let ((key (lifestream-doc-key doc))
             (kind (lifestream-doc-kind doc))
             (file (lifestream-doc-file doc)))
         (or (not (member kind lifestream-consult-kinds))
             ;; Other documents can be in a file, but are not that file.
             (and (or (equal key file)
                      (when-let* ((provider (car (lifestream--parse-key key))))
                        (lifestream-provider-locate provider)))
                  (gethash file known)))))
     (with-temp-buffer
       (setq lifestream--limit lifestream-consult-limit
             lifestream--visits t)
       ;; Do not make providers list documents that are left out anyway.
       (let ((lifestream--providers
              (cl-remove-if-not (lambda (provider)
                                  (member (lifestream-provider-kind provider)
                                          lifestream-consult-kinds))
                                lifestream--providers)))
         (take lifestream--limit (lifestream--past)))))))

(defun lifestream-consult--items ()
  "Return the candidates, strings with the property `lifestream-document'."
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar
     (lambda (doc)
       (let ((name (concat (lifestream--glyph (lifestream-doc-kind doc)
                                              (lifestream-doc-key doc) nil)
                           " " (lifestream-doc-title doc))))
         ;; Consult finds the candidate by its text.
         (when (gethash name seen)
           (setq name (format "%s (%s)" name (abbreviate-file-name
                                              (lifestream-doc-file doc)))))
         (let ((base name) (n 1))
           (while (gethash name seen)
             (setq name (format "%s <%d>" base (cl-incf n)))))
         (puthash name t seen)
         (propertize name 'lifestream-document doc)))
     (lifestream-consult--documents))))

(defun lifestream-consult--annotate (candidate)
  "Return the time, kind and place of CANDIDATE."
  (let* ((doc (get-text-property 0 'lifestream-document candidate))
         (time (lifestream-doc-time doc)))
    (format "%s  [%s] %s"
            (format-time-string (if (= (time-to-days time) (time-to-days nil))
                                    " %H:%M" "%d %b")
                                time)
            (lifestream-doc-kind doc)
            (abbreviate-file-name (lifestream-doc-file doc)))))

(defun lifestream-consult--open (candidate)
  "Open CANDIDATE."
  (lifestream--open (get-text-property 0 'lifestream-document candidate)
                    consult--buffer-display))

(defvar lifestream-consult-source
  (list :name "Lifestream"
        :narrow ?l
        :category 'lifestream
        :history 'lifestream-consult--history
        :enabled (lambda () (and lifestream-consult-buffer lifestream-mode))
        :items #'lifestream-consult--items
        :annotate #'lifestream-consult--annotate
        :action #'lifestream-consult--open)
  "Source of recent documents for `consult-buffer'.")

(with-eval-after-load 'consult
  (add-to-list 'consult-buffer-sources 'lifestream-consult-source t))

(provide 'lifestream-consult)
;;; lifestream-consult.el ends here
