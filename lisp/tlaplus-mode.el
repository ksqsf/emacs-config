;;; tlaplus-mode.el --- Major mode for TLA+ and PlusCal  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Author: ksqsf <i@ksqsf.moe>
;; Homepage: https://github.com/ksqsf/emacs-config
;; Keywords: languages, tla+, pluscal, formal methods
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; `tlaplus-mode' edits TLA+ modules, including PlusCal algorithms, which
;; are highlighted as code although they live inside a TLA+ comment.
;; `tlaplus-cfg-mode' edits TLC model files.
;;
;; The columns of /\ and \/ are part of the meaning of a TLA+ formula.
;; So nothing here reindents existing lines behind your back: TAB leaves
;; a line that is already at a plausible column alone, pressing it again
;; cycles through the other plausible columns, and `indent-region' does
;; nothing.  M-RET starts a new item of the current junction list.
;;
;; The commands need Java and tla2tools.jar; see `tlaplus-tools-jar'.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'imenu)
(require 'seq)
(require 'subr-x)
(require 'xref)

(defvar flymake-diagnostic-functions)
(declare-function flymake-make-diagnostic "flymake")

(defgroup tlaplus nil
  "Editing TLA+ specifications."
  :group 'languages
  :prefix "tlaplus-")

(defcustom tlaplus-indent-offset 2
  "Basic indentation step."
  :type 'natnum
  :safe #'natnump)

(defcustom tlaplus-tools-jar nil
  "Location of tla2tools.jar.
If nil, use $TLA2TOOLS_JAR or look in some common directories."
  :type '(choice (const :tag "Search" nil) file))

(defcustom tlaplus-java-program "java"
  "Java executable."
  :type 'string)

(defcustom tlaplus-java-options '("-XX:+UseParallelGC")
  "Options given to Java when it runs TLC."
  :type '(repeat string))

(defcustom tlaplus-tlc-options '("-workers" "auto")
  "Options given to TLC."
  :type '(repeat string))

(defcustom tlaplus-library-path nil
  "Extra directories in which to look for modules."
  :type '(repeat directory))

;;;; Syntax

(defvar tlaplus-mode-syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?\( "()1n" st)
    (modify-syntax-entry ?\) ")(4n" st)
    (modify-syntax-entry ?* ". 23n" st)
    (modify-syntax-entry ?\n "> b" st)
    (modify-syntax-entry ?\" "\"" st)
    (modify-syntax-entry ?_ "_" st)
    ;; `\' is an escape only in strings, and starts a comment only in
    ;; `\*'.  See `tlaplus--syntax-propertize'.
    (modify-syntax-entry ?\\ "." st)
    (dolist (c (string-to-list "'/+-=<>&|~!@#$%^:;,.?`"))
      (modify-syntax-entry c "." st))
    st)
  "Syntax table of `tlaplus-mode' and `tlaplus-cfg-mode'.")

(defconst tlaplus--syntax-propertize
  (syntax-propertize-rules
   ("\\(\\\\\\)\\*" (1 "< b"))
   ("\\(\\\\\\)[\"\\\\]"
    (1 (when (save-excursion (nth 3 (syntax-ppss (match-beginning 0))))
         (string-to-syntax "\\"))))))

(defconst tlaplus--pcal-start-re
  "(\\*+[ \t\n]*--\\(?:fair[ \t]+\\)?algorithm\\_>")

(defun tlaplus--pcal-state-p (state)
  "Non-nil if parser STATE is inside the comment of a PlusCal algorithm."
  (and (nth 4 state)
       (save-excursion
         (save-match-data
           (let ((case-fold-search nil))
             (goto-char (nth 8 state))
             (looking-at-p tlaplus--pcal-start-re))))))

(defun tlaplus--line-comment-p (pos)
  "Non-nil if a `\\*' precedes POS on its line, not counting strings."
  (save-excursion
    (goto-char pos)
    (let ((bol (pos-bol)) found)
      (while (and (not found) (search-backward "\\*" bol t))
        (setq found (= 0 (% (how-many "\"" bol (point)) 2))))
      found)))

(defun tlaplus--in-string-on-line-p (pos)
  "Non-nil if an odd number of quotes precede POS on its line."
  (save-excursion
    (goto-char pos)
    (= 1 (% (how-many "\"" (pos-bol) pos) 2))))

(defun tlaplus--code-p (&optional pos)
  "Non-nil if POS is in code, be it TLA+ or PlusCal."
  (save-match-data
    (let* ((pos (or pos (point)))
           (state (save-excursion (syntax-ppss pos))))
      (or (not (nth 8 state))
          (and (eql (nth 4 state) 1)
               (tlaplus--pcal-state-p state)
               (not (tlaplus--line-comment-p pos))
               (not (tlaplus--in-string-on-line-p pos)))))))

(defun tlaplus--pcal-p (&optional pos)
  "Non-nil if POS is in a PlusCal algorithm."
  (tlaplus--pcal-state-p (save-excursion (syntax-ppss (or pos (point))))))

;;;; Words

(defconst tlaplus-keywords
  '("ACTION" "ASSUME" "ASSUMPTION" "AXIOM" "BY" "CASE" "CHOOSE" "CONSTANT"
    "CONSTANTS" "COROLLARY" "DEF" "DEFINE" "DEFS" "DOMAIN" "ELSE" "ENABLED"
    "EXCEPT" "EXTENDS" "HAVE" "HIDE" "IF" "IN" "INSTANCE" "LAMBDA" "LEMMA"
    "LET" "LOCAL" "MODULE" "NEW" "OBVIOUS" "OMITTED" "ONLY" "OTHER" "PICK"
    "PROOF" "PROPOSITION" "PROVE" "QED" "RECURSIVE" "STATE" "SUBSET"
    "SUFFICES" "TAKE" "TEMPORAL" "THEN" "THEOREM" "UNCHANGED" "UNION" "USE"
    "VARIABLE" "VARIABLES" "WITH" "WITNESS")
  "Reserved words of TLA+.")

(defconst tlaplus-constants '("TRUE" "FALSE" "BOOLEAN" "STRING")
  "Built-in constants of TLA+.")

(defconst tlaplus-builtins
  '("Nat" "Int" "Real" "Infinity" "Seq" "Head" "Tail" "Append" "Len" "SubSeq"
    "SelectSeq" "Cardinality" "IsFiniteSet" "Print" "PrintT" "Assert"
    "ToString" "TLCGet" "TLCSet" "TLCEval" "Permutations" "SortSeq"
    "RandomElement" "JavaTime" "Any" "IsABag" "BagToSet" "SetToBag" "BagIn"
    "EmptyBag" "CopiesIn" "BagCup" "BagUnion" "SubBag" "BagOfAll"
    "BagCardinality" "RandomSubset" "RandomSetOfSubsets")
  "Operators defined by the standard modules.")

(defconst tlaplus-modules
  '("Bags" "FiniteSets" "Integers" "Naturals" "Randomization" "Reals"
    "RealTime" "Sequences" "TLC" "TLCExt" "TLAPS" "Toolbox")
  "Standard modules.")

(defconst tlaplus-pcal-keywords
  '("algorithm" "assert" "await" "begin" "call" "define" "do" "either" "else"
    "elsif" "end" "fair" "goto" "if" "macro" "or" "print" "procedure"
    "process" "return" "skip" "then" "variable" "variables" "when" "while"
    "with")
  "Reserved words of PlusCal.")

(defconst tlaplus-backslash-operators
  '("\\A" "\\AA" "\\E" "\\EE" "\\in" "\\notin" "\\cup" "\\cap" "\\union"
    "\\intersect" "\\subseteq" "\\subset" "\\supseteq" "\\supset" "\\X"
    "\\times" "\\o" "\\circ" "\\div" "\\leq" "\\geq" "\\lnot" "\\land"
    "\\lor" "\\equiv" "\\neg" "\\prec" "\\succ" "\\preceq" "\\succeq"
    "\\sim" "\\simeq" "\\approx" "\\oplus" "\\ominus" "\\otimes" "\\sqcup"
    "\\sqcap")
  "Operators that start with a backslash.")

(defvar tlaplus-prettify-symbols-alist
  '(("/\\" . ?∧) ("\\/" . ?∨) ("\\land" . ?∧) ("\\lor" . ?∨)
    ("~" . ?¬) ("\\lnot" . ?¬) ("\\neg" . ?¬)
    ("=>" . ?⇒) ("<=>" . ?⇔) ("\\equiv" . ?≡) ("==" . ?≜)
    ("\\A" . ?∀) ("\\E" . ?∃) ("\\in" . ?∈) ("\\notin" . ?∉)
    ("\\cup" . ?∪) ("\\union" . ?∪) ("\\cap" . ?∩) ("\\intersect" . ?∩)
    ("\\subseteq" . ?⊆) ("\\subset" . ?⊂) ("\\supseteq" . ?⊇)
    ("\\X" . ?×) ("\\times" . ?×) ("\\o" . ?∘) ("\\circ" . ?∘)
    ("\\div" . ?÷) ("#" . ?≠) ("/=" . ?≠) ("<=" . ?≤) ("=<" . ?≤)
    ("\\leq" . ?≤) (">=" . ?≥) ("\\geq" . ?≥)
    ("<<" . ?⟨) (">>" . ?⟩) ("|->" . ?↦) ("->" . ?→) ("<-" . ?←)
    ("[]" . ?□) ("<>" . ?◇) ("~>" . ?⇝))
  "Value of `prettify-symbols-alist' in TLA+ buffers.
It has an effect only if you turn on `prettify-symbols-mode'.  The
symbols are narrower than the text, so columns look different.")

(defconst tlaplus--name-re "[[:alnum:]_]*[[:alpha:]][[:alnum:]_]*")

(defconst tlaplus--definition-re
  (concat "^[ \t]*\\(?:\\(?:LOCAL\\|LET\\|IN[ \t]+LET\\)[ \t]+\\)?"
          "\\(" tlaplus--name-re "\\)"
          "\\(?:[ \t]*(.*?)\\|[ \t]*\\[.*?\\]\\)?"
          "[ \t]*==\\(?:[^=]\\|$\\)")
  "Matches a definition; group 1 is the name.")

(defconst tlaplus--theorem-re
  (concat "^[ \t]*\\(?:THEOREM\\|LEMMA\\|PROPOSITION\\|COROLLARY\\|ASSUME"
          "\\|ASSUMPTION\\|AXIOM\\)[ \t\n]+\\(" tlaplus--name-re
          "\\)[ \t]*==\\(?:[^=]\\|$\\)"))

(defconst tlaplus--pcal-unit-re
  (concat "\\_<\\(?:algorithm\\|process\\|procedure\\|macro\\)[ \t]+(?[ \t]*\\("
          tlaplus--name-re "\\)"))

(defconst tlaplus--label-re
  (concat "^[ \t]*\\(" tlaplus--name-re "\\):[+-]?\\(?:[^=:]\\|$\\)"))

(defconst tlaplus--module-re
  (concat "^[ \t]*-\\{4,\\}[ \t]*MODULE[ \t]+\\(" tlaplus--name-re
          "\\)[ \t]*-\\{4,\\}"))

;;;; Font lock

(defun tlaplus--syntactic-face (state)
  "Face for the string or comment described by STATE.
A PlusCal algorithm gets none, so that it is highlighted as code."
  (cond ((nth 3 state) 'font-lock-string-face)
        ((tlaplus--pcal-state-p state) nil)
        (t 'font-lock-comment-face)))

(defun tlaplus--skip-nested-comment (depth limit)
  "Move from comment nesting DEPTH down to 1, but not past LIMIT."
  (while (and (> depth 1)
              (if (re-search-forward "(\\*\\|\\*)" limit t)
                  t
                (goto-char limit)
                nil))
    (setq depth (if (eq (char-before) ?*) (1+ depth) (1- depth)))))

(defun tlaplus--match-pcal-inert (limit)
  "Find the next string or comment within PlusCal before LIMIT.
Group 1 matches a comment and group 2 a string."
  (let (found)
    (while (and (not found) (< (point) limit))
      (let ((start (point))
            (state (syntax-ppss)))
        (if (and (nth 4 state) (numberp (nth 4 state)) (> (nth 4 state) 1)
                 (tlaplus--pcal-state-p state))
            ;; A nested comment that began in an earlier chunk.
            (progn (tlaplus--skip-nested-comment (nth 4 state) limit)
                   (setq found (list start (point) start (point))))
          (if (not (re-search-forward "(\\*\\|\\\\\\*\\|\"" limit t))
              (goto-char limit)
            (let* ((beg (match-beginning 0))
                   (end (match-end 0))
                   (tok (match-string 0))
                   (st (save-excursion (syntax-ppss beg))))
              (goto-char end)
              (when (and (eql (nth 4 st) 1) (tlaplus--pcal-state-p st))
                (pcase tok
                  ("\\*" (goto-char (min limit (pos-eol)))
                   ;; The end of the algorithm may be on the same line.
                   (save-excursion
                     (goto-char end)
                     (when (search-forward "*)" (pos-eol) t)
                       (setq end (match-beginning 0))))
                   (when (> end (+ beg 2)) (goto-char end))
                   (setq found (list beg (point) beg (point))))
                  ("(*" (tlaplus--skip-nested-comment 2 limit)
                   (setq found (list beg (point) beg (point))))
                  (_ (re-search-forward "\\(?:[^\"\\\n]\\|\\\\.\\)*\"?"
                                        (min limit (pos-eol)) t)
                     (setq found (list beg (point) nil nil
                                       beg (point)))))))))))
    (when found
      (set-match-data found)
      t)))

(defun tlaplus--pcal-matcher (regexp)
  "Return a font-lock matcher for REGEXP in PlusCal only."
  (lambda (limit)
    (let (found)
      (while (and (not found) (re-search-forward regexp limit t))
        (setq found (save-match-data
                      (tlaplus--pcal-p (match-beginning 1)))))
      found)))

(defconst tlaplus-font-lock-keywords
  `((tlaplus--match-pcal-inert
     (1 'font-lock-comment-face t t)
     (2 'font-lock-string-face t t))
    (,tlaplus--module-re (0 'font-lock-comment-delimiter-face)
                         (1 'font-lock-type-face t))
    ("^[ \t]*\\(-\\{4,\\}\\|=\\{4,\\}\\)[ \t]*$"
     (1 'font-lock-comment-delimiter-face))
    (,tlaplus--theorem-re (1 'font-lock-function-name-face))
    (,tlaplus--definition-re (1 'font-lock-function-name-face))
    (,(concat "\\_<" (regexp-opt tlaplus-keywords) "\\_>")
     . 'font-lock-keyword-face)
    (,(concat "\\_<" (regexp-opt tlaplus-constants) "\\_>")
     . 'font-lock-constant-face)
    (,(concat "\\_<" (regexp-opt tlaplus-builtins) "\\_>")
     . 'font-lock-builtin-face)
    ("\\_<\\([WS]F_\\)" (1 'font-lock-keyword-face))
    ("<[0-9*+]+>[[:alnum:]_]*\\.?" . 'font-lock-constant-face)
    (,(tlaplus--pcal-matcher tlaplus--label-re)
     (1 'font-lock-constant-face))
    (,(tlaplus--pcal-matcher tlaplus--pcal-unit-re)
     (1 'font-lock-function-name-face))
    (,(tlaplus--pcal-matcher
       (concat "\\_<\\(" (regexp-opt tlaplus-pcal-keywords) "\\)\\_>"))
     (1 'font-lock-keyword-face))
    (,(tlaplus--pcal-matcher "\\_<\\(self\\|pc\\|stack\\|defaultInitValue\\)\\_>")
     (1 'font-lock-builtin-face))
    ("\\\\[[:alpha:]]+" . 'font-lock-operator-face)
    (,(regexp-opt '("/\\" "\\/" "<=>" "=>" "~>" "[]" "<>" "|->" "->" "<-"
                    "==" "/=" "#" "~" "@@" ":>" ":=" "||" "'" "@"))
     . 'font-lock-operator-face)
    ("\\_<[0-9]+\\_>" . 'font-lock-number-face))
  "Font lock keywords for `tlaplus-mode'.")

(defun tlaplus--prettify-p (start end match)
  "Whether to compose MATCH from START to END."
  (and (tlaplus--code-p start)
       (let ((ops "-+*/\\\\=<>|~#:&@")
             (before (char-before start))
             (after (char-after end)))
         (if (string-match-p "[[:alpha:]]\\'" match)
             (not (and after (memq (char-syntax after) '(?w ?_))))
           (not (or (and before (string-match-p (format "[%s]" ops)
                                                (string before)))
                    (and after
                         ;; `~\E' and `/\\/' are two operators each.
                         (not (eq after ?\\))
                         (string-match-p (format "[%s]" ops)
                                         (string after)))))))))

;;;; Indentation

(defconst tlaplus--unit-re
  (concat "\\(?:" (regexp-opt '("EXTENDS" "CONSTANT" "CONSTANTS" "VARIABLE"
                                "VARIABLES" "THEOREM" "LEMMA" "AXIOM"
                                "ASSUMPTION" "PROPOSITION" "COROLLARY"
                                "RECURSIVE" "LOCAL"))
          "\\_>\\|-\\{4,\\}\\|=\\{4,\\}\\)")
  "Matches the start of a line that belongs in column 0.")

(defun tlaplus--unit-start ()
  "Position of the closest line above that has text in column 0."
  (save-excursion
    (forward-line 0)
    (if (re-search-backward "^[^ \t\n]" nil t) (point) (point-min))))

(defun tlaplus--unmatched (opener closer limit)
  "Find the last word OPENER before point that has no CLOSER.
Do not search before LIMIT."
  (save-excursion
    (let ((re (concat "\\_<\\(?:\\(" opener "\\)\\|" closer "\\)\\_>"))
          (depth 0) found)
      (while (and (not found) (re-search-backward re limit t))
        (when (tlaplus--code-p)
          (cond ((not (match-beginning 1)) (setq depth (1+ depth)))
                ((> depth 0) (setq depth (1- depth)))
                (t (setq found (point))))))
      found)))

(defun tlaplus--column (pos)
  "Column of POS."
  (save-excursion (goto-char pos) (current-column)))

(defun tlaplus--junction-item-p ()
  "Non-nil if the /\\ or \\/ at point starts a list item.
Otherwise it is an infix operator, or not code."
  (and (tlaplus--code-p)
       (save-match-data
         (save-excursion
           (skip-chars-backward " \t")
           (or (bolp)
               (looking-back
                "/\\\\\\|\\\\/\\|==\\|=>\\|[:(,]\\|\\_<\\(?:THEN\\|ELSE\\|IN\\|IF\\)"
                (pos-bol)))))))

(defun tlaplus--junctions (limit)
  "Junction items that are open at the start of this line, innermost first.
Each is (COLUMN . OPERATOR).  Ignore those before LIMIT."
  (save-excursion
    (forward-line 0)
    (let ((min most-positive-fixnum) items)
      (while (and (> (point) limit) (> min 0))
        (forward-line -1)
        (unless (looking-at-p "[ \t]*$")
          (let ((eol (pos-eol)) line)
            (save-excursion
              (while (re-search-forward "/\\\\\\|\\\\/" eol t)
                (let ((beg (match-beginning 0)))
                  (when (and (>= beg limit)
                             (< (tlaplus--column beg) min)
                             (save-excursion
                               (goto-char beg)
                               (tlaplus--junction-item-p)))
                    (push (cons (tlaplus--column beg) (match-string 0))
                          line)))))
            (setq items (append items line)
                  min (min min (current-indentation))))))
      items)))

(defun tlaplus--candidates ()
  "Plausible columns for the current line of TLA+, best first."
  (save-excursion
    (forward-line 0)
    (let* ((case-fold-search nil)
           (bol (point))
           (after-blank (save-excursion
                          (or (bobp)
                              (progn (forward-line -1)
                                     (looking-at-p "[ \t]*$")))))
           (paren (nth 1 (syntax-ppss)))
           (unit (tlaplus--unit-start))
           (junctions (tlaplus--junctions (if paren (max unit paren) unit)))
           (let-pos (tlaplus--unmatched "LET" "IN" unit))
           (let-col (and let-pos
                         (save-excursion
                           (goto-char let-pos)
                           (forward-char 3)
                           (skip-chars-forward " \t")
                           (if (eolp)
                               (+ (tlaplus--column let-pos)
                                  tlaplus-indent-offset)
                             (current-column)))))
           (prev (save-excursion
                   (skip-chars-backward " \t\n")
                   (if (bobp) 0 (current-indentation))))
           (hanging (save-excursion
                      (skip-chars-backward " \t\n")
                      (looking-back
                       "=\\|=>\\|:\\|\\_<\\(?:THEN\\|ELSE\\|IN\\|LET\\|EXTENDS\\|VARIABLES?\\|CONSTANTS?\\)"
                       (pos-bol))))
           (definition (looking-at-p tlaplus--definition-re))
           (paren-col (and paren
                           (save-excursion
                             (goto-char paren)
                             (forward-char)
                             (skip-chars-forward " \t")
                             (if (eolp)
                                 (+ (save-excursion (goto-char paren)
                                                    (current-indentation))
                                    tlaplus-indent-offset)
                               (current-column)))))
           (contents (mapcar (lambda (j) (+ 3 (car j))) junctions)))
      (skip-chars-forward " \t")
      (delete-dups
       (delq
        nil
        (cond
         ((looking-at-p tlaplus--unit-re) (list 0))
         ((looking-at "/\\\\\\|\\\\/")
          (let ((op (match-string 0)))
            (append (mapcar (lambda (j) (and (equal (cdr j) op) (car j)))
                            junctions)
                    (and hanging (list (+ prev tlaplus-indent-offset)))
                    (list paren-col)
                    contents
                    (list prev (+ prev tlaplus-indent-offset)))))
         ((looking-at-p "[])}]")
          (list (and paren (tlaplus--column paren)) prev))
         ((looking-at-p "IN\\_>")
          (list (and let-pos (tlaplus--column let-pos)) prev))
         ((looking-at-p "THEN\\_>")
          (let ((if-pos (tlaplus--unmatched "IF" "THEN" unit)))
            (list (and if-pos (+ 3 (tlaplus--column if-pos)))
                  (and if-pos (tlaplus--column if-pos))
                  prev)))
         ((looking-at-p "ELSE\\_>")
          (let ((then-pos (tlaplus--unmatched "THEN" "ELSE" unit)))
            (list (and then-pos (tlaplus--column then-pos)) prev)))
         (definition (list let-col 0))
         ((and after-blank (not paren) (= (point) (pos-eol)))
          (append (list let-col 0) contents))
         (t
          (goto-char bol)
          (append (and hanging (list (+ prev tlaplus-indent-offset)))
                  contents
                  (list paren-col let-col prev
                        (+ prev tlaplus-indent-offset) 0)))))))))

(defun tlaplus--pcal-opener-column (word)
  "Indentation of the line with the PlusCal WORD that is still open."
  (save-excursion
    (forward-line 0)
    (let ((re (concat "\\_<\\(end[ \t]+\\)?" word "\\_>"))
          (limit (or (nth 8 (syntax-ppss)) (point-min)))
          (depth 0) found)
      (while (and (not found) (re-search-backward re limit t))
        ;; Searching backward may match only the second word of `end if'.
        (let ((end-p (or (match-beginning 1)
                         (looking-back "\\_<end[ \t]+" (pos-bol)))))
          (when (tlaplus--code-p)
            (cond (end-p (goto-char (pos-bol))
                         (setq depth (1+ depth))
                         ;; Openers of the same line precede the `end'.
                         (save-excursion
                           (let ((eol (pos-eol)))
                             (while (re-search-forward re eol t)
                               (unless (match-beginning 1)
                                 (setq depth (1- depth))))))
                         (when (< depth 0)
                           (setq found (current-indentation))))
                  ((> depth 0) (setq depth (1- depth)))
                  (t (setq found (current-indentation)))))))
      found)))

(defun tlaplus--pcal-candidates ()
  "Plausible columns for the current line of PlusCal, best first."
  (save-excursion
    (forward-line 0)
    (let* ((case-fold-search nil)
           (start (nth 8 (syntax-ppss)))
           (step tlaplus-indent-offset)
           (prev (save-excursion
                   (skip-chars-backward " \t\n" start)
                   (forward-line 0)
                   (while (and (> (point) start)
                               (looking-at-p "[ \t]*\\\\\\*"))
                     (forward-line -1))
                   (point)))
           (indent (save-excursion (goto-char prev) (current-indentation)))
           (opens (save-excursion
                    (goto-char prev)
                    (or (looking-at-p
                         (concat ".*\\(?:\\_<\\(?:begin\\|do\\|then\\|else"
                                 "\\|either\\|or\\|variables?\\|define\\)"
                                 "\\|{\\|(\\)[ \t]*\\(?:\\\\\\*.*\\)?$"))
                        (looking-at-p (concat "[ \t]*" tlaplus--name-re
                                              ":[+-]?[ \t]*$"))
                        (looking-at-p "[ \t]*\\(?:macro\\)\\_>.*)[ \t]*$"))))
           (base (if opens (+ indent step) indent))
           (label (save-excursion
                    (and (re-search-backward tlaplus--label-re start t)
                         (current-indentation)))))
      (skip-chars-forward " \t")
      (delete-dups
       (delq
        nil
        (cond
         ((looking-at "end[ \t]+\\([a-z]+\\)")
          (list (tlaplus--pcal-opener-column (match-string 1)) indent))
         ((looking-at-p "\\(?:else\\|elsif\\)\\_>")
          (list (tlaplus--pcal-opener-column "if") indent))
         ((looking-at-p "or\\_>")
          (list (tlaplus--pcal-opener-column "either") indent))
         ((looking-at-p "\\(?:begin\\|variables?\\)\\_>")
          (list (save-excursion
                  (and (re-search-backward
                        "\\_<\\(?:algorithm\\|process\\|procedure\\|macro\\)\\_>"
                        start t)
                       (current-indentation)))
                0))
         ((looking-at-p
           "\\(?:\\(?:fair[+ \t]+\\)?process\\|procedure\\|macro\\|define\\)\\_>")
          (list 0 indent))
         ((looking-at-p "}") (list (max 0 (- indent step)) indent))
         ((and label (not opens)
               (save-excursion (forward-line 0)
                               (looking-at-p tlaplus--label-re)))
          (list label base))
         (t (append (list base)
                    (mapcar (lambda (j) (+ 3 (car j)))
                            (tlaplus--junctions prev))
                    (list (and label (+ label step)) label
                          (+ base step) (max 0 (- base step)) 0)))))))))

(defun tlaplus-indent-line ()
  "Indent the current line.
TAB does not move a line that is already at a plausible column.
Pressing TAB again at the indentation cycles through the candidates."
  (interactive)
  (let* ((state (save-excursion (syntax-ppss (pos-bol))))
         (tab (memq this-command '(indent-for-tab-command
                                   tlaplus-indent-line)))
         (at-indent (<= (current-column) (current-indentation)))
         (blank (save-excursion (forward-line 0) (looking-at-p "[ \t]*$")))
         (current (current-indentation))
         (cands
          (cond ((tlaplus--pcal-state-p state)
                 (if (save-excursion (forward-line 0)
                                     (looking-at-p "[ \t]*\\*+)"))
                     (list current 0)
                   (tlaplus--pcal-candidates)))
                ((nth 4 state)
                 (list (save-excursion
                         (forward-line 0)
                         (skip-chars-backward " \t\n")
                         (forward-line 0)
                         (skip-chars-forward " \t")
                         ;; Align with the text after the opening `(*'.
                         (when (looking-at "(\\*+[ \t]*")
                           (goto-char (match-end 0)))
                         (current-column))))
                (t (tlaplus--candidates))))
         (tail (memql current cands))
         (target (cond ((and tab at-indent tail (eq last-command this-command))
                        (or (cadr tail) (car cands)))
                       ((and tab tail (not blank)) current)
                       (t (or (car cands) 0)))))
    (if at-indent
        (indent-line-to target)
      (save-excursion (indent-line-to target)))))

(defun tlaplus-indent-region (_start _end)
  "Do nothing, because indentation is significant in TLA+.
Use `indent-rigidly' to move a block."
  (when (memq this-command '(indent-region indent-for-tab-command))
    (message "Indentation is significant in TLA+; use %s to shift the block"
             (substitute-command-keys "\\[indent-rigidly]"))))

(defun tlaplus-insert-junction (&optional outer)
  "Start a new item of the junction list around point on a new line.
With prefix argument OUTER, go that many lists further out."
  (interactive "P")
  (let ((items (save-excursion
                 (let ((unit (save-excursion (forward-line 1)
                                             (tlaplus--unit-start)))
                       (paren (nth 1 (syntax-ppss))))
                   (tlaplus--junctions-at-point
                    (if paren (max unit paren) unit))))))
    (let ((item (nth (if outer (prefix-numeric-value outer) 0) items)))
      (unless item (user-error "Not in a junction list"))
      (delete-horizontal-space)
      (insert "\n")
      (indent-to (car item))
      (insert (cdr item) " "))))

(defun tlaplus--junctions-at-point (limit)
  "Like `tlaplus--junctions', but include the line up to point.
Ignore items before LIMIT."
  (let (items)
    (save-excursion
      (while (re-search-backward "/\\\\\\|\\\\/" (max limit (pos-bol)) t)
        (when (tlaplus--junction-item-p)
          (push (cons (current-column) (match-string 0)) items))))
    (append (nreverse items)
            (seq-filter (lambda (j) (< (car j) (current-indentation)))
                        (tlaplus--junctions limit)))))

;;;; Definitions: Imenu, completion, Xref

(defun tlaplus--scan (regexp)
  "Return (NAME . POSITION) for each match of REGEXP in code."
  (let ((case-fold-search nil) result)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (let ((name (match-string-no-properties 1))
              (pos (match-beginning 1)))
          (goto-char (match-end 1))
          (when (tlaplus--code-p pos)
            (push (cons name pos) result)))))
    (nreverse result)))

(defun tlaplus--declarations ()
  "Return (NAME . POSITION) for each declared constant and variable."
  (let ((case-fold-search nil) result)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t]*\\(?:CONSTANTS?\\|VARIABLES?\\)\\_>" nil t)
        (when (tlaplus--code-p (match-beginning 0))
          (let ((more t))
            (while more
              (forward-comment (buffer-size))
              (setq more nil)
              (when (looking-at tlaplus--name-re)
                (push (cons (match-string-no-properties 0) (point)) result)
                (goto-char (match-end 0))
                (when (looking-at "[ \t]*([_, \t]*)")
                  (goto-char (match-end 0)))
                (forward-comment (buffer-size))
                (when (eq (char-after) ?,)
                  (forward-char)
                  (setq more t))))))))
    (nreverse result)))

(defun tlaplus--definitions ()
  "Return (NAME . POSITION) for everything that this buffer defines."
  (append (tlaplus--declarations)
          (tlaplus--scan tlaplus--definition-re)
          (tlaplus--scan tlaplus--theorem-re)
          (tlaplus--pcal-units)))

(defun tlaplus--pcal-units ()
  "Return (NAME . POSITION) for PlusCal processes, procedures and macros."
  (seq-filter (lambda (d) (tlaplus--pcal-p (cdr d)))
              (tlaplus--scan tlaplus--pcal-unit-re)))

(defun tlaplus--imenu-index ()
  "Create an Imenu index."
  (append
   (tlaplus--scan tlaplus--definition-re)
   (seq-keep (pcase-lambda (`(,title . ,items))
               (and items (cons title items)))
             (list (cons "Declarations" (tlaplus--declarations))
                   (cons "Theorems" (tlaplus--scan tlaplus--theorem-re))
                   (cons "PlusCal" (tlaplus--pcal-units))))))

(defun tlaplus-current-definition ()
  "Name of the top-level definition around point, or nil."
  (save-excursion
    (end-of-line)
    (let ((case-fold-search nil) name)
      (while (and (not name) (re-search-backward "^[[:alnum:]_]" nil t))
        (cond ((or (looking-at tlaplus--definition-re)
                   (looking-at tlaplus--theorem-re))
               (setq name (match-string-no-properties 1)))
              ((looking-at-p tlaplus--unit-re) (setq name 'none))))
      (and (stringp name) name))))

(defun tlaplus--imported-modules ()
  "Names of the modules that this buffer extends or instantiates."
  (let ((case-fold-search nil) result)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "\\_<\\(?:EXTENDS\\|INSTANCE\\)\\_>" nil t)
        (when (tlaplus--code-p (match-beginning 0))
          (let ((more t))
            (while more
              (forward-comment (buffer-size))
              (setq more nil)
              (when (looking-at tlaplus--name-re)
                (push (match-string-no-properties 0) result)
                (goto-char (match-end 0))
                (forward-comment (buffer-size))
                (when (eq (char-after) ?,)
                  (forward-char)
                  (setq more t))))))))
    (nreverse result)))

(defun tlaplus--module-file (module)
  "File of MODULE, or nil if it is not in a known directory."
  (locate-file (concat module ".tla")
               (cons default-directory tlaplus-library-path)))

(defun tlaplus--call-with-module (file fn)
  "Call FN in a buffer with the contents of FILE."
  (if-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (save-restriction (widen) (funcall fn)))
    (let ((dir default-directory))
      (with-temp-buffer
        (insert-file-contents file)
        (setq default-directory dir)
        (tlaplus--setup-syntax)
        (funcall fn)))))

(defun tlaplus--map-imports (fn)
  "Call FN with each file that this buffer imports, directly or not."
  (let ((queue (tlaplus--imported-modules)) seen)
    (while queue
      (let ((module (pop queue)))
        (unless (member module seen)
          (push module seen)
          (when-let* ((file (tlaplus--module-file module)))
            (funcall fn file)
            (setq queue
                  (append queue
                          (tlaplus--call-with-module
                           file #'tlaplus--imported-modules)))))))))

(defun tlaplus-completion-at-point ()
  "Complete keywords, operators, modules and definitions."
  (when (tlaplus--code-p)
    (let* ((case-fold-search nil)
           (end (point))
           (start (save-excursion
                    (skip-chars-backward "[:alnum:]_")
                    (when (eq (char-before) ?\\) (backward-char))
                    (point))))
      (when (< start end)
        (list start end
              (cond
               ((eq (char-after start) ?\\) tlaplus-backslash-operators)
               ((save-excursion
                  (goto-char start)
                  (looking-back
                   "\\_<\\(?:EXTENDS[ \t]+[[:alnum:]_, \t]*\\|INSTANCE[ \t]+\\)"
                   (pos-bol)))
                (append (mapcar #'file-name-base
                                (directory-files default-directory nil
                                                 "\\.tla\\'"))
                        tlaplus-modules))
               (t
                (completion-table-dynamic
                 (lambda (_)
                   (let ((names (mapcar #'car (tlaplus--definitions))))
                     (tlaplus--map-imports
                      (lambda (file)
                        (setq names
                              (append names
                                      (tlaplus--call-with-module
                                       file
                                       (lambda ()
                                         (mapcar #'car
                                                 (tlaplus--definitions))))))))
                     (delete-dups
                      (append names tlaplus-builtins tlaplus-keywords
                              tlaplus-constants
                              (and (tlaplus--pcal-p)
                                   tlaplus-pcal-keywords)))))
                 t)))
              :exclusive 'no)))))

(defun tlaplus--xref-backend () "Xref backend for TLA+." 'tlaplus)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql 'tlaplus)))
  (thing-at-point 'symbol t))

(cl-defmethod xref-backend-identifier-completion-table
  ((_backend (eql 'tlaplus)))
  (delete-dups (mapcar #'car (tlaplus--definitions))))

(cl-defmethod xref-backend-definitions ((_backend (eql 'tlaplus)) identifier)
  (let* ((summary (lambda (pos)
                    (save-excursion
                      (goto-char pos)
                      (string-trim (buffer-substring (pos-bol) (pos-eol))))))
         (result
          (save-restriction
            (widen)
            (seq-keep (lambda (d)
                        (when (equal (car d) identifier)
                          (xref-make (funcall summary (cdr d))
                                     (xref-make-buffer-location
                                      (current-buffer) (cdr d)))))
                      (tlaplus--definitions)))))
    (when-let* ((file (tlaplus--module-file identifier)))
      (push (xref-make (concat "MODULE " identifier)
                       (xref-make-file-location file 1 0))
            result))
    (tlaplus--map-imports
     (lambda (file)
       (setq result
             (append
              result
              (tlaplus--call-with-module
               file
               (lambda ()
                 (seq-keep
                  (lambda (d)
                    (when (equal (car d) identifier)
                      (xref-make (funcall summary (cdr d))
                                 (xref-make-file-location
                                  file (line-number-at-pos (cdr d))
                                  (tlaplus--column (cdr d))))))
                  (tlaplus--definitions))))))))
    result))

;;;; Tools

(defun tlaplus--jar ()
  "Return the location of tla2tools.jar, or signal an error."
  (let ((file (or tlaplus-tools-jar
                  (getenv "TLA2TOOLS_JAR")
                  (locate-file "tla2tools.jar"
                               '("/usr/local/lib" "/usr/local/share/java"
                                 "/usr/share/java" "/usr/share/java/tla-tools"
                                 "~/.local/lib" "~/.local/share/java"
                                 "/opt/homebrew/lib" "/opt/TLA+Toolbox")))))
    (unless (and file (file-readable-p file))
      (user-error "Cannot find tla2tools.jar; set `tlaplus-tools-jar'"))
    (expand-file-name file)))

(defun tlaplus--java (class &optional java-options directories)
  "Command line, as a list, that runs CLASS of the TLA+ tools.
JAVA-OPTIONS go before the class.  Look for modules in DIRECTORIES
in addition to `tlaplus-library-path'."
  (let ((dirs (mapcar #'expand-file-name
                      (append directories tlaplus-library-path))))
    `(,tlaplus-java-program
      ,@java-options
      ,@(and dirs (list (concat "-DTLA-Library="
                                (string-join dirs path-separator))))
      "-cp" ,(tlaplus--jar) ,class)))

(defvar-local tlaplus--source nil
  "The TLA+ file that this compilation buffer is about.")
(put 'tlaplus--source 'permanent-local t)

(defun tlaplus--error-file ()
  "File of the error whose location has just been matched.
Use the module if the message names one."
  (let ((module (match-string 5)))
    (cond (module (concat module ".tla"))
          ((save-excursion
             (save-match-data
               (and (re-search-backward "^Parsing file \\(.+\\)$" nil t)
                    (match-string-no-properties 1)))))
          (tlaplus--source)
          (t "*unknown*"))))

(defconst tlaplus--error-regexp-alist
  (let ((range (concat "[Ll]ine \\([0-9]+\\), col\\(?:umn\\)? \\([0-9]+\\)"
                       " to line \\([0-9]+\\), col\\(?:umn\\)? \\([0-9]+\\)"
                       " \\(?:of module\\|in\\) \\([[:alnum:]_]+\\)")))
    `(;; A step of a counterexample.
      (,(concat "^\\(?:State \\)?[0-9]+: <.*?" range ">?")
       tlaplus--error-file (1 . 3) (2 . 4) 0)
      ;; Semantic errors, and nested expressions of an evaluation error.
      (,(concat "^\\(?:[0-9]+\\. \\)?" range)
       tlaplus--error-file (1 . 3) (2 . 4) 2)
      ;; Syntax errors.
      ("^\\(?:Encountered\\|Lexical error\\|Was expecting\\).*? at line \\([0-9]+\\), column \\([0-9]+\\)"
       tlaplus--error-file 1 2 2)
      ;; PlusCal.
      ("^ +line \\([0-9]+\\), column \\([0-9]+\\)\\.?$"
       tlaplus--error-file 1 2 2)))
  "Value of `compilation-error-regexp-alist' for the TLA+ tools.")

(defvar tlaplus-compilation-font-lock-keywords
  '(("^\\(?:Error:\\|\\*\\*\\*.*\\|Unrecoverable error:\\|Semantic errors:\\).*"
     . 'compilation-error)
    ("^Warning:.*" . 'compilation-warning)
    ("^Model checking completed\\. No error has been found\\."
     . 'compilation-info)
    ("^State [0-9]+:" . 'bold)
    ("^\\(?:/\\\\ \\)?\\([[:alnum:]_]+\\) = " 1 'font-lock-variable-name-face))
  "Extra highlighting in `tlaplus-compilation-mode'.")

(defun tlaplus--compilation-finish (buffer _status)
  "Reread the source of compilation BUFFER if a tool has changed it."
  (when-let* ((source (buffer-local-value 'tlaplus--source buffer))
              (visiting (find-buffer-visiting source)))
    (with-current-buffer visiting
      (unless (or (buffer-modified-p) (verify-visited-file-modtime))
        (revert-buffer t t t)))))

(define-compilation-mode tlaplus-compilation-mode "TLA+ Tools"
  "Mode for the output of the TLA+ tools."
  (setq-local compilation-error-regexp-alist tlaplus--error-regexp-alist)
  (setq-local compilation-disable-input t)
  (font-lock-add-keywords nil tlaplus-compilation-font-lock-keywords)
  (add-hook 'compilation-finish-functions
            #'tlaplus--compilation-finish nil t))

(defun tlaplus--source-file ()
  "The .tla file that belongs to this buffer.  Save it first."
  (unless buffer-file-name (user-error "This buffer is not visiting a file"))
  (when (buffer-modified-p) (save-buffer))
  (let ((file (concat (file-name-sans-extension buffer-file-name) ".tla")))
    (unless (file-exists-p file) (user-error "There is no %s" file))
    (when-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (when (buffer-modified-p) (save-buffer))))
    file))

(defun tlaplus--run (command source name edit)
  "Run COMMAND, a list, on the file SOURCE.
NAME is for the buffer.  If EDIT, let the user edit the command."
  (let* ((line (mapconcat #'shell-quote-argument command " "))
         (line (if edit (read-shell-command "Command: " line) line))
         (default-directory (file-name-directory source))
         (buffer (compilation-start line #'tlaplus-compilation-mode
                                    (lambda (_) (format "*%s*" name)))))
    (with-current-buffer buffer
      (setq tlaplus--source source))
    buffer))

(defun tlaplus-check (&optional edit)
  "Check the model of this module with TLC.
With prefix argument EDIT, edit the command line first."
  (interactive "P")
  (let* ((source (tlaplus--source-file))
         (cfg (concat (file-name-sans-extension source) ".cfg")))
    (unless (or edit (file-exists-p cfg))
      (user-error "There is no %s; %s creates it"
                  (file-name-nondirectory cfg)
                  (substitute-command-keys
                   "\\<tlaplus-mode-map>\\[tlaplus-toggle-cfg]")))
    (tlaplus--run (append (tlaplus--java "tlc2.TLC" tlaplus-java-options)
                          tlaplus-tlc-options
                          (list (file-name-nondirectory source)))
                  source "TLC" edit)))

(defun tlaplus-parse (&optional edit)
  "Check the syntax and the names of this module with SANY.
With prefix argument EDIT, edit the command line first."
  (interactive "P")
  (let ((source (tlaplus--source-file)))
    (tlaplus--run (append (tlaplus--java "tla2sany.SANY")
                          (list (file-name-nondirectory source)))
                  source "SANY" edit)))

(defun tlaplus-translate (&optional edit)
  "Translate the PlusCal algorithm of this module.
With prefix argument EDIT, edit the command line first.
The translator leaves an existing .cfg file alone."
  (interactive "P")
  (let* ((source (tlaplus--source-file))
         (cfg (concat (file-name-sans-extension source) ".cfg")))
    (tlaplus--run (append (tlaplus--java "pcal.trans")
                          (and (file-exists-p cfg) '("-nocfg"))
                          (list (file-name-nondirectory source)))
                  source "PlusCal" edit)))

(defun tlaplus-toggle-cfg ()
  "Switch between a module and its TLC model file.
Fill in a new model file from the declarations of the module."
  (interactive)
  (unless buffer-file-name (user-error "This buffer is not visiting a file"))
  (let ((base (file-name-sans-extension buffer-file-name)))
    (if (derived-mode-p 'tlaplus-cfg-mode)
        (find-file (concat base ".tla"))
      (let* ((cfg (concat base ".cfg"))
             (case-fold-search nil)
             (names (mapcar #'car (tlaplus--scan tlaplus--definition-re)))
             (constants
              (save-excursion
                (seq-keep
                 (lambda (d)
                   (goto-char (cdr d))
                   (when (re-search-backward
                          "\\_<\\(CONSTANT\\|VARIABLE\\)S?\\_>" nil t)
                     (and (equal (match-string 1) "CONSTANT") (car d))))
                 (tlaplus--declarations)))))
        (find-file cfg)
        (unless (derived-mode-p 'tlaplus-cfg-mode) (tlaplus-cfg-mode))
        (when (and (= (buffer-size) 0) (not (file-exists-p cfg)))
          (insert (if (or (member "Spec" names) (not (member "Init" names)))
                      "SPECIFICATION Spec\n"
                    "INIT Init\nNEXT Next\n"))
          (when constants
            (insert "CONSTANTS\n"
                    (mapconcat (lambda (c) (format "  %s = %s\n" c c))
                               constants "")))
          (when (member "TypeOK" names)
            (insert "INVARIANT TypeOK\n")))))))

(defun tlaplus-insert-separator ()
  "Insert a line of dashes that is as wide as the MODULE line."
  (interactive)
  (let ((width (save-excursion
                 (goto-char (point-min))
                 (if (re-search-forward tlaplus--module-re nil t)
                     (- (pos-eol) (pos-bol))
                   77))))
    (insert (make-string width ?-))))

;;;; Flymake

(defvar-local tlaplus--flymake-process nil)

(defun tlaplus--flymake-parse (module source)
  "Parse the output of SANY in the current buffer.
Return the diagnostics about MODULE for the buffer SOURCE."
  (let (result)
    (cl-flet ((report (l1 c1 l2 c2 text)
                (with-current-buffer source
                  (save-excursion
                    (save-restriction
                      (widen)
                      (let* ((at (lambda (l c)
                                   (goto-char (point-min))
                                   (forward-line (1- l))
                                   (min (pos-eol) (+ (point) c))))
                             (beg (funcall at l1 (1- c1)))
                             (end (max (1+ beg) (funcall at l2 c2))))
                        (when (> end (point-max))
                          (setq end (point-max)
                                beg (max (point-min) (min beg (1- end)))))
                        (push (flymake-make-diagnostic source beg end
                                                       :error text)
                              result))))))
              (num (n) (string-to-number (match-string n))))
      (goto-char (point-min))
      (while (re-search-forward
              "^line \\([0-9]+\\), col \\([0-9]+\\) to line \\([0-9]+\\), col \\([0-9]+\\) of module \\(.+\\)\n+\\(\\(?:.+\n?\\)+\\)"
              nil t)
        (when (equal (match-string 5) module)
          (report (num 1) (num 2) (num 3) (num 4)
                  (string-trim (match-string 6)))))
      (goto-char (point-min))
      (while (re-search-forward
              "^\\(?:Encountered\\|Lexical error\\|Was expecting\\).*? at line \\([0-9]+\\), column \\([0-9]+\\).*"
              nil t)
        ;; Only if the error is in this module and not in an imported one.
        (when (save-excursion
                (save-match-data
                  (and (re-search-backward "^Parsing file \\(.+\\)$" nil t)
                       (equal (file-name-base (match-string 1)) module))))
          (report (num 1) (num 2) (num 1) (num 2)
                  (string-trim (match-string 0)))))
      (goto-char (point-min))
      (when (re-search-forward "^Cannot find source file for module .*" nil t)
        (report 1 1 1 1 (match-string 0))))
    (nreverse result)))

(defun tlaplus-flymake (report-fn &rest _)
  "Flymake backend that runs SANY on the contents of the buffer.
Call REPORT-FN with the diagnostics."
  (when (process-live-p tlaplus--flymake-process)
    (kill-process tlaplus--flymake-process))
  (let* ((source (current-buffer))
         (module (or (cdr (save-excursion
                            (goto-char (point-min))
                            (and (re-search-forward tlaplus--module-re nil t)
                                 (cons t (match-string-no-properties 1)))))
                     (error "No MODULE line")))
         ;; SANY wants the file to be named after the module.
         (dir (file-name-as-directory (make-temp-file "tlaplus-" t)))
         (command (append (tlaplus--java "tla2sany.SANY"
                                         ;; It unpacks the standard modules.
                                         (list (concat "-Djava.io.tmpdir=" dir))
                                         (list default-directory))
                          (list (concat module ".tla"))))
         (output (generate-new-buffer " *tlaplus-flymake*")))
    (save-restriction
      (widen)
      (write-region nil nil (concat dir module ".tla") nil 'silent))
    (setq tlaplus--flymake-process
          (let ((default-directory dir))
            (make-process
             :name "tlaplus-flymake" :buffer output :command command
             :noquery t :connection-type 'pipe
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (unwind-protect
                     (when (and (buffer-live-p source)
                                (eq process
                                    (buffer-local-value
                                     'tlaplus--flymake-process source)))
                       (funcall report-fn
                                (with-current-buffer output
                                  (tlaplus--flymake-parse module source))))
                   (kill-buffer output)
                   (delete-directory dir t)))))))))

;;;; Modes

(defun tlaplus--setup-syntax ()
  "Set up the syntax of TLA+ in the current buffer."
  (set-syntax-table tlaplus-mode-syntax-table)
  (setq-local parse-sexp-lookup-properties t)
  (setq-local parse-sexp-ignore-comments t)
  (setq-local syntax-propertize-function tlaplus--syntax-propertize)
  (setq-local comment-start "\\* ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(?:\\\\\\*+\\|(\\*+\\)[ \t]*")
  (setq-local comment-end-skip "[ \t]*\\(?:\\*+)\\|\n\\)"))

(defvar-keymap tlaplus-mode-map
  :doc "Keymap of `tlaplus-mode'."
  "C-c C-c" #'tlaplus-check
  "C-c C-p" #'tlaplus-parse
  "C-c C-t" #'tlaplus-translate
  "C-c C-o" #'tlaplus-toggle-cfg
  "C-c C-s" #'tlaplus-insert-separator
  "M-RET" #'tlaplus-insert-junction)

;;;###autoload
(define-derived-mode tlaplus-mode prog-mode "TLA+"
  "Major mode for TLA+ modules and PlusCal algorithms.

\\{tlaplus-mode-map}"
  (tlaplus--setup-syntax)
  (setq-local font-lock-defaults
              '(tlaplus-font-lock-keywords
                nil nil nil
                (font-lock-syntactic-face-function . tlaplus--syntactic-face)))
  (setq-local prettify-symbols-alist tlaplus-prettify-symbols-alist)
  (setq-local prettify-symbols-compose-predicate #'tlaplus--prettify-p)
  (setq-local indent-tabs-mode nil)     ; SANY cares about columns.
  (setq-local indent-line-function #'tlaplus-indent-line)
  (setq-local indent-region-function #'tlaplus-indent-region)
  (setq-local electric-indent-inhibit t)
  (setq-local imenu-create-index-function #'tlaplus--imenu-index)
  (setq-local add-log-current-defun-function #'tlaplus-current-definition)
  (setq-local beginning-of-defun-function #'tlaplus--beginning-of-defun)
  (setq-local end-of-defun-function #'tlaplus--end-of-defun)
  (add-hook 'completion-at-point-functions
            #'tlaplus-completion-at-point nil t)
  (add-hook 'xref-backend-functions #'tlaplus--xref-backend nil t)
  (add-hook 'flymake-diagnostic-functions #'tlaplus-flymake nil t))

(defun tlaplus--beginning-of-defun (&optional arg)
  "Move to the ARGth definition in column 0 before point."
  (let ((case-fold-search nil)
        (re (concat "^\\(?:LOCAL[ \t]+\\|\\(?:THEOREM\\|LEMMA\\)[ \t]+\\)?"
                    tlaplus--name-re
                    "\\(?:(.*?)\\|\\[.*?\\]\\)?[ \t]*==\\(?:[^=]\\|$\\)")))
    (when (and (< (or arg 1) 0) (looking-at-p re)) (end-of-line))
    (when (re-search-backward re nil 'move (or arg 1))
      (goto-char (match-beginning 0))
      t)))

(defun tlaplus--end-of-defun ()
  "Move to the end of the definition at point."
  (forward-line 1)
  (if (re-search-forward "^[^ \t\n]" nil 'move)
      (forward-line 0))
  (skip-chars-backward " \t\n")
  (forward-line 1))

(defconst tlaplus-cfg-font-lock-keywords
  `((,(concat "\\_<"
              (regexp-opt '("ACTION_CONSTRAINT" "ACTION_CONSTRAINTS" "ALIAS"
                            "CHECK_DEADLOCK" "CONSTANT" "CONSTANTS"
                            "CONSTRAINT" "CONSTRAINTS" "INIT" "INVARIANT"
                            "INVARIANTS" "NEXT" "POSTCONDITION" "PROPERTIES"
                            "PROPERTY" "SPECIFICATION" "SYMMETRY" "VIEW"))
              "\\_>")
     . 'font-lock-keyword-face)
    ("\\_<\\(?:TRUE\\|FALSE\\)\\_>" . 'font-lock-constant-face)
    (,(concat "\\(" tlaplus--name-re "\\)[ \t]*\\(=\\|<-\\)")
     (1 'font-lock-variable-name-face) (2 'font-lock-operator-face))
    ("\\_<[0-9]+\\_>" . 'font-lock-number-face))
  "Font lock keywords for `tlaplus-cfg-mode'.")

(defvar-keymap tlaplus-cfg-mode-map
  :doc "Keymap of `tlaplus-cfg-mode'."
  "C-c C-c" #'tlaplus-check
  "C-c C-o" #'tlaplus-toggle-cfg)

;;;###autoload
(define-derived-mode tlaplus-cfg-mode prog-mode "TLC-Cfg"
  "Major mode for TLC model files.

\\{tlaplus-cfg-mode-map}"
  (tlaplus--setup-syntax)
  (setq-local font-lock-defaults '(tlaplus-cfg-font-lock-keywords))
  (setq-local indent-tabs-mode nil)
  (setq-local indent-line-function #'indent-relative-first-indent-point))

;;;###autoload
(defun tlaplus-cfg-mode-maybe ()
  "Use `tlaplus-cfg-mode' if there is a TLA+ module of the same name.
Otherwise use the mode that the .cfg file would get without us."
  (if (and buffer-file-name
           (file-exists-p
            (concat (file-name-sans-extension buffer-file-name) ".tla")))
      (tlaplus-cfg-mode)
    (let ((auto-mode-alist
           (seq-remove (lambda (e) (eq (cdr-safe e) 'tlaplus-cfg-mode-maybe))
                       auto-mode-alist)))
      (set-auto-mode))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.tla\\'" . tlaplus-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.cfg\\'" . tlaplus-cfg-mode-maybe))

(provide 'tlaplus-mode)
;;; tlaplus-mode.el ends here
