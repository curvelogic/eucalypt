;;; eucalypt-mode.el --- Major mode for Eucalypt -*- lexical-binding: t; -*-

;; Copyright © 2024, 2026 Greg Hawkins

;; Author: Greg Hawkins
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, eucalypt, tree-sitter
;; URL: https://github.com/curvelogic/eucalypt

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Major mode for editing Eucalypt files (.eu, .eucalypt), powered by
;; tree-sitter.  Provides syntax highlighting, indentation, LSP
;; integration via eglot, command integration for rendering buffers,
;; and Unicode operator input assistance.
;;
;; Requirements:
;; 1. Emacs 29.1 or later (with tree-sitter support)
;; 2. The tree-sitter-eucalypt grammar installed
;;
;; Installation of the grammar:
;;   (add-to-list 'treesit-language-source-alist
;;                '(eucalypt "https://github.com/curvelogic/eucalypt"
;;                           nil "editors/tree-sitter-eucalypt/src"))
;;   (treesit-install-language-grammar 'eucalypt)
;;
;; Then add to your init file:
;;   (require 'eucalypt-mode)

;;; Code:

(require 'treesit)
(require 'prog-mode)
(require 'cl-lib)
(require 'quail)
(require 'transient)
(require 'compile)

;; Optional dependencies — declare to suppress byte-compile warnings.
;; These are loaded conditionally at runtime via `with-eval-after-load'
;; or `commandp' guards.
(defvar eglot-server-programs)
(declare-function rainbow-delimiters-mode "rainbow-delimiters" ())
(declare-function yaml-mode "yaml-mode" ())
(declare-function json-mode "json-mode" ())
(declare-function sp-local-pair "smartparens" (modes open close &rest keys))
(defvar treesit-fold-range-alist)
(declare-function treesit-fold-range-seq "treesit-fold" (node offset))

;;; Group

(defgroup eucalypt nil
  "Major mode for editing Eucalypt files using tree-sitter."
  :prefix "eucalypt-"
  :group 'languages
  :link '(url-link :tag "GitHub" "https://github.com/curvelogic/eucalypt"))

;;; Customisation

(defcustom eucalypt-indent-offset 2
  "Number of spaces for each indentation level."
  :type 'integer
  :group 'eucalypt)

(defcustom eucalypt-eu-command
  "eu"
  "The command used to execute the eucalypt command line program."
  :type 'string
  :group 'eucalypt)

(defcustom eucalypt-eu-global-opts
  ""
  "Default options to pass to `eu'."
  :type 'string
  :group 'eucalypt)

(defconst eucalypt--safe-file-opt-regexp
  (rx string-start
      (or (seq "-" (+ "j"))
          ;; These take a value, which is the rest of the cluster.
          (seq "-" (* "j") (any "xteL") (* anything))
          (seq "--" (or "json" "export" "target" "eval" "lib-path")
               (? "=" (* anything))))
      string-end)
  "Matches the `eu' options that a file may set for itself unasked.
They choose what is evaluated and how it is shown.  Others can do more:
`-I' lets the program run commands and `-o' writes to a file.")

(defun eucalypt--safe-file-opts-p (opts)
  "Return non-nil if OPTS is safe as a file-local `eucalypt-eu-file-opts'.
Anyone can write the file that sets it, so it must be a list of inputs
and of options that match `eucalypt--safe-file-opt-regexp'.  Emacs asks
the user about any other value."
  (and (proper-list-p opts)
       (cl-every (lambda (opt)
                   (and (stringp opt)
                        (or (not (string-prefix-p "-" opt))
                            (string-match-p eucalypt--safe-file-opt-regexp
                                            opt))))
                 opts)))

(defcustom eucalypt-eu-file-opts nil
  "Per-file options to pass to `eu'.
Set via file-local variables, e.g.:

  ;; Local Variables:
  ;; eucalypt-eu-file-opts: (\"data.yaml\" \"-x\" \"json\")
  ;; End:

Emacs asks before it accepts a file's own value with an option other than
`-j', `-x', `-t', `-e' or `-L' (or its long form)."
  :type '(repeat string)
  :group 'eucalypt
  :safe #'eucalypt--safe-file-opts-p)

(defcustom eucalypt-fmt-args nil
  "Extra arguments for `eu fmt' in `eucalypt-format-buffer'.
For example (\"--width\" \"100\") or (\"--reformat\").  The buffer is
piped to `eu fmt' and replaced with its output, so these must not name
a file or include `--check' or `--write'; `eucalypt-format-buffer'
refuses them."
  :type '(repeat string)
  :group 'eucalypt)

;;; Syntax table

;; We deliberately do NOT mark \" as a string delimiter because tree-sitter
;; handles all string detection, and the syntax table would otherwise interfere
;; with c\"...\" and r\"...\" prefix strings by incorrectly pairing quotes.
(defvar eucalypt-mode--syntax-table
  (let ((table (make-syntax-table)))
    ;; No comment syntax entries at all — tree-sitter handles all
    ;; highlighting.  The syntax table must not mark # as comment-start
    ;; because Emacs applies syntactic faces (comment-face) based on
    ;; the syntax table even in tree-sitter modes, and # inside string
    ;; literals would be misidentified.
    ;;
    ;; Quotes are just punctuation in tree-sitter mode
    (modify-syntax-entry ?\" "." table)
    (modify-syntax-entry ?\' "." table)
    ;; Brackets
    (modify-syntax-entry ?\( "()" table)
    (modify-syntax-entry ?\) ")(" table)
    (modify-syntax-entry ?\[ "(]" table)
    (modify-syntax-entry ?\] ")[" table)
    (modify-syntax-entry ?\{ "(}" table)
    (modify-syntax-entry ?\} "){" table)
    ;; Backtick is metadata, not a paired quote — treat as punctuation so
    ;; electric-pair-mode does not auto-insert a closing backtick.
    (modify-syntax-entry ?\` "." table)
    ;; Word constituents for identifiers
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?- "w" table)
    (modify-syntax-entry ?! "w" table)
    (modify-syntax-entry ?? "w" table)
    table)
  "Syntax table for `eucalypt-mode'.")

;;; Keymap

(defvar eucalypt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "\C-c\C-k" #'eucalypt-render-buffer)
    (define-key map "\C-c\C-c" #'eucalypt-run)
    (define-key map "\C-c\C-r" #'eucalypt-run-target)
    (define-key map "\C-c\C-e" #'eucalypt-evaluate)
    (define-key map "\C-c\C-t" #'eucalypt-test)
    (define-key map "\C-c\C-v" #'eucalypt-check)
    (define-key map "\C-c\C-u" #'eucalypt-unicode-menu)
    (define-key map "\C-c\C-f" #'eucalypt-format-buffer)
    map)
  "Keymap for `eucalypt-mode'.")

;;; Font-lock
;;
;; The highlight rules are not written here: they are derived from the
;; grammar's own `queries/highlights.scm' (editors/tree-sitter-eucalypt),
;; the single source of truth shared with other tree-sitter editors.  At
;; load time that file is split into patterns, each capture name
;; (`@keyword') is renamed to an Emacs face through
;; `eucalypt-mode--capture-faces', the standard predicates are rewritten
;; for Emacs, and the patterns are grouped by feature.

(defcustom eucalypt-highlights-file nil
  "Path of the tree-sitter `highlights.scm' the mode derives font-lock from.
When nil the mode looks next to `eucalypt-mode.el' (for a packaged copy) and
then in the grammar's `queries' directory of the eucalypt repository."
  :type '(choice (const :tag "Search" nil) file)
  :group 'eucalypt)

(defface eucalypt-namespace-member-face
  '((t :inherit font-lock-keyword-face))
  "Face for a member of a prelude namespace, such as `to-list' in `dict.to-list'.
A face of its own, not `font-lock-keyword-face', because Emacs names a
query capture after its face: the namespace and the member must keep
separate captures for their predicates to apply to each."
  :group 'eucalypt)

(defface eucalypt-member-face
  '((t))
  "Face for a block member after `.', such as `set' in `b.set'.
A member call, such as `find' in `cfg.find(1)', also takes this face.
Plain by default: it replaces the prelude keyword face a member that
shares a prelude name (`set', `find') would otherwise get."
  :group 'eucalypt)

(defconst eucalypt-mode--capture-faces
  '(("comment"               font-lock-comment-face       comment)
    ("string"                font-lock-string-face        string)
    ("string.escape"         font-lock-escape-face        string)
    ("string.special"        font-lock-constant-face      string)
    ("number"                font-lock-number-face        number)
    ("keyword"               font-lock-keyword-face       keyword)
    ("keyword.member"        eucalypt-namespace-member-face member)
    ("variable.member"       eucalypt-member-face         member)
    ("function.call.member"  eucalypt-member-face         member)
    ("function.builtin"      font-lock-builtin-face       builtin)
    ("constant"              font-lock-constant-face      symbol)
    ("operator"              font-lock-operator-face      operator)
    ("punctuation.delimiter" font-lock-delimiter-face     bracket)
    ("punctuation.bracket"   font-lock-bracket-face       bracket)
    ("punctuation.special"   font-lock-preprocessor-face  interpolation)
    ("variable"              font-lock-variable-use-face  interpolation)
    ("property"              font-lock-variable-name-face declaration)
    ("function"              font-lock-function-name-face declaration)
    ("parameter"             font-lock-variable-name-face parameter)
    ("function.call"         font-lock-function-call-face function-call)
    ("variable.special"      font-lock-type-face          anaphor)
    ("attribute"             font-lock-preprocessor-face  metadata)
    ("comment.documentation" font-lock-doc-face           docstring))
  "Map from `highlights.scm' capture names to (FACE FEATURE).
A pattern's FEATURE is that of its first capture, or `member' if any of
its captures is in `member'; every capture is renamed to its own FACE.
A member call (`find' in `cfg.find(1)') is a member, plain at every
level: it must override the prelude names at level 2, and a level-3
call face applied after it would repaint the namespace members
(`dict.of(x)'), which the `member' rules order by file position.
The order is the order rules are applied in: the prelude names
(`@keyword') come first so that the more specific rules for user
bindings, keys and symbols, which override, repaint them.")

(defconst eucalypt-mode--override-features
  '(keyword member builtin symbol interpolation declaration parameter anaphor
    metadata docstring)
  "Features whose rules replace faces set by earlier rules.
`function-call' does not, so a call of a prelude name keeps its keyword
face.")

(defconst eucalypt-mode--replaced-nodes '("bracket_open" "bracket_close")
  "Node types whose whole-node patterns in `highlights.scm' are not used.
The Emacs-specific rule in `eucalypt-mode--extra-queries' replaces them, so
bracket-pair delimiters keep `eucalypt-unicode-bracket-face' rather than the
operator face `highlights.scm' gives them.")

(defconst eucalypt-mode--font-lock-feature-list
  '((comment string)
    (number symbol keyword member builtin)
    (declaration parameter function-call)
    (bracket operator interpolation anaphor metadata docstring))
  "The `treesit-font-lock-feature-list' of `eucalypt-mode'.")

(defconst eucalypt-mode--bracket-closers
  (string-to-list "⟧⟩⟫⌉⌋⦄⦈⦊»›】〕〗〙〛")
  "Closing delimiters of bracket pairs (the grammar's BRACKET_CLOSE_RE).")

(defun eucalypt-mode--fontify-bracket-delimiters (node override start end
                                                       &rest _)
  "Fontify the opening and closing delimiters of the bracket_expr NODE.
Capturing the whole node instead would paint its contents.
OVERRIDE, START and END are as for `treesit-fontify-with-override'."
  (let ((open (treesit-node-start node))
        (close (treesit-node-end node)))
    (treesit-fontify-with-override open (1+ open) 'eucalypt-unicode-bracket-face
                                   override start end)
    ;; A bracket expression the parser closed with a missing closer ends
    ;; at its contents.
    (when (memq (char-before close) eucalypt-mode--bracket-closers)
      (treesit-fontify-with-override (1- close) close
                                     'eucalypt-unicode-bracket-face
                                     override start end))))

(defconst eucalypt-mode--extra-queries
  '(:language eucalypt :feature bracket
    ((bracket_expr) @eucalypt-mode--fontify-bracket-delimiters))
  "Emacs-specific addition to `highlights.scm': Unicode idiot brackets.
Only the delimiters are fontified, with `eucalypt-unicode-bracket-face'.")

(defconst eucalypt-mode--directory
  (and (or load-file-name buffer-file-name)
       (file-name-directory (or load-file-name buffer-file-name)))
  "The directory `eucalypt-mode' was loaded from.
Recorded at load time: when a buffer first enters the mode,
`load-file-name' names whatever is loading then, if anything, and
`buffer-file-name' the visited `.eu' file.")

(defun eucalypt-mode--highlights-file ()
  "Locate `highlights.scm', or signal an error."
  (let* ((here (or eucalypt-mode--directory
                   (file-name-directory
                    (or (locate-library "eucalypt-mode") ""))))
         (file (or eucalypt-highlights-file
                   (seq-find #'file-readable-p
                             (list (expand-file-name "highlights.scm" here)
                                   (expand-file-name
                                    "../tree-sitter-eucalypt/queries/highlights.scm"
                                    here))))))
    (unless (and file (file-readable-p file))
      (signal 'file-missing
              (list "Cannot find eucalypt highlights.scm; set \
`eucalypt-highlights-file' (no syntax highlighting without it)")))
    file))

(defun eucalypt-mode--split-patterns (text)
  "Split the query source TEXT into its top-level patterns (strings).
Comments are dropped.  A pattern is one balanced form followed by any
captures or quantifiers attached to it."
  (let ((patterns nil) (pos 0) (len (length text)))
    (cl-flet ((read-form (start)
                ;; Return the end of the balanced form starting at START.
                (let ((i start) (depth 0) (done nil))
                  (while (and (not done) (< i len))
                    (let ((c (aref text i)))
                      (cond
                       ((eq c ?\") (setq i (1+ i))
                        (while (not (eq (aref text i) ?\"))
                          (when (eq (aref text i) ?\\) (setq i (1+ i)))
                          (setq i (1+ i)))
                        (setq i (1+ i))
                        (when (zerop depth) (setq done t)))
                       ((memq c '(?\( ?\[)) (setq depth (1+ depth) i (1+ i)))
                       ((memq c '(?\) ?\])) (setq depth (1- depth) i (1+ i))
                        (when (zerop depth) (setq done t)))
                       ((eq c ?\;) (while (and (< i len) (/= (aref text i) ?\n))
                                     (setq i (1+ i))))
                       (t (setq i (1+ i))))))
                  i)))
      (while (string-match "[^ \t\n]" text pos)
        (let ((start (match-beginning 0)))
          (if (eq (aref text start) ?\;)
              (setq pos (or (string-search "\n" text start) len))
            (let ((end (read-form start)))
              ;; Absorb trailing captures and quantifiers.
              (while (and (string-match "[ \t\n]*[@?*+][^ \t\n()]*" text end)
                          (= (match-beginning 0) end))
                (setq end (match-end 0)))
              (push (substring text start end) patterns)
              (setq pos end))))))
    (nreverse patterns)))

(defun eucalypt-mode--strip-comments (text)
  "Return TEXT without `;' comments (outside strings)."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (not (eobp))
      (cond ((eq (char-after) ?\")
             (forward-char)
             (while (not (eq (char-after) ?\"))
               (when (eq (char-after) ?\\) (forward-char))
               (forward-char))
             (forward-char))
            ((eq (char-after) ?\;)
             (delete-region (point) (line-end-position)))
            (t (forward-char))))
    (buffer-string)))

(defun eucalypt-mode--translate-predicates (pattern)
  "Rewrite the standard predicates in PATTERN for Emacs.
`#eq?' becomes `#equal', `#match?' becomes `#match', and `#any-of?'
becomes a `#match' on an anchored alternation of the quoted strings."
  (let ((case-fold-search nil))
    (setq pattern
          (replace-regexp-in-string
           "(#eq\\?[ \t\n]+\\(@[^ )]+\\)[ \t\n]+" "(#equal \\1 " pattern t))
    (setq pattern
          (replace-regexp-in-string
           "(#match\\?[ \t\n]+\\(@[^ )]+\\)[ \t\n]+\\(\"[^\"]*\"\\)[ \t\n]*)" "(#match \\2 \\1)"
           pattern t))
    (while (string-match
            "(#any-of\\? \\(@[^ )]+\\)\\(\\(?:[ \t\n]+\"[^\"]*\"\\)+\\)[ \t\n]*)"
            pattern)
      (let ((capture (match-string 1 pattern))
            (from (match-beginning 0)) (to (match-end 0))
            (names nil) (args (match-string 2 pattern)) (i 0))
        (while (string-match "\"\\([^\"]*\\)\"" args i)
          (push (regexp-quote (match-string 1 args)) names)
          (setq i (match-end 0)))
        (setq pattern
              (concat (substring pattern 0 from)
                      (format "(#match %S %s)"
                              (concat "^\\(?:"
                                      (mapconcat #'identity (nreverse names)
                                                 "\\|")
                                      "\\)$")
                              capture)
                      (substring pattern to)))))
    pattern))

(defvar eucalypt-mode--unmapped-captures nil
  "Captures of `highlights.scm' with no entry in `eucalypt-mode--capture-faces'.")

(defun eucalypt-mode--rename-captures (pattern)
  "Return (FEATURE . PATTERN) with captures in PATTERN renamed to faces.
FEATURE is `member' if any mapped capture is in that feature, else that of
the first mapped capture, or nil when there is none.  The `member' patterns
(`b.set', `dict.to-list') must be applied after, and override, the prelude
names (`keyword'): within one query Emacs does not reliably let a later
pattern of several nodes override an earlier pattern of one.  They capture
the `.' operator only to test it, so in them `@operator' becomes the
helper `@_operator', and the `.' gets its face from the `operator'
feature, at level 4, like every other operator.
Helper captures (`@_name') are left alone.  A pattern with an unmapped
capture is skipped (FEATURE nil) and the capture recorded in
`eucalypt-mode--unmapped-captures', so a capture added to the shared scm
for another editor cannot take the mode down."
  (let* ((capture "@\\([A-Za-z_][A-Za-z0-9_.-]*\\)")
         (member (let ((j 0) (found nil))
                   (while (and (not found) (string-match capture pattern j))
                     (setq found (eq (nth 2 (assoc (match-string 1 pattern)
                                                   eucalypt-mode--capture-faces))
                                     'member)
                           j (match-end 0)))
                   found))
         (feature nil) (i 0) (out "") (ok t))
    (while (string-match capture pattern i)
      (let* ((name (match-string 1 pattern))
             (entry (assoc name eucalypt-mode--capture-faces)))
        (setq out (concat out (substring pattern i (match-beginning 0))))
        (cond ((string-prefix-p "_" name) (setq out (concat out "@" name)))
              ((and member (equal name "operator"))
               (setq out (concat out "@_operator")))
              (entry (setq feature (or feature (nth 2 entry))
                           out (concat out "@" (symbol-name (nth 1 entry)))))
              (t (setq ok nil)
                 (cl-pushnew name eucalypt-mode--unmapped-captures
                             :test #'equal)))
        (setq i (match-end 0))))
    (cons (and ok (if member 'member feature)) (concat out (substring pattern i)))))

(defvar eucalypt-mode--font-lock-settings nil
  "Font-lock settings for `eucalypt-mode', derived from `highlights.scm'.")

(defvar eucalypt-mode--font-lock-sources nil
  "Alist (FEATURE . QUERY-STRING) derived from `highlights.scm'.")

(defvar eucalypt-mode--doc-query nil
  "Query string of every `highlights.scm' pattern capturing documentation.
Whatever feature such a pattern belongs to, the markdown fontifier uses it.")

(defvar eucalypt-mode--stale-patterns 0
  "Number of `highlights.scm' patterns the installed grammar cannot compile.
Non-zero when the grammar predates the mode: those patterns name node
types or fields it lacks, and are left out of the font-lock rules.")

(defun eucalypt-mode--query-valid-p (query)
  "Non-nil when QUERY compiles against the installed eucalypt grammar.
A query naming a node type or field the grammar lacks, as one written for
a newer grammar does, is invalid; it is counted in
`eucalypt-mode--stale-patterns'."
  (condition-case nil
      (progn (treesit-query-compile 'eucalypt query t) t)
    (treesit-query-error
     (setq eucalypt-mode--stale-patterns (1+ eucalypt-mode--stale-patterns))
     nil)))

(defun eucalypt-mode--derive-sources ()
  "Derive the per-feature queries from `highlights.scm'.
Set `eucalypt-mode--font-lock-sources' and `eucalypt-mode--doc-query'.
The patterns of each feature are joined in file order; features are in the
order of `eucalypt-mode--capture-faces'.  A pattern the installed grammar
cannot compile (`eucalypt-mode--query-valid-p') is left out, so a stale
grammar loses only the highlighting of what it does not know."
  (let ((by-feature nil) (doc nil)
        (text (eucalypt-mode--strip-comments
               (with-temp-buffer
                 (insert-file-contents (eucalypt-mode--highlights-file))
                 (buffer-string)))))
    (setq eucalypt-mode--unmapped-captures nil
          eucalypt-mode--stale-patterns 0)
    (dolist (pattern (eucalypt-mode--split-patterns text))
      (unless (string-match
               (concat "\\`(" (regexp-opt eucalypt-mode--replaced-nodes)
                       ")")
               pattern)
        (let ((renamed (eucalypt-mode--rename-captures
                        (eucalypt-mode--translate-predicates pattern))))
          (when (and (car renamed)
                     (eucalypt-mode--query-valid-p (cdr renamed)))
            (push (cdr renamed) (alist-get (car renamed) by-feature))
            (when (string-match-p "@font-lock-doc-face" (cdr renamed))
              (push (cdr renamed) doc))))))
    (dolist (entry eucalypt-mode--capture-faces)
      (let ((feature (nth 2 entry)))
        (when (and (alist-get feature by-feature)
                   (not (assq feature eucalypt-mode--font-lock-sources)))
          (push (cons feature (mapconcat #'identity
                                         (reverse (alist-get feature by-feature))
                                         "\n"))
                eucalypt-mode--font-lock-sources))))
    (setq eucalypt-mode--font-lock-sources
          (nreverse eucalypt-mode--font-lock-sources)
          eucalypt-mode--doc-query
          (mapconcat #'identity (nreverse doc) "\n"))
    (when eucalypt-mode--unmapped-captures
      (display-warning
       'eucalypt (format "highlights.scm captures %s have no face; add them to \
`eucalypt-mode--capture-faces'"
                         (mapconcat (lambda (c) (concat "@" c))
                                    eucalypt-mode--unmapped-captures ", "))))))

(defvar eucalypt-mode--warned-missing nil
  "Non-nil once the missing-`highlights.scm' warning has been shown.")

(defun eucalypt-mode--ensure-font-lock ()
  "Derive the font-lock settings from `highlights.scm' once.
When `highlights.scm' cannot be found the mode still loads, without
highlighting, and a warning says how to fix that.  When the installed
grammar is older than the mode, the patterns it cannot compile are left
out and a warning says to reinstall the grammar."
  (unless eucalypt-mode--font-lock-settings
    (setq eucalypt-mode--font-lock-sources nil eucalypt-mode--doc-query nil)
    (condition-case err
        (progn
          (eucalypt-mode--derive-sources)
          (setq eucalypt-mode--font-lock-settings
                (append
                 (apply #'append
                        (mapcar
                         (lambda (source)
                           (treesit-font-lock-rules
                            :language 'eucalypt
                            :feature (car source)
                            :override (and (memq (car source)
                                                 eucalypt-mode--override-features)
                                           t)
                            (cdr source)))
                         eucalypt-mode--font-lock-sources))
                 (and (eucalypt-mode--query-valid-p
                       (nth 4 eucalypt-mode--extra-queries))
                      (apply #'treesit-font-lock-rules
                             eucalypt-mode--extra-queries))))
          (unless (zerop eucalypt-mode--stale-patterns)
            (display-warning
             'eucalypt
             (format "The installed eucalypt tree-sitter grammar is older \
than eucalypt-mode: %d highlighting pattern(s) name nodes it lacks and \
are disabled.  Run M-x treesit-install-language-grammar RET eucalypt RET, \
then restart Emacs."
                     eucalypt-mode--stale-patterns))))
      (file-missing
       (unless eucalypt-mode--warned-missing
         (setq eucalypt-mode--warned-missing t)
         (display-warning 'eucalypt (error-message-string err)))
       nil))))

;;; Indentation
;;
;; `indent-region' must be idempotent and must leave text it does not own
;; alone: the lines of a multi-line string are its contents, not code, so
;; they keep their indentation (docstrings would otherwise change).  A
;; block or list whose first element shares the opening bracket's line
;; aligns the following elements with that first one, as `{ a: 1\n  b: 2 }'
;; is written in lib/prelude.eu; argument lists indent by
;; `eucalypt-indent-offset' from the line they open on.  A comment after a
;; declaration's value belongs with what follows: tree-sitter attaches it
;; to the declaration, but it indents as the declaration does.  A line
;; starting with a bracket-pair opener, such as `⟦{}⟧:', indents as the
;; node that starts there.

(defconst eucalypt-mode--string-types
  '("string" "c_string" "r_string" "t_string" "s_string" "docstring")
  "Node types of string literals.")

(defun eucalypt-mode--in-string-p (_node _parent bol)
  "Non-nil when BOL is inside a string literal that began on an earlier line."
  (let ((n (treesit-node-at bol)))
    (while (and n (not (member (treesit-node-type n)
                               eucalypt-mode--string-types)))
      (setq n (treesit-node-parent n)))
    (and n (< (treesit-node-start n) bol))))

(defun eucalypt-mode--current-indentation (_node _parent bol)
  "Anchor at BOL itself, so the line keeps its indentation."
  bol)

(defconst eucalypt-mode--aligning-types
  '("list" "list_argument" "block" "block_argument" "block_pattern"
    "list_pattern")
  "Bracketed node types whose elements may align with the first one.")

(defun eucalypt-mode--first-element (parent)
  "Return the first element of PARENT when it is on the opening bracket's line.
A comment is not an element: `{ # note' opens an unaligned block."
  (let ((first (treesit-node-child parent 1))
        (opener (treesit-node-start parent)))
    (when (and first
               (not (member (treesit-node-type first)
                            '(")" "]" "}" "comment")))
               (< (treesit-node-start first) (or (treesit-node-start
                                                  (treesit-node-child parent -1))
                                                 (point-max)))
               ;; Same line: no newline between opener and element.
               (not (save-excursion
                      (goto-char opener)
                      (search-forward "\n" (treesit-node-start first) t))))
      first)))

(defun eucalypt-mode--aligned-p (node parent _bol)
  "Non-nil when NODE should align with the first element of PARENT."
  (and (member (treesit-node-type parent) eucalypt-mode--aligning-types)
       (let ((first (eucalypt-mode--first-element parent)))
         (and first (not (treesit-node-eq first node))))))

(defun eucalypt-mode--first-element-anchor (_node parent _bol)
  "Anchor at the first element of PARENT."
  (treesit-node-start (eucalypt-mode--first-element parent)))

(defun eucalypt-mode--declaration-comment-p (node parent _bol)
  "Non-nil when NODE is a comment of the declaration PARENT outside its value.
Tree-sitter attaches a comment after a declaration's value, or between its
metadata and its head, to the declaration; it indents as the declaration."
  (and (equal (treesit-node-type node) "comment")
       (equal (treesit-node-type parent) "declaration")
       (let ((next (treesit-node-next-sibling node)))
         (while (and next (equal (treesit-node-type next) "comment"))
           (setq next (treesit-node-next-sibling next)))
         (or (null next)
             (equal (treesit-node-type next) "declaration_head")))))

(defun eucalypt-mode--token-at (bol)
  "Return the smallest node at BOL, anonymous tokens included.
`treesit-node-at', which the indentation engine starts from, skips some
anonymous tokens (a leading `,')."
  (treesit-node-on bol bol))

(defun eucalypt-mode--hidden-node (bol)
  "Return the largest node starting at BOL, found from its anonymous token.
A line beginning with a token `treesit-node-at' skips has no node for the
indentation engine.  Bracket-pair openers were such tokens until the
grammar named them (`bracket_open'); the rule stays as a fallback for any
anonymous token at a line start.  Return nil when there is none or BOL is
not on such a token."
  (let ((n (eucalypt-mode--token-at bol)))
    (when (and n (= (treesit-node-start n) bol))
      (while (and (treesit-node-parent n)
                  (treesit-node-parent (treesit-node-parent n))
                  (= (treesit-node-start (treesit-node-parent n)) bol))
        (setq n (treesit-node-parent n)))
      n)))

(defun eucalypt-mode--hidden-node-p (node _parent bol)
  "Non-nil when the engine found no NODE at BOL but there is one."
  (and (null node) (eucalypt-mode--hidden-node bol)))

(defvar eucalypt-mode--hidden-indent-cache nil
  "(BOL ANCHOR . OFFSET) for the hidden node last indented.
The anchor function computes it; the offset function, called next for
the same line, reads it rather than running the rules again.")

(defun eucalypt-mode--hidden-anchor (_node _parent bol)
  "Anchor for the hidden node at BOL, from the rules that fit it."
  (let* ((n (eucalypt-mode--hidden-node bol))
         (result (treesit-simple-indent n (treesit-node-parent n) bol)))
    (setq eucalypt-mode--hidden-indent-cache (cons bol result))
    (car result)))

(defun eucalypt-mode--hidden-offset (_node _parent bol)
  "Offset for the hidden node at BOL, from the rules that fit it.
`treesit-simple-indent' has already resolved a variable offset."
  (if (eq (car eucalypt-mode--hidden-indent-cache) bol)
      (or (cddr eucalypt-mode--hidden-indent-cache) 0)
    0))

(defun eucalypt-mode--aligned-opener-p (node parent bol)
  "Non-nil when BOL starts a leading `,' or a closer of an aligned PARENT.
In `[ a\n, b\n]', written with the first element on the opener's line,
the commas and the closer line up with the opener."
  (let* ((token (eucalypt-mode--token-at bol))
         (type (treesit-node-type token))
         (container (if (equal type ",") (treesit-node-parent token)
                      (and node parent))))
    (and (member type '("," ")" "]" "}"))
         container
         (member (treesit-node-type container) eucalypt-mode--aligning-types)
         (eucalypt-mode--first-element container))))

(defun eucalypt-mode--opener-anchor (_node _parent bol)
  "Anchor at the opener of the bracketed node whose `,' or closer is at BOL."
  (treesit-node-start
   (treesit-node-parent (eucalypt-mode--token-at bol))))

(defvar eucalypt-mode--indent-rules
  `((eucalypt
     ;; Lines inside a multi-line string are its contents: leave them.
     (eucalypt-mode--in-string-p eucalypt-mode--current-indentation 0)
     ;; A comment outside a declaration's value indents as the declaration
     (eucalypt-mode--declaration-comment-p parent 0)
     ;; A line starting with an anonymous token the engine does not see
     ;; indents as the node starting there (a fallback: bracket-pair
     ;; openers, the case it was written for, are now named nodes)
     (eucalypt-mode--hidden-node-p eucalypt-mode--hidden-anchor
                                   eucalypt-mode--hidden-offset)
     ;; Top-level declarations at column 0
     ((parent-is "source_file") column-0 0)
     ;; A leading `,' or a closer of an aligned list or block: the opener
     (eucalypt-mode--aligned-opener-p eucalypt-mode--opener-anchor 0)
     ;; Closing brackets must be checked BEFORE any parent-based rules,
     ;; otherwise `}' inside a block matches `(parent-is "block")' first
     ;; and gets indented by eucalypt-indent-offset instead of column 0.
     ((node-is "}") parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((node-is ")") parent-bol 0)
     ;; Elements after one sharing the opening bracket's line align with it
     (eucalypt-mode--aligned-p eucalypt-mode--first-element-anchor 0)
     ;; Backtick metadata begins a declaration — align with declaration, not inside it
     ((node-is "metadata") parent-bol 0)
     ;; Content within a metadata annotation (e.g. block after backtick) — no indent
     ((parent-is "metadata") parent-bol 0)
     ;; The declaration_head that follows a metadata node must not be indented
     ;; further: it is a sibling of `metadata' within `declaration', so the
     ;; `(parent-is "declaration")' rule below would otherwise add an offset.
     ((node-is "declaration_head") parent-bol 0)
     ;; Inside blocks, indent declarations
     ((parent-is "block") parent-bol eucalypt-indent-offset)
     ;; Inside block destructuring patterns
     ((parent-is "block_pattern") parent-bol eucalypt-indent-offset)
     ;; Inside lists, indent elements
     ((parent-is "list") parent-bol eucalypt-indent-offset)
     ;; Inside idiot bracket expressions
     ((parent-is "bracket_expr") parent-bol eucalypt-indent-offset)
     ;; Inside parentheses, indent contents
     ((parent-is "paren_expr") parent-bol eucalypt-indent-offset)
     ((parent-is "argument_list") parent-bol eucalypt-indent-offset)
     ((parent-is "parameter_list") parent-bol eucalypt-indent-offset)
     ;; Soup continuation
     ((parent-is "soup") parent-bol eucalypt-indent-offset)
     ;; Declaration body continuation
     ((parent-is "declaration") parent-bol eucalypt-indent-offset)
     ;; Default: no change
     (no-node parent-bol 0)))
  "Indentation rules for `eucalypt-mode'.")

;;; Defun detection

(defconst eucalypt-mode--bracket-openers
  (string-to-list "⟦⟨⟪⌈⌊⦃⦇⦉«‹【〔〖〘〚")
  "Opening delimiters of bracket pairs (the grammar's BRACKET_OPEN_RE).")

(defun eucalypt-mode--bracket-pair (text)
  "Return the bracket pair delimiting TEXT, as `⟦⟧', or nil.
TEXT is a bracket expression, perhaps in parentheses and with spaces:
`⟦ x ⟧', `( ⟦ x ⟧ )'."
  (let ((open (seq-find (lambda (c) (memq c eucalypt-mode--bracket-openers))
                        text))
        (close (seq-find (lambda (c) (memq c eucalypt-mode--bracket-closers))
                         (reverse text))))
    (and open close (string open close))))

(defun eucalypt-mode--defun-name (node)
  "Return the name of the declaration NODE, or nil if it has none.
A property or function declaration is named by its identifier, an
operator declaration by its operator, a bracket-pair declaration by its
delimiters, as `⟦⟧', and a pattern by its text, as `[a, b]'."
  (when (equal (treesit-node-type node) "declaration")
    (let* ((head (car (treesit-filter-child
                       node (lambda (n) (equal (treesit-node-type n)
                                               "declaration_head")))))
           (name (and head (treesit-node-child head 0 t))))
      (pcase (and name (treesit-node-type name))
        ((or "identifier" "quoted_identifier"
             "block_pattern" "list_pattern" "cons_pattern")
         (treesit-node-text name t))
        ("operator_declaration"
         (let ((op (car (treesit-filter-child
                         name (lambda (n) (equal (treesit-node-type n)
                                                 "operator"))))))
           (if op (treesit-node-text op t)
             ;; (⟦ x ⟧): a bracket pair declared in parentheses
             (eucalypt-mode--bracket-pair (treesit-node-text name t)))))
        ("bracket_expr"
         (eucalypt-mode--bracket-pair (treesit-node-text name t)))))))

;;; Syntax propertize — mark string boundaries for syntax-ppss
;;
;; The syntax table deliberately does not mark " as a string delimiter
;; (it would break c"..." and r"..." prefix strings).  But packages
;; like rainbow-delimiters use `syntax-ppss' to detect strings.  This
;; function walks tree-sitter string nodes and applies string-fence
;; syntax (class 15) to their opening and closing quotes so that
;; `syntax-ppss' correctly reports "inside string" for those regions.

(defun eucalypt-mode--syntax-propertize (start end)
  "Mark string delimiters with string-fence syntax between START and END.
Uses tree-sitter to find string nodes (string, c_string, r_string,
t_string, s_string)
and applies syntax class 15 (string fence) to the opening and closing
quote characters.  This allows `syntax-ppss' to detect string context
without relying on the buffer syntax table."
  (let ((root (treesit-buffer-root-node)))
    (dolist (type '("string" "c_string" "r_string" "t_string" "s_string"))
      (dolist (node (treesit-query-capture
                     root
                     (format "((%s) @s)" type)
                     start end))
        (let* ((n (cdr node))
               (ns (treesit-node-start n))
               (ne (treesit-node-end n)))
          ;; Find the opening quote (last " before content)
          (when (>= ne start)
            ;; Opening quote: for c", r", t", s", the quote is at ns+1; for plain ", at ns
            (let ((q-start (save-excursion
                             (goto-char ns)
                             (if (memq (char-after) '(?c ?r ?t ?s))
                                 (1+ ns)
                               ns))))
              (put-text-property q-start (1+ q-start)
                                 'syntax-table '(15 . nil))
              ;; Closing quote
              (put-text-property (1- ne) ne
                                 'syntax-table '(15 . nil)))))))))


;;; Command integration

;; Every command runs `eu' with `default-directory' set to the visited
;; file's directory and names the file relative to it, so imports and
;; error locations resolve from the file's location wherever Emacs was
;; started.  `NO_COLOR' keeps ANSI escape codes out of the output, and the
;; error output goes to a `compilation-mode' buffer so locations are
;; clickable and `next-error' works.

(defconst eucalypt--command-output-buffer
  "*Eucalypt Output*"
  "Name of buffer for `eu' command output.")

(defconst eucalypt--command-error-buffer
  "*Eucalypt Errors*"
  "Name of buffer for `eu' command error output.")

(defconst eucalypt--command-environment
  '("NO_COLOR=1" "TERM=dumb")
  "Environment entries added for every `eu' process.")

(defvar eucalypt--last-process nil
  "The most recent `eu' process started by `eucalypt-run'.")

(defvar eucalypt-evaluate-history nil
  "Minibuffer history for `eucalypt-evaluate'.")

(defvar eucalypt-target-history nil
  "Minibuffer history for `eucalypt-run-target'.")

(defun eucalypt--executable ()
  "Return the `eu' executable, signalling an error if it cannot be found.
When `default-directory' is remote, `eu' is looked for on that host and
its name is returned local to it."
  (or (executable-find eucalypt-eu-command t)
      (error "Cannot find `%s' executable" eucalypt-eu-command)))

(defun eucalypt--global-args ()
  "Return `eucalypt-eu-global-opts' as a list of arguments."
  (split-string-shell-command eucalypt-eu-global-opts))

(defun eucalypt--form-command (opts)
  "Formulate a shell command line calling `eu' with OPTS."
  (mapconcat #'shell-quote-argument
             (append (list (eucalypt--executable))
                     (eucalypt--global-args)
                     eucalypt-eu-file-opts
                     (list opts))
             " "))

(defconst eucalypt--value-short-options "tecoxL"
  "The `eu' short options that take a value.
In a cluster such as `-It foo' or `-jxtoml', the rest of the cluster
after one of these, or else the next argument, is its value.")

(defconst eucalypt--long-options
  '(("target" . ?t) ("eval" . ?e) ("output" . ?o) ("export" . ?x)
    ("json" . ?j) ("collect-as" . ?c) ("lib-path" . ?L))
  "`eu' long options the mode reads, with their short equivalents.
All of these but `--json' take a value.")

(defun eucalypt--scan-args (args)
  "Return the options in the `eu' argument list ARGS, in order.
Each is (CHAR . VALUE): CHAR is the short option character (long
options are mapped to it through `eucalypt--long-options'); VALUE is
the option's value, or nil for a flag.  Short options may be clustered
\(`-jt foo', `-tfoo', `-t=foo'); long ones take `--opt VALUE' or
`--opt=VALUE'.  Other arguments, file names included, are skipped, and
nothing after `--' is read."
  (let (options)
    (while args
      (let ((arg (pop args)))
        (cond
         ((equal arg "--") (setq args nil))
         ((string-match "\\`--\\([^=]+\\)\\(?:=\\(.*\\)\\)?\\'" arg)
          (let* ((char (cdr (assoc (match-string 1 arg)
                                   eucalypt--long-options)))
                 (value (match-string 2 arg)))
            (when char
              (if (eq char ?j)
                  (push (cons char nil) options)
                (let ((value (or value (pop args))))
                  (when value (push (cons char value) options)))))))
         ((string-match "\\`-[^-]" arg)
          (let ((i 1) (n (length arg)))
            (while (< i n)
              (let ((char (aref arg i)))
                (if (not (memq char (string-to-list
                                     eucalypt--value-short-options)))
                    (progn (push (cons char nil) options)
                           (setq i (1+ i)))
                  (let* ((rest (substring arg (1+ i)))
                         (rest (if (string-prefix-p "=" rest) (substring rest 1) rest))
                         (value (if (string-empty-p rest) (pop args) rest)))
                    (when value (push (cons char value) options))
                    (setq i n))))))))))
    (nreverse options)))

(defun eucalypt--infer-output-format-from-args (args &optional default)
  "Infer the output format from the argument list ARGS.
Recognises `-j', `--json', `-x FMT' and `--export FMT', in any of the
forms `eucalypt--scan-args' reads; anything else, file names included,
is ignored.  Without any of these, the format is DEFAULT, or `yaml'."
  (let ((format (or default 'yaml)))
    (pcase-dolist (`(,char . ,value) (eucalypt--scan-args args))
      (pcase char
        (?j (setq format 'json))
        (?x (setq format (intern value)))))
    format))

(defun eucalypt--infer-output-format (command)
  "Infer the output format from the shell command line COMMAND."
  (eucalypt--infer-output-format-from-args
   (split-string-shell-command command)))

(defun eucalypt--select-output-mode (format)
  "Select an appropriate major mode for FORMAT."
  (cond
   ((and (eq format 'yaml) (commandp 'yaml-mode)) #'yaml-mode)
   ((and (eq format 'yaml) (commandp 'yaml-ts-mode)
         (treesit-language-available-p 'yaml))
    #'yaml-ts-mode)
   ((and (eq format 'json) (commandp 'json-mode)) #'json-mode)
   ((and (eq format 'json) (commandp 'js-mode))   #'js-mode)
   (t #'text-mode)))

(defun eucalypt--extension-to-format (extension)
  "Infer an input format from file EXTENSION."
  (pcase extension
    ("yaml" "yaml")
    ("csv"  "csv")
    ("txt"  "txt")
    (_      "eu")))

(defun eucalypt-buffer-input-format ()
  "Determine the input format for the current buffer."
  (eucalypt--extension-to-format
   (file-name-extension (or buffer-file-name "file.eu"))))

;;; Errors buffer

(defconst eucalypt--compilation-error-regexp
  (concat
   ;; A `warning' header on the line before marks a warning.  (`^' is
   ;; special only at the start of a regexp or an alternative.)
   "\\(?:^\\(warning\\)[^\n]*\n\\|^\\)"
   ;; codespan-reporting's location line: `┌─ FILE:LINE:COL'.
   "[ \t]*┌─ \\([^ \t\n:][^\n:]*\\):\\([0-9]+\\):\\([0-9]+\\)")
  "Regexp matching an `eu' diagnostic location.")

(defvar eucalypt-compilation-error-regexp-alist
  `((eucalypt ,eucalypt--compilation-error-regexp 2 3 4 (1)))
  "`compilation-error-regexp-alist' for `eucalypt-compilation-mode'.")

(define-compilation-mode eucalypt-compilation-mode "Eucalypt"
  "Mode for `eu' output, with clickable diagnostic locations."
  (setq-local compilation-error-regexp-alist-alist
              eucalypt-compilation-error-regexp-alist)
  (setq-local compilation-error-regexp-alist
              (mapcar #'car eucalypt-compilation-error-regexp-alist)))

(defun eucalypt--show-errors (directory)
  "Put the errors buffer into `eucalypt-compilation-mode' and show it.
DIRECTORY is where relative locations in the errors resolve from.
Does nothing if the errors buffer is empty."
  (when-let ((buf (get-buffer eucalypt--command-error-buffer)))
    (with-current-buffer buf
      (if (= (buffer-size) 0)
          nil
        (let ((inhibit-read-only t))
          (eucalypt-compilation-mode))
        (setq default-directory directory)
        (display-buffer buf)))))

(defun eucalypt--reset-buffer (name directory)
  "Return buffer NAME emptied, with `default-directory' DIRECTORY."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (fundamental-mode)
        (erase-buffer))
      ;; A previous run may have left the buffer in a read-only mode.
      (setq buffer-read-only nil)
      (setq default-directory directory))
    buf))

;;; Project detection

(defun eucalypt-project-root ()
  "Find the Eucalypt project root by locating Eufile."
  (when-let ((root (locate-dominating-file default-directory "Eufile")))
    root))

(defun eucalypt-project-find (dir)
  "Project.el integration for Eucalypt projects.
Locate Eufile starting from DIR."
  (when-let ((root (locate-dominating-file dir "Eufile")))
    (cons 'eucalypt root)))

(cl-defmethod project-root ((project (head eucalypt)))
  "Return the root directory of an Eucalypt PROJECT."
  (cdr project))

(add-hook 'project-find-functions #'eucalypt-project-find)

;;; File commands

(defun eucalypt--file ()
  "Return the visited file's name, saving the buffer first if asked.
Signals an error if the buffer is not visiting a file."
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file; use `eucalypt-render-buffer'"))
  (when (and (buffer-modified-p)
             (y-or-n-p (format "Save %s first? " (buffer-name))))
    (save-buffer))
  buffer-file-name)

(defun eucalypt--file-directory (file)
  "Return the directory `eu' runs in for FILE."
  (file-name-directory (expand-file-name file)))

(defun eucalypt--run-args (file &rest extra)
  "Return the `eu' argument list to run FILE with EXTRA arguments.
FILE is named relative to its own directory."
  (append (eucalypt--global-args)
          eucalypt-eu-file-opts
          (list (file-name-nondirectory file))
          extra))

(defun eucalypt--edit-args (args)
  "Let the user edit the `eu' argument list ARGS in the minibuffer."
  (split-string-shell-command
   (read-shell-command
    "Run eu with: " (mapconcat #'shell-quote-argument args " "))))

(defun eucalypt--start (args directory &optional format)
  "Run `eu' with ARGS in DIRECTORY, rendering stdout and errors.
Standard output goes to `eucalypt--command-output-buffer' in a mode
for its FORMAT (a symbol; by default inferred from ARGS); standard
error goes to `eucalypt--command-error-buffer' in
`eucalypt-compilation-mode'.  A run still in progress is stopped
first.  DIRECTORY may be remote.  Returns the process."
  (when (process-live-p eucalypt--last-process)
    (set-process-sentinel eucalypt--last-process #'ignore)
    (delete-process eucalypt--last-process))
  ;; Its standard-error pipe too, so it writes nothing more.
  (when-let ((buf (get-buffer eucalypt--command-error-buffer))
             (pipe (get-buffer-process buf)))
    (delete-process pipe))
  (let* ((default-directory directory)
         (exe (eucalypt--executable))
         (format (or format (eucalypt--infer-output-format-from-args args)))
         (out (eucalypt--reset-buffer eucalypt--command-output-buffer directory))
         (err (eucalypt--reset-buffer eucalypt--command-error-buffer directory))
         (process-environment (append eucalypt--command-environment
                                      process-environment)))
    (setq eucalypt--last-process
          (make-process
           :name "eu"
           :buffer out
           :command (cons exe args)
           :stderr err
           :noquery t
           :connection-type 'pipe
           :file-handler t
           :sentinel
           (lambda (proc _event)
             (unless (process-live-p proc)
               ;; Let the stderr pipe drain before reading it.
               (when-let ((stderr (get-buffer-process err)))
                 (while (accept-process-output stderr 0.05)))
               (when (buffer-live-p out)
                 (with-current-buffer out
                   (funcall (eucalypt--select-output-mode format))
                   (setq default-directory directory))
                 (display-buffer out))
               (eucalypt--show-errors directory)
               (message "eu %s"
                        (if (zerop (process-exit-status proc))
                            "finished"
                          (format "exited with status %d"
                                  (process-exit-status proc))))))))
    ;; The standard-error pipe's default sentinel would write
    ;; "Process eu stderr finished" into the errors buffer.
    (when-let ((pipe (get-buffer-process err)))
      (set-process-sentinel pipe #'ignore))
    ;; Inputs come from the command line, never from standard input.
    ;; A process that has already exited cannot be sent EOF.
    (when (process-live-p eucalypt--last-process)
      (condition-case nil
          (process-send-eof eucalypt--last-process)
        (error nil)))
    eucalypt--last-process))

(defun eucalypt-run (prefix)
  "Run `eu' on the visited file, from the file's directory.
With PREFIX argument, edit the arguments first."
  (interactive "P")
  (let* ((file (eucalypt--file))
         (args (eucalypt--run-args file)))
    (eucalypt--start (if prefix (eucalypt--edit-args args) args)
                     (eucalypt--file-directory file))))

(defun eucalypt--parse-targets (text)
  "Parse `eu list-targets' output TEXT into an alist.
Each entry is (NAME . PLIST), with :format and :doc keys."
  (let (targets)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((end (save-excursion
                   (if (re-search-forward "^From inputs" nil t)
                       (match-beginning 0)
                     (point-max)))))
        (while (re-search-forward
                (concat "^[ \t]*- \\([^ \t\n]+\\) "
                        "\\(?:(as: \\([^)]*\\)) \\)?"
                        "\\[path: [^]\n]*\\][ \t]*\\(.*\\)$")
                end t)
          (push (list (match-string 1)
                      :format (match-string 2)
                      :doc (string-trim (match-string 3)))
                targets))))
    (nreverse targets)))

(defun eucalypt-list-targets (file)
  "Return the targets FILE defines, as `eucalypt--parse-targets' does.
`eu list-targets' accepts file names alone, no options, so neither
`eucalypt-eu-global-opts' nor `eucalypt-eu-file-opts' is passed."
  (let* ((default-directory (eucalypt--file-directory file))
         (process-environment (append eucalypt--command-environment
                                      process-environment))
         (errfile (make-nearby-temp-file "eu-list-targets")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (process-file (eucalypt--executable) nil
                                      (list t errfile) nil
                                      "list-targets"
                                      (file-name-nondirectory file))))
            (unless (eql status 0)
              (error "eu list-targets failed (status %s): %s" status
                     (with-temp-buffer
                       (insert-file-contents errfile)
                       (string-trim (buffer-string)))))
            (eucalypt--parse-targets (buffer-string))))
      (delete-file errfile))))

(defun eucalypt--args-target (args)
  "Return the target the `eu' argument list ARGS selects, or nil.
Reads `-t NAME' and `--target NAME' in any of the forms
`eucalypt--scan-args' reads; the last one wins."
  (cdr (assq ?t (reverse (eucalypt--scan-args args)))))

(defun eucalypt-run-target (target &optional prefix targets)
  "Run `eu' on the visited file, rendering TARGET.
Interactively, complete TARGET from `eu list-targets'.  With PREFIX
argument, edit the arguments first.

TARGETS is the file's target list, as `eucalypt-list-targets' returns
it; without it, the file's targets are listed afresh.  The output format
is that of the target the final arguments select (after any edit), from
TARGETS, unless the arguments choose a format."
  (interactive
   (let* ((targets (eucalypt-list-targets (eucalypt--file)))
          (annotate (lambda (name)
                      (let ((doc (plist-get (cdr (assoc name targets)) :doc)))
                        (if (and doc (not (string-empty-p doc)))
                            (concat "  " doc)
                          "")))))
     (unless targets
       (user-error "%s defines no targets" (buffer-name)))
     (list (let ((completion-extra-properties
                  (list :annotation-function annotate)))
             (completing-read "Target: " targets nil t nil
                              'eucalypt-target-history))
           current-prefix-arg
           targets)))
  (let* ((file (eucalypt--file))
         (args (eucalypt--run-args file "-t" target))
         (args (if prefix (eucalypt--edit-args args) args))
         ;; The arguments' own format wins; only without one is the
         ;; target's `format' needed.
         (chosen (eucalypt--infer-output-format-from-args args 'none))
         (targets (and (eq chosen 'none)
                       (or targets
                           ;; The run reports its own errors; without a
                           ;; list the output format is the default.
                           (ignore-errors (eucalypt-list-targets file)))))
         (as (plist-get (cdr (assoc (eucalypt--args-target args) targets))
                        :format)))
    (eucalypt--start args (eucalypt--file-directory file)
                     (eucalypt--infer-output-format-from-args
                      args (and as (intern as))))))

(defun eucalypt-evaluate (expression &optional prefix)
  "Evaluate EXPRESSION with `eu -e' against the visited file.
With PREFIX argument, edit the arguments first."
  (interactive
   (list (read-string "Evaluate: " nil 'eucalypt-evaluate-history)
         current-prefix-arg))
  (let* ((file (eucalypt--file))
         (args (eucalypt--run-args file "-e" expression)))
    (eucalypt--start (if prefix (eucalypt--edit-args args) args)
                     (eucalypt--file-directory file))))

(defun eucalypt--compile (subcommand prefix)
  "Run `eu SUBCOMMAND' on the visited file in `eucalypt-compilation-mode'.
With PREFIX, edit the command first.  Returns the compilation buffer.
`eucalypt-eu-global-opts' and `eucalypt-eu-file-opts' are run options
and inputs, so they are not passed."
  (let* ((file (eucalypt--file))
         (default-directory (eucalypt--file-directory file))
         (command (mapconcat #'shell-quote-argument
                             (list (eucalypt--executable) subcommand
                                   (file-name-nondirectory file))
                             " "))
         (command (if prefix (read-shell-command "Command: " command) command))
         ;; `compilation-start' keeps this in the buffer, so `recompile'
         ;; (`g') runs with it too.
         (compilation-environment (append eucalypt--command-environment
                                          compilation-environment)))
    (compilation-start command #'eucalypt-compilation-mode
                       (lambda (_mode) (format "*eucalypt %s*" subcommand)))))

(defun eucalypt-test (prefix)
  "Run `eu test' on the visited file, from the file's directory.
With PREFIX argument, edit the command first."
  (interactive "P")
  (eucalypt--compile "test" prefix))

(defun eucalypt-check (prefix)
  "Run `eu check' on the visited file, from the file's directory.
With PREFIX argument, edit the command first."
  (interactive "P")
  (eucalypt--compile "check" prefix))

;;; Render commands

(defun eucalypt--buffer-directory ()
  "Return the directory `eu' runs in for the current buffer.
That is the visited file's directory, if any, so imports resolve from
the file's location; otherwise `default-directory'."
  (if buffer-file-name
      (eucalypt--file-directory buffer-file-name)
    default-directory))

(defun eucalypt--call-on-region (min max directory output run)
  "Call RUN with the region MIN to MAX as standard input, in DIRECTORY.
RUN is called with an input file holding the region and a destination
for `process-file': OUTPUT for standard output and a file for standard
error.  Both files are on DIRECTORY's host, so on a remote DIRECTORY
the process runs there (TRAMP).  Standard error is put in
`eucalypt--command-error-buffer'.  Returns RUN's exit status."
  (let* ((default-directory directory)
         (process-environment (append eucalypt--command-environment
                                      process-environment))
         (coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8-unix)
         (infile (make-nearby-temp-file "eu-input"))
         (errfile (make-nearby-temp-file "eu-errors"))
         (err (eucalypt--reset-buffer eucalypt--command-error-buffer
                                      directory)))
    (unwind-protect
        (progn
          (write-region min max infile nil 'silent)
          (prog1 (funcall run infile (list output errfile))
            (with-current-buffer err
              (insert-file-contents errfile))))
      (delete-file infile)
      (delete-file errfile))))

(defun eucalypt--process-region (min max command)
  "Process region from MIN to MAX with COMMAND and display output.
COMMAND is a shell command line, run in the visited file's directory, if
any, so imports resolve from the file's location.  On a remote buffer
\(TRAMP) it runs on the remote host."
  (let* ((directory (eucalypt--buffer-directory))
         (output-mode (eucalypt--select-output-mode
                       (eucalypt--infer-output-format command)))
         (out (eucalypt--reset-buffer eucalypt--command-output-buffer
                                      directory)))
    (let ((status (eucalypt--call-on-region
                   min max directory out
                   (lambda (infile destination)
                     (process-file-shell-command command infile destination)))))
      (message "eu %s" (if (eql status 0)
                           "finished"
                         (format "exited with status %s" status))))
    (with-current-buffer out
      (funcall output-mode)
      (setq default-directory directory))
    (display-buffer out)
    (eucalypt--show-errors directory)))

(defun eucalypt-render-buffer (prefix)
  "Process the entire buffer through `eu' and display output.
The buffer's text is piped to `eu', so unsaved changes are included.
With PREFIX argument, prompt to edit the command first."
  (interactive "P")
  (let* ((fmt (eucalypt-buffer-input-format))
         (cmd (eucalypt--form-command (concat fmt "@-")))
         (command (if prefix (read-shell-command "Command: " cmd) cmd)))
    (eucalypt--process-region (point-min) (point-max) command)))

(defun eucalypt-render-region (prefix)
  "Process the region through `eu' and display output.
With PREFIX argument, prompt to edit the command first."
  (interactive "P")
  (let* ((fmt (eucalypt-buffer-input-format))
         (cmd (eucalypt--form-command (concat fmt "@-")))
         (command (if prefix (read-shell-command "Command: " cmd) cmd)))
    (eucalypt--process-region (region-beginning) (region-end) command)))

;;; Formatting

(defun eucalypt-format-buffer ()
  "Format the buffer with `eu fmt', keeping point where it is.
The buffer's text is piped to `eu fmt' with `eucalypt-fmt-args', so
unsaved changes are included; on a remote buffer (TRAMP) `eu' runs on
the remote host.  If `eu fmt' fails, as on a parse error, the buffer
is left unchanged and its errors are shown in `*Eucalypt Errors*'."
  (interactive)
  (when (cl-intersection eucalypt-fmt-args '("--check" "--write")
                         :test #'equal)
    (user-error "`eucalypt-fmt-args' must not include --check or --write"))
  (let* ((source (current-buffer))
         (directory (eucalypt--buffer-directory))
         (exe (let ((default-directory directory)) (eucalypt--executable))))
    (with-temp-buffer
      (let* ((formatted (current-buffer))
             (status
              (with-current-buffer source
                (save-restriction
                  (widen)
                  (eucalypt--call-on-region
                   (point-min) (point-max) directory formatted
                   (lambda (infile destination)
                     (apply #'process-file exe infile destination nil
                            "fmt" eucalypt-fmt-args)))))))
        (if (not (eql status 0))
            (progn
              (eucalypt--show-errors directory)
              (user-error "eu fmt failed (status %s); buffer unchanged"
                          status))
          (with-current-buffer source
            (save-restriction
              (widen)
              (cond
               ((zerop (let ((case-fold-search nil))
                         (compare-buffer-substrings
                          source nil nil formatted nil nil)))
                (message "Already formatted"))
               ;; No output for a non-blank buffer is not a formatting
               ;; (an argument such as a file name took the input).
               ((and (zerop (buffer-size formatted))
                     (save-excursion
                       (goto-char (point-min))
                       (re-search-forward "[^ \t\n]" nil t)))
                (user-error "eu fmt printed nothing; buffer unchanged"))
               (t
                (replace-buffer-contents formatted)
                (message "Formatted"))))))))))

;;; Eglot LSP integration

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(eucalypt-mode "eu" "lsp")))

;;; Unicode input method (quail)

(quail-define-package
 "eucalypt" "UTF-8" "EU" t
 "Eucalypt Unicode operator input method.
Translates ASCII operator sequences to Unicode equivalents.

These translate as typed: each is either the ASCII spelling of the same
prelude operator (`&&', `||', `<=', `>=', `!=') or not otherwise eucalypt
code.  Nothing translates inside a string or a comment, except `\\=\\->'
in a type annotation (below).
  && → ∧  (logical and)
  || → ∨  (logical or)
  ||| → ‖ (cons operator: a third | turns ∨ into ‖)
  ~~ → ¬  (logical not)
  <= → ≤  (less-or-equal)
  >= → ≥  (greater-or-equal)
  != → ≠  (not-equal)
  /- → ∸  (unary minus)
  /% → ÷  (exact division)
  |> → ↑  (head prefix)
  ^^ → ⊕  (bitwise XOR)
  ~< → ≪  (left shift)
  ~> → ≫  (right shift)
  |= → ▶  (debug trace)
  0N → ℕ  (natural numbers)
  |_ → ⌈  _| → ⌉  (ceiling brackets)
  |. → ⌊  .| → ⌋  (floor brackets)
  <. → ‹  .> → ›  (lens brackets)

These need a leading backslash, because the bare sequence is ordinary
code: part of an identifier, nested brackets, an empty block, `!!'
indexing or `<<' deep merge.  (∉ is `\\=\\!in' rather than `\\=\\ni', so
that a `\\=\\n' escape followed by `i' in a c-string is left alone.)
In a type-annotation string (an s-string, or the value of a `type:'
key) `\\=\\->' is the one chord that translates: typing
`type: s\"a \\=\\-> b\"' gives `type: s\"a → b\"'.
  \\=\\.. → ∘   (compose)
  \\=\\** → •   (bullet / anaphor)
  \\=\\!! → ✓   (non-nil check)
  \\=\\{} → ∅   (empty set)
  \\=\\in → ∈   (set member)
  \\=\\!in → ∉  (not set member)
  \\=\\cup → ∪  (set union)
  \\=\\cap → ∩  (set intersection)
  \\=\\setminus → ∖  (set difference)
  \\=\\subseteq → ⊆  (subset)
  \\=\\supseteq → ⊇  (superset)
  \\=\\| → ∣    (divides)
  \\=\\!| → ∤   (does not divide)
  \\=\\-o → ⊝   (bitwise NOT)
  \\=\\-> → →   (type arrow; `->' alone is the const operator)
  \\=\\(( → ⟨   \\=\\)) → ⟩  (mathematical angle brackets)
  \\=\\[[ → ⟦   \\=\\]] → ⟧  (double square brackets)
  \\=\\<< → «   \\=\\>> → »  (guillemets)"
 nil t nil nil nil nil nil nil nil nil t)

(quail-define-rules
 ;; Logical operators
 ("&&"  ?∧)
 ("||"  ?∨)
 ("~~"  ?¬)
 ;; Comparison
 ("<="  ?≤)
 (">="  ?≥)
 ("!="  ?≠)
 ;; Arithmetic
 ("/-"  ?∸)
 ("/%"  ?÷)
 ;; Bitwise
 ("^^"  ?⊕)
 ("~<"  ?≪)
 ("~>"  ?≫)
 ("\\-o" ?⊝)
 ;; Type arrow (`->' alone is the const operator)
 ("\\->" ?→)
 ;; Composition
 ("\\.." ?∘)
 ;; Anaphora
 ("\\**" ?•)
 ;; List operators
 ("|||" ?‖)
 ("|>"  ?↑)
 ("\\!!" ?✓)
 ;; Sets
 ("\\{}" ?∅)
 ("\\in" ?∈)
 ("\\!in" ?∉)
 ("\\cup" ?∪)
 ("\\cap" ?∩)
 ("\\setminus" ?∖)
 ("\\subseteq" ?⊆)
 ("\\supseteq" ?⊇)
 ;; Divisibility
 ("\\|" ?∣)
 ("\\!|" ?∤)
 ;; Debug
 ("|="  ?▶)
 ;; Natural numbers
 ("0N"  ?ℕ)
 ;; Brackets
 ("\\((" ?⟨)
 ("\\))" ?⟩)
 ("\\[[" ?⟦)
 ("\\]]" ?⟧)
 ("\\<<" ?«)
 ("\\>>" ?»)
 ;; Ceiling / floor
 ("|_"  ?⌈)
 ("_|"  ?⌉)
 ("|."  ?⌊)
 (".|"  ?⌋)
 ;; Lens
 ("<."  ?‹)
 (".>"  ?›))

;; Inside a string or comment the sequences are text, not operators: a
;; regex such as "\\((\\d+)\\)" must keep its escapes.  Quail has no
;; predicate for that, so in a `eucalypt-mode' buffer the input method's
;; function is wrapped while the `eucalypt' input method is active.

(defun eucalypt--line-text-state (pos)
  "Return the text POS is in, scanning its line from the start.
The result is (string . START), (comment . START) or nil, where START is
the opening quote or `#'.  This sees a string whose closing quote is not
typed yet, which the parse does not.  `{...}' inside a string is an
interpolation, which is code; a backslash escapes the next character in a
c-string."
  (save-excursion
    (goto-char pos)
    (let ((i (line-beginning-position)) (state nil) (escapes nil) (depth 0)
          (start nil))
      (while (and (< i pos) (not (eq state 'comment)))
        (let ((c (char-after i)))
          (cond
           ((eq state 'string)
            (cond ((and escapes (eq c ?\\)) (setq i (1+ i)))
                  ((and (eq c ?{) (eq (char-after (1+ i)) ?{)) (setq i (1+ i)))
                  ((eq c ?{) (setq state 'code depth 1))
                  ((eq c ?\") (setq state nil))))
           ((eq state 'code)
            (cond ((eq c ?{) (setq depth (1+ depth)))
                  ((eq c ?}) (setq depth (1- depth))
                   (when (zerop depth) (setq state 'string)))))
           ((eq c ?\') ; a 'quoted name' may hold " or #
            (let ((close (save-excursion
                           (goto-char (1+ i))
                           (search-forward "'" (line-end-position) t))))
              (when close (setq i (1- close)))))
           ((eq c ?\") (setq state 'string start i
                             escapes (eq (char-before i) ?c)))
           ((eq c ?#) (setq state 'comment start i))))
        (setq i (1+ i)))
      (and (memq state '(string comment)) (cons state start)))))

(defun eucalypt--missing-closer-p (node)
  "Non-nil when the string NODE ends in a closing quote the parser inserted."
  (let ((last (treesit-node-child node -1)))
    (and last (treesit-node-check last 'missing))))

(defun eucalypt--text-at (&optional pos)
  "Return the string literal or comment POS (default point) is inside.
The result is (string . QUOTE), (comment . START) or (format . START),
or nil when POS is in code.  QUOTE is the position of the string's
opening quote, after any prefix letter.  An interpolation inside a
string is code; its format spec is text.  A string still being typed,
with no closing quote yet, counts as a string: when the parse has an
error, the line is scanned (`eucalypt--line-text-state')."
  (let* ((pos (or pos (point)))
         (n (and (treesit-parser-list) (treesit-node-at pos)))
         (found nil) (done nil))
    (while (and n (not done))
      (let ((type (treesit-node-type n))
            (start (treesit-node-start n)))
        (cond ((equal type "interpolation_content") (setq done t))
              ;; Inside the braces but outside any content node: code the
              ;; parser rejected (`{a && b}'), still code to the reader.
              ((and (equal type "interpolation")
                    (< start pos (1- (treesit-node-end n))))
               (setq done t))
              ((equal type "format_spec")
               (setq done t found (cons 'format start)))
              ((member type eucalypt-mode--string-types)
               (setq done t
                     found (and (< start pos)
                                (or (< pos (treesit-node-end n))
                                    ;; At the end of a string the parser
                                    ;; closed with a missing quote: the
                                    ;; string is still being typed.
                                    (eucalypt--missing-closer-p n))
                                (cons 'string
                                      (if (eq (char-after start) ?\")
                                          start
                                        (1+ start))))))
              ((equal type "comment")
               (setq done t
                     found (and (< start pos)
                                (<= pos (treesit-node-end n))
                                (cons 'comment start))))))
      (setq n (treesit-node-parent n)))
    (or found
        ;; Not inside a parsed string or comment: perhaps an unterminated
        ;; one, which leaves the parse with an error.
        (and (not done)
             (treesit-parser-list)
             (treesit-node-check (treesit-buffer-root-node) 'has-error)
             (eucalypt--line-text-state pos)))))

(defun eucalypt--in-string-or-comment-p (&optional pos)
  "Non-nil when POS (default point) is inside a string literal or comment.
See `eucalypt--text-at'."
  (and (eucalypt--text-at pos) t))

(defun eucalypt--skip-space-and-comments-backward ()
  "Move point back over whitespace, newlines and `#' comments."
  (let ((done nil))
    (while (not done)
      (skip-chars-backward " \t\n")
      ;; The comment, if any, of the line point is on: scanned to its end,
      ;; as trailing whitespace after the comment has just been skipped.
      (let ((text (eucalypt--line-text-state (line-end-position))))
        (if (and (eq (car text) 'comment) (< (cdr text) (point)))
            (goto-char (cdr text))
          (setq done t))))))

(defun eucalypt--in-type-string-p (&optional pos)
  "Non-nil when POS (default point) is inside a type-annotation string.
That is an s-string (`s\"a → b\"'), or a string that is the value of a
`type:' key (`type: \"a → b\"', `type: c\"...\"'), on the key's line or a
later one: blank lines and comments between the key and the string are
skipped, and a `type:' inside a comment does not count."
  (let ((text (eucalypt--text-at pos)))
    (and (eq (car text) 'string)
         (save-excursion
           (goto-char (cdr text))
           (or (looking-back "\\_<s" (line-beginning-position))
               (progn
                 (when (memq (char-before) '(?c ?r)) (backward-char))
                 (eucalypt--skip-space-and-comments-backward)
                 (looking-back "\\_<type:" (line-beginning-position))))))))

(defun eucalypt--read-type-arrow ()
  "Read the rest of a `\\=\\->' chord, after its backslash.
Return the events to insert: the arrow → when `->' follows, otherwise the
backslash and the keys read, as typed.  A backslash after `\\=\\-' starts
a new chord; one straight after the first is an escaped backslash
\(`\\=\\\\=\\' in a c-string), so is inserted as typed."
  (let ((k1 (read-event "\\")))
    (if (not (eq k1 ?-))
        (list ?\\ k1)
      (let ((k2 (read-event "\\-")))
        (cond ((eq k2 ?>) (list ?→))
              ((eq k2 ?\\)
               (push k2 unread-command-events)
               (list ?\\ ?-))
              (t (list ?\\ ?- k2)))))))

(defun eucalypt--input-method (key)
  "Translate KEY with the `eucalypt' input method, except in text.
In a string or a comment KEY is inserted as typed, except that in a
type-annotation string (`eucalypt--in-type-string-p') the chord `\\=\\->'
enters the type arrow →.  No other chord translates there: in a c-string
or an r-string a backslash is an escape or text."
  (cond ((not (eucalypt--in-string-or-comment-p)) (quail-input-method key))
        ((and (eq key ?\\) (eucalypt--in-type-string-p))
         (eucalypt--read-type-arrow))
        (t (list key))))

(defun eucalypt--wrap-input-method ()
  "Use `eucalypt--input-method' while the `eucalypt' input method is active."
  (when (and (derived-mode-p 'eucalypt-mode)
             (equal current-input-method "eucalypt"))
    (setq-local input-method-function #'eucalypt--input-method)))

;;; Transient Unicode menu

(defmacro eucalypt--define-insert-command (name open &optional close)
  "Define the command `eucalypt-insert-NAME', inserting OPEN.
With CLOSE, also insert CLOSE after point, as the other half of a pair."
  `(defun ,(intern (format "eucalypt-insert-%s" name)) ()
     ,(format "Insert %s%s." open (or close ""))
     (interactive)
     (insert ,open)
     ,@(and close `((save-excursion (insert ,close))))))

(eucalypt--define-insert-command and "∧")
(eucalypt--define-insert-command or "∨")
(eucalypt--define-insert-command not "¬")
(eucalypt--define-insert-command lte "≤")
(eucalypt--define-insert-command gte "≥")
(eucalypt--define-insert-command neq "≠")
(eucalypt--define-insert-command negate "∸")
(eucalypt--define-insert-command divide "÷")
(eucalypt--define-insert-command divides "∣")
(eucalypt--define-insert-command not-divides "∤")
(eucalypt--define-insert-command xor "⊕")
(eucalypt--define-insert-command left-shift "≪")
(eucalypt--define-insert-command right-shift "≫")
(eucalypt--define-insert-command bullet "•")
(eucalypt--define-insert-command cons "‖")
(eucalypt--define-insert-command head "↑")
(eucalypt--define-insert-command non-nil? "✓")
(eucalypt--define-insert-command empty-set "∅")
(eucalypt--define-insert-command member "∈")
(eucalypt--define-insert-command not-member "∉")
(eucalypt--define-insert-command union "∪")
(eucalypt--define-insert-command intersect "∩")
(eucalypt--define-insert-command set-minus "∖")
(eucalypt--define-insert-command subset "⊆")
(eucalypt--define-insert-command superset "⊇")
(eucalypt--define-insert-command floor "⌊" "⌋")
(eucalypt--define-insert-command ceiling "⌈" "⌉")
(eucalypt--define-insert-command lens "‹" "›")
(eucalypt--define-insert-command idiot "⟦" "⟧")
(eucalypt--define-insert-command angle "⟨" "⟩")
(eucalypt--define-insert-command guillemet "«" "»")
(eucalypt--define-insert-command compose "∘")
(eucalypt--define-insert-command debug "▶")
(eucalypt--define-insert-command bitnot "⊝")
(eucalypt--define-insert-command naturals "ℕ")
(eucalypt--define-insert-command arrow "→")

(transient-define-prefix eucalypt-unicode-menu ()
  "Insert Eucalypt Unicode operators."
  ["Logical"
   ("a" "∧ and" eucalypt-insert-and)
   ("o" "∨ or" eucalypt-insert-or)
   ("n" "¬ not" eucalypt-insert-not)]
  ["Comparison"
   ("<" "≤ lte" eucalypt-insert-lte)
   (">" "≥ gte" eucalypt-insert-gte)
   ("!" "≠ neq" eucalypt-insert-neq)]
  ["Arithmetic"
   ("-" "∸ negate" eucalypt-insert-negate)
   ("d" "÷ divide" eucalypt-insert-divide)
   ("|" "∣ divides" eucalypt-insert-divides)
   ("/" "∤ not-divides" eucalypt-insert-not-divides)]
  ["Bitwise"
   ("x" "⊕ xor" eucalypt-insert-xor)
   ("L" "≪ left-shift" eucalypt-insert-left-shift)
   ("R" "≫ right-shift" eucalypt-insert-right-shift)]
  ["List / Anaphor"
   ("b" "• bullet" eucalypt-insert-bullet)
   ("C" "‖ cons" eucalypt-insert-cons)
   ("h" "↑ head" eucalypt-insert-head)
   ("?" "✓ non-nil?" eucalypt-insert-non-nil?)]
  ["Sets"
   ("e" "∅ empty-set" eucalypt-insert-empty-set)
   ("i" "∈ member" eucalypt-insert-member)
   ("I" "∉ not-member" eucalypt-insert-not-member)
   ("u" "∪ union" eucalypt-insert-union)
   ("&" "∩ intersect" eucalypt-insert-intersect)
   ("\\" "∖ set-minus" eucalypt-insert-set-minus)
   ("s" "⊆ subset" eucalypt-insert-subset)
   ("S" "⊇ superset" eucalypt-insert-superset)]
  ["Brackets"
   ("f" "⌊⌋ floor" eucalypt-insert-floor)
   ("F" "⌈⌉ ceiling" eucalypt-insert-ceiling)
   ("l" "‹› lens" eucalypt-insert-lens)
   ("[" "⟦⟧ idiot" eucalypt-insert-idiot)
   ("(" "⟨⟩ angle" eucalypt-insert-angle)
   ("q" "«» guillemet" eucalypt-insert-guillemet)]
  ["Other"
   ("c" "∘ compose" eucalypt-insert-compose)
   ("t" "▶ debug" eucalypt-insert-debug)
   ("~" "⊝ bitnot" eucalypt-insert-bitnot)
   ("N" "ℕ naturals" eucalypt-insert-naturals)
   ("T" "→ type arrow" eucalypt-insert-arrow)])

;;; Auto-unicodify

(defvar eucalypt--unicodify-replacements
  '(("&&" . "∧")
    ("||" . "∨")
    ("<=" . "≤")
    (">=" . "≥")
    ("!=" . "≠"))
  "ASCII to Unicode operator replacements for `eucalypt-unicodify'.")

(defun eucalypt-unicodify (&optional beg end)
  "Replace ASCII operator sequences with Unicode equivalents.
Operates on the region from BEG to END, or the entire buffer if no
region is active.  Skips replacements inside strings and comments."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (save-excursion
    (dolist (pair eucalypt--unicodify-replacements)
      (goto-char beg)
      (while (search-forward (car pair) end t)
        (let ((ppss (syntax-ppss (match-beginning 0))))
          (unless (or (nth 3 ppss)    ; inside string
                      (nth 4 ppss))   ; inside comment
            (replace-match (cdr pair) t t)))))))

;;; Bracket colouring

(defface eucalypt-unicode-bracket-face
  '((((background dark))
     :foreground "#e5c07b" :weight bold)
    (((background light))
     :foreground "#986801" :weight bold))
  "Face for Unicode bracket characters in Eucalypt mode."
  :group 'eucalypt)

(with-eval-after-load 'rainbow-delimiters
  (add-hook 'eucalypt-mode-hook #'rainbow-delimiters-mode))

;; Backtick is a metadata marker in eucalypt, not a paired quote.
;; Disable smartparens auto-pairing for ` in eucalypt buffers.
(with-eval-after-load 'smartparens
  (sp-local-pair 'eucalypt-mode "`" nil :actions nil))

;;; Code folding (treesit-fold)
;;
;; When the optional `treesit-fold' package is available, register fold
;; ranges for the main structural node types.  Install via:
;;   (package-install 'treesit-fold)     ; MELPA
;; or:
;;   (use-package treesit-fold :ensure t)
;;
;; Foldable constructs:
;;   block       — { declarations }
;;   list        — [ elements ]
;;   bracket_expr — ⟦ ... ⟧  (custom bracket pairs, including monadic blocks)

(defvar eucalypt-mode--treesit-fold-ranges
  '((block        . treesit-fold-range-seq)
    (list         . treesit-fold-range-seq)
    (bracket_expr . treesit-fold-range-seq))
  "Fold range rules for `eucalypt-mode', keyed by tree-sitter node type.")

(with-eval-after-load 'treesit-fold
  (add-to-list 'treesit-fold-range-alist
               (cons 'eucalypt-mode eucalypt-mode--treesit-fold-ranges)))

;;; Markdown highlighting within docstrings

(defun eucalypt--apply-markdown-faces (start end)
  "Apply markdown faces within the region from START to END."
  ;; Inline code: `code`
  (save-excursion
    (goto-char start)
    (while (re-search-forward "`\\([^`]+\\)`" end t)
      (put-text-property (match-beginning 0) (match-end 0)
                         'face 'font-lock-constant-face)))
  ;; Bold: **text**
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\\*\\*\\([^*]+\\)\\*\\*" end t)
      (put-text-property (match-beginning 1) (match-end 1)
                         'face 'bold)))
  ;; Italic: *text* (not preceded or followed by *)
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\\(?:^\\|[^*]\\)\\(\\*\\([^*]+\\)\\*\\)\\(?:[^*]\\|$\\)" end t)
      (put-text-property (match-beginning 2) (match-end 2)
                         'face 'italic))))

(defun eucalypt--fontify-markdown-in-docstrings (beg end)
  "Apply markdown highlighting within docstring regions between BEG and END.
The docstrings are whatever `highlights.scm' captures as documentation
\(`@comment.documentation'), restricted to string nodes."
  (when (and eucalypt-mode--doc-query
             (treesit-ready-p 'eucalypt t)
             (treesit-buffer-root-node 'eucalypt))
    (dolist (cap (treesit-query-capture
                  (treesit-buffer-root-node 'eucalypt)
                  eucalypt-mode--doc-query beg end))
      (when (and (eq (car cap) 'font-lock-doc-face)
                 (member (treesit-node-type (cdr cap))
                         '("docstring" "string" "c_string" "r_string")))
        (eucalypt--apply-markdown-faces
         (treesit-node-start (cdr cap))
         (treesit-node-end (cdr cap)))))))

;;; Mode definition

;;;###autoload
(define-derived-mode eucalypt-mode prog-mode "Eucalypt"
  "Major mode for editing Eucalypt files, powered by tree-sitter.

Key bindings:
\\{eucalypt-mode-map}"
  :group 'eucalypt
  :syntax-table eucalypt-mode--syntax-table

  (unless (treesit-ready-p 'eucalypt)
    (error "Tree-sitter grammar for Eucalypt is not available"))

  ;; Tree-sitter setup
  (treesit-parser-create 'eucalypt)

  ;; Comments
  (setq-local comment-start "# ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "#+ *")

  ;; Indentation
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width eucalypt-indent-offset)
  (setq-local treesit-simple-indent-rules eucalypt-mode--indent-rules)

  ;; Font-lock
  (eucalypt-mode--ensure-font-lock)
  (setq-local treesit-font-lock-settings eucalypt-mode--font-lock-settings)
  (setq-local treesit-font-lock-feature-list
              eucalypt-mode--font-lock-feature-list)

  ;; Navigation
  (setq-local treesit-defun-type-regexp "declaration")
  (setq-local treesit-defun-name-function #'eucalypt-mode--defun-name)

  ;; Imenu
  (setq-local treesit-simple-imenu-settings
              '(("Declaration" "\\`declaration\\'" nil eucalypt-mode--defun-name)))

  ;; Syntax propertize — mark string boundaries for syntax-ppss
  ;; so rainbow-delimiters and other packages can detect strings
  (setq-local syntax-propertize-function
              #'eucalypt-mode--syntax-propertize)

  ;; Enable tree-sitter features
  (treesit-major-mode-setup)

  ;; The input method leaves strings and comments alone
  (add-hook 'input-method-activate-hook #'eucalypt--wrap-input-method nil t)
  (eucalypt--wrap-input-method)

  ;; Markdown highlighting within docstrings (layered on top of font-lock)
  (jit-lock-register #'eucalypt--fontify-markdown-in-docstrings))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.eu\\'" . eucalypt-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.eucalypt\\'" . eucalypt-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("Eufile\\'" . eucalypt-mode))

(provide 'eucalypt-mode)

;;; eucalypt-mode.el ends here
