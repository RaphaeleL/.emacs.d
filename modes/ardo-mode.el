;;; ardo-mode.el --- Major mode for the Ardo programming language  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ardo compiler repository
;;
;; Author: Ardo compiler repository
;; Version: 1.0.0
;; Keywords: languages
;; Package-Requires: ((emacs "27.1"))

;;; Commentary:

;; A major mode for Ardo (*.ao) source files.  It provides font-lock
;; highlighting for the whole lexical surface (directives, keywords,
;; builtin and capitalized type names, function names, `NAME ::' constants,
;; strings, character literals, numbers), correct handling of nestable
;; `/* ... */' block comments (plus `//' line comments and `/** ... */'
;; documentation comments), imenu entries, and `beginning-of-defun' /
;; `end-of-defun' navigation.

;;; Code:

(require 'syntax)

(defgroup ardo nil
  "Major mode for editing Ardo code."
  :group 'languages
  :prefix "ardo-")

(defvar ardo-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Identifiers: [A-Za-z_][A-Za-z0-9_]*.
    (modify-syntax-entry ?_ "w" table)
    ;; `//' line comments ...
    (modify-syntax-entry ?/ ". 124b" table)
    ;; ... and nestable `/* ... */' block comments (the `n' flag).
    (modify-syntax-entry ?* ". 23n" table)
    ;; A newline ends `//' comments (but not block comments).
    (modify-syntax-entry ?\n "> b" table)
    ;; Strings and character literals, with backslash escapes.
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?' "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    ;; `#' introduces directives; it never starts a comment.
    (modify-syntax-entry ?# "." table)
    table)
  "Syntax table for `ardo-mode'.")

(defun ardo-syntax-propertize (start end)
  "Apply `syntax-table' properties between START and END for `ardo-mode'.
Nested block comments need none: the syntax table marks them nestable."
  (ardo-syntax-propertize-strings start end)
  (ardo-syntax-propertize-here-strings start end)
  (ardo-syntax-propertize-labels start end))

(defun ardo-syntax-propertize-labels (start end)
  "Mark the quote of loop labels (`'outer') between START and END as punctuation.
A label has no closing quote, so it must not open a character literal."
  (goto-char start)
  (while (re-search-forward "'[[:alpha:]_][[:alnum:]_]*\\_>\\([^']\\|$\\)" end t)
    (let ((quote (match-beginning 0)))
      (goto-char (match-beginning 1)) ; rescan the character after the name
      (unless (nth 8 (save-excursion (syntax-ppss quote))) ; not in a comment/string
        (put-text-property quote (1+ quote) 'syntax-table (string-to-syntax "."))))))

(defun ardo-syntax-propertize-strings (start end)
  "Mark multi-line and raw strings between START and END.
`\"\"\"...\"\"\"' and raw `r\"...\"' / `r\"\"\"...\"\"\"' strings become generic
strings (fence `|' on the first and last quote) so the quotes inside them do
not end the string; inside raw strings, backslashes are plain punctuation."
  (goto-char start)
  (while (re-search-forward
          "\\(\\_<r\\)?\\(\"\"\"\\(?:.\\|\n\\)*?\"\"\"\\)\\|\\_<r\\(\"[^\"\n]*\"\\)" end t)
    (let* ((group (if (match-beginning 2) 2 3))
           (raw (or (match-beginning 1) (match-beginning 3)))
           (open (match-beginning group))
           (close (1- (match-end group))))
      (unless (nth 8 (save-excursion (syntax-ppss open))) ; not in a comment/string
        (put-text-property open (1+ open) 'syntax-table (string-to-syntax "|"))
        (put-text-property close (1+ close) 'syntax-table (string-to-syntax "|"))
        (save-excursion
          (goto-char (1+ open))
          (while (re-search-forward (if raw "[\"\\\\]" "\"") close t)
            (put-text-property (1- (point)) (point) 'syntax-table
                               (string-to-syntax "."))))))))

(defun ardo-syntax-propertize-here-strings (start end)
  "Mark `#string DELIM' here-strings between START and END.
The line break after `#string DELIM' and the one before the closing DELIM
line become string fences; quotes and backslashes inside are punctuation."
  (goto-char start)
  (while (re-search-forward
          "#string[ \t]+\\([[:alpha:]_][[:alnum:]_]*\\)[ \t]*\n" end t)
    (let ((open (1- (point)))
          (delim (match-string 1)))
      (unless (nth 8 (save-excursion (syntax-ppss (match-beginning 0))))
        (when (re-search-forward
               (concat "^[ \t]*" (regexp-quote delim) "\\_>") nil t)
          (let ((close (1- (line-beginning-position))))
            (when (> close open)
              (put-text-property open (1+ open) 'syntax-table (string-to-syntax "|"))
              (put-text-property close (1+ close) 'syntax-table (string-to-syntax "|"))
              (save-excursion
                (goto-char (1+ open))
                (while (re-search-forward "[\"\\\\]" close t)
                  (put-text-property (1- (point)) (point) 'syntax-table
                                     (string-to-syntax ".")))))))))))

(defun ardo-syntactic-face (state)
  "Return the font-lock face for the syntactic context STATE.
Comments win over strings so that text inside a nested block comment keeps
the comment face; `/** ... */' comments use `font-lock-doc-face'."
  (cond
   ((nth 4 state)
    (let ((cstart (nth 8 state)))
      (if (and cstart
               (eq (char-after cstart) ?/)
               (eq (char-after (1+ cstart)) ?*)
               (eq (char-after (+ cstart 2)) ?*)
               (not (eq (char-after (+ cstart 3)) ?/)))
          font-lock-doc-face
        font-lock-comment-face)))
   ((nth 3 state)
    font-lock-string-face)))

(defconst ardo-mode--defun-regexp
  "^\\s-*\\(?:pub\\s-+\\)?\\(?:\\(?:fn\\|struct\\|enum\\|#extern\\)\\_>\\|[[:alnum:]_.<>, ]+\\s-*::\\)"
  "Regexp matching the start of a top-level Ardo definition.")

(defun ardo-beginning-of-defun (&optional arg)
  "Move backward to the start of the current or previous Ardo definition.
With ARG, do it that many times; negative ARG moves forward."
  (interactive "^p")
  (setq arg (or arg 1))
  (let ((search-fn (if (>= arg 0) #'re-search-backward #'re-search-forward))
        (count (abs arg)))
    (while (> count 0)
      (if (funcall search-fn ardo-mode--defun-regexp nil t)
          (progn
            (goto-char (match-beginning 0))
            (setq count (1- count)))
        (goto-char (if (>= arg 0) (point-min) (point-max)))
        (setq count 0)))
    (beginning-of-line)))

(defun ardo-end-of-defun (&optional arg)
  "Move forward to the start of the next Ardo definition, ARG times."
  (interactive "^p")
  (setq arg (max 1 (or arg 1)))
  (while (> arg 0)
    (forward-line 1)
    (if (re-search-forward ardo-mode--defun-regexp nil t)
        (progn
          (goto-char (match-beginning 0))
          (setq arg (1- arg)))
      (goto-char (point-max))
      (setq arg 0))))

(defconst ardo-mode-font-lock-keywords
  (let* ((kw (regexp-opt '("and" "as" "break" "case" "continue" "default" "goto"
                           "defer" "deinit" "else" "enum" "fails" "fn" "for" "if"
                           "in" "is" "match" "not" "or" "pub" "return"
                           "struct" "then" "to" "until" "while" "using" "union" "var" "xx" "try")
                         'symbols))
         (reserved (regexp-opt '("async" "await" "class" "impl"
                                 "module" "nil" "trait" "use"
                                 "yield")
                               'symbols))
         (types (regexp-opt '("bool" "char" "byte" "short" "ushort" "int"
                              "uint" "long" "ulong" "s8" "s16" "s32" "s64"
                              "u8" "u16" "u32" "u64" "f32" "f64" "float"
                              "double" "string")
                            'symbols))
         (builtins (regexp-opt '("alloc" "free" "sizeof" "alignof" "offset" "move_out" "assert"
                                 "volatile_load" "volatile_store" "fence"
                                 "atomic_load" "atomic_store" "atomic_swap" "atomic_add" "atomic_sub"
                                 "atomic_and" "atomic_or" "atomic_xor" "atomic_cas")
                               'symbols))
         ;; Exactly the directives the lexer knows.
         (directives (concat "#" (regexp-opt '("import" "load" "library" "c_import" "assert" "all"
                                               "char" "repeat" "type" "cast" "ignore" "error"
                                               "go" "run" "unsafe" "scope" "call" "borrow" "maybe" "copy" "on" "extern"
                                               "c_callback" "export" "decorate" "require"
                                               "deprecated" "no_trace" "inline" "noinline" "cold" "pre" "post" "likely" "unlikely" "thread_local" "fields" "autoinit" "no_eq" "value" "flags" "embed" "quote" "insert" "todo" "unreachable" "here" "packed" "align" "key"
                                               "bits" "if" "target" "empty")
                                             t)
                             "\\_>"))
         ;; Capitalized identifiers that are not SCREAMING_CASE:
         ;; `Shape', `List', `Point2D', and single-letter type params `T'.
         (user-types "\\_<[[:upper:]]\\(?:\\|[[:alnum:]_]*[[:lower:]][[:alnum:]_]*\\)\\_>")
         ;; SCREAMING_CASE names: by convention constants.
         (constants "\\_<[[:upper:]][[:upper:]_0-9]\\{1,\\}\\_>")
         (number-face (if (facep 'font-lock-number-face)
                          'font-lock-number-face
                        'font-lock-constant-face)))
    `(;; Directives (`#' never starts a comment).
      (,directives 0 font-lock-preprocessor-face)
      ;; `---': the default value of the declared type.
      ("---" 0 font-lock-constant-face)
      ;; `ok(v)' / `error(e)' and the `error' keyword.
      ("\\_<\\(ok\\)\\s-*(" 1 font-lock-warning-face)
      ("\\_<error\\_>" 0 font-lock-warning-face)
      ("\\_<\\(?:null\\|none\\)\\_>" 0 font-lock-constant-face)
      ("\\_<\\(?:self\\|it\\)\\_>" 0 font-lock-variable-name-face)
      ;; Variadics: `xs: ..int', `args: ..', `f(..xs)'.
      ("\\(?:[:(,][ \t]*\\)\\(\\.\\.\\)[^.]" 1 font-lock-keyword-face)
      ;; Loop labels: `'outer for ...', `break 'outer;'.
      ("'[[:alpha:]_][[:alnum:]_]*\\_>\\(?:[^']\\|$\\)" 0 font-lock-constant-face)
      ;; `fn name'.
      ("\\_<fn\\s-+\\([[:word:]]+\\)" 1 font-lock-function-name-face)
      ;; `name :: fn(...)' / `name :: #on Type fn(...)'.
      ("\\_<\\([[:word:]]+\\)\\s-*::\\s-*\\(?:#[[:word:]]+\\(?:([^)]*)\\)?\\s-+\\)*\\(?:[[:word:].<>, ]*\\s-+\\(?:#[[:word:]]+\\(?:([^)]*)\\)?\\s-+\\)*\\)?fn\\_>" 1 font-lock-function-name-face)
      ;; `name :: (a: T) R', `main :: ()', `len :: #on List<T> () int',
      ;; `max :: <T>(a: T, b: T) T': the parameters are empty or hold a
      ;; `:', so the constant `X :: (1 + 2)' is not a function.
      ("^[ \t]*\\(?:pub[ \t]+\\)?\\([[:alpha:]_][[:alnum:]_]*\\)[ \t]*::[ \t]*\\(?:#[[:alpha:]_]+\\(?:([^)]*)\\)?\\(?:[ \t]+[[:upper:]][[:alnum:]_<>, ]*\\)?[ \t]*\\)*\\(?:<[^>]*>[ \t]*\\)?(\\(?:[ \t]*)\\|[^()]*:\\)"
       1 font-lock-function-name-face)
      ;; Booleans.
      ("\\_<\\(?:true\\|false\\)\\_>" 0 font-lock-constant-face)
      (,constants 0 font-lock-constant-face)
      (,user-types 0 font-lock-type-face)
      (,types 0 font-lock-type-face)
      (,builtins 0 font-lock-builtin-face)
      ;; `str(x)' is a builtin only when called: `str.concat' is the str module.
      ("\\_<\\(str\\)\\s-*(" 1 font-lock-builtin-face)
      (,reserved 0 font-lock-keyword-face)
      (,kw 0 font-lock-keyword-face)
      ;; `type Name = T;` / `distinct type Name = T;`: only at the start of a declaration
      ("^[ \t]*\\(?:pub[ \t]+\\)?\\(\\(?:distinct[ \t]+\\)?type\\)[ \t]+\\([A-Za-z_][A-Za-z0-9_]*\\)"
       (1 font-lock-keyword-face) (2 font-lock-type-face))
      ;; Numbers.
      ("\\_<0[xX][[:xdigit:]_]+\\_>" 0 ',number-face)
      ("\\_<0[bB][01_]+\\_>" 0 ',number-face)
      ("\\_<0[oO][0-7_]+\\_>" 0 ',number-face)
      ("\\_<[[:digit:]][[:digit:]_]*\\(?:\\.[[:digit:]_]+\\)?\\(?:[eE][+-]?[[:digit:]]+\\)?\\_>" 0 ',number-face)))
  "Font-lock rules for `ardo-mode'.")

(defun ardo--previous-non-empty-line ()
  (save-excursion
    (move-beginning-of-line nil)
    (if (bobp) nil
      (forward-line -1)
      (while (and (not (bobp)) (string-empty-p (string-trim-right (thing-at-point 'line t)))) (forward-line -1))
      (if (string-empty-p (string-trim-right (thing-at-point 'line t))) nil
        (cons (thing-at-point 'line t) (current-indentation))))))

(defconst ardo--function-header-re
  (concat "^[ \t]*\\(pub[ \t]+\\)?[A-Za-z_][A-Za-z0-9_]*[ \t]*::[ \t]*"
          ;; markers: `#on Type`, `#unsafe`, ...
          "\\(#[a-z_]+\\([ \t]+[A-Z][A-Za-z0-9_<>, ]*\\)?[ \t]*\\)*"
          ;; type parameters, then the parameter list (one level of
          ;; parentheses inside, for `fn(int)` types)
          "\\(<[^>]*>[ \t]*\\)?\\(([^()]*\\(([^()]*)[^()]*\\)*)\\)"
          ;; the result types, nothing else: no `(`, `=` or `then`
          "\\([ \t]*:?[ \t]*[][A-Za-z0-9_<>,.?*# \t]*\\)$")
  "A function declaration whose body starts on the next line.")

(defun ardo--opens-block-p (line)
  "Whether LINE is a header whose block is indented below it."
  (let ((l (string-trim-right (replace-regexp-in-string "[ \t]*//.*$" "" line))))
    (cond
     ((string-match-p "\\_<then[ \t]+[^ \t]" l) nil)
     ((string-match-p "\\(\\_<then\\|\\_<else\\|::\\)$" l) t)
     ((string-match-p "\\_<else[ \t]*([ \t]*[A-Za-z_][A-Za-z0-9_]*[ \t]*)$" l) t)
     ((string-match-p "^[ \t]*\\('[A-Za-z_][A-Za-z0-9_]*[ \t]+\\)?\\(if\\|else\\|for\\|while\\|match\\|defer\\|try\\|#if\\|#scope\\|#unsafe\\|#run\\|compile_time\\)\\_>" l) t)
     ;; A function header without a body on its line: `main :: ()`,
     ;; `area :: (s: Shape) long`, `len :: #on List<T> () int, Error`.
     ((and (string-match ardo--function-header-re l)
           ;; parameters are `name: T`: `X :: (1 + 2)` is a constant
           (let ((params (match-string 5 l)))
             (or (string-match-p "^([ \t]*)$" params) (string-match-p ":" params))))
      t)
     ((string-match-p "\\_<\\(struct\\|enum\\|union\\)\\(<[^>]*>\\)?\\(:[ \t]*[A-Za-z0-9_]+\\)?$" l) t)
     ((and (string-match-p "::.*\\_<fn\\_>" l) (not (string-match-p "#extern" l))) t)
     ((string-match-p "\\([([{,]\\|[-+*/%=<>|&^]\\|\\_<and\\|\\_<or\\)$" l) t))))

(defun ardo--desired-indentation ()
  "One level deeper after a block header or an unfinished line, else as the line before."
  (let ((prev (ardo--previous-non-empty-line)))
    (if (not prev) (current-indentation)
      (if (ardo--opens-block-p (car prev)) (+ (cdr prev) 4) (cdr prev)))))

(defun ardo--indent-levels ()
  "The indentations the current line may have, deepest first: the computed
one, then every enclosing level down to column 0 (like `python-mode')."
  (let ((desired (ardo--desired-indentation)) (levels nil))
    (let ((i (- desired (% desired 4))))
      (while (>= i 0) (push i levels) (setq i (- i 4))))
    (delete-dups (cons desired (nreverse levels)))))

(defun ardo-indent-line ()
  "Indent the current line. On a line already at a valid level, TAB moves it
one level back, through every enclosing level and around to the deepest one."
  (interactive)
  (when (not (bobp))
    (let* ((levels (ardo--indent-levels))
           (cur (current-indentation))
           (n (max (- (current-column) cur) 0))
           (target (if (and (memq this-command '(indent-for-tab-command ardo-indent-line))
                            (memq cur levels))
                       (or (cadr (memq cur levels)) (car levels))
                     (car levels))))
      (indent-line-to target) (forward-char n))))

(defun ardo-dedent-line-backspace (arg)
  "In the leading whitespace of a line, delete one indentation level;
elsewhere delete ARG characters backwards."
  (interactive "*p")
  (if (and (= arg 1) (not (bolp)) (not (use-region-p))
           (<= (current-column) (current-indentation)))
      (let ((col (current-indentation)))
        (indent-line-to (* 4 (/ (1- col) 4))))
    (backward-delete-char-untabify arg)))

(defvar ardo-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "DEL") #'ardo-dedent-line-backspace)
    (define-key map (kbd "<backtab>") #'ardo-dedent-line)
    map)
  "Keymap for `ardo-mode'.")

(defun ardo-dedent-line ()
  "Move the current line one indentation level back."
  (interactive)
  (let ((n (max (- (current-column) (current-indentation)) 0)))
    (indent-line-to (max 0 (* 4 (/ (1- (max 1 (current-indentation))) 4))))
    (forward-char n)))

;;;###autoload
(define-derived-mode ardo-mode prog-mode "Ardo"
  :syntax-table ardo-mode-syntax-table
  (setq-local indent-line-function #'ardo-indent-line)
  (setq-local parse-sexp-lookup-properties t)
  (setq-local parse-sexp-ignore-comments t)
  (setq-local syntax-propertize-function #'ardo-syntax-propertize)
  (setq-local font-lock-defaults
              '(ardo-mode-font-lock-keywords nil nil nil
                (font-lock-syntactic-face-function . ardo-syntactic-face)))
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "//+\\s-*")
  (setq-local imenu-generic-expression
              '(("Functions" "^\\s-*\\(?:pub\\s-+\\)?\\([[:word:]]+\\)\\s-*::\\s-*\\(?:#[[:word:]]+\\(?:([^)]*)\\)?\\s-+\\)*fn\\_>" 1)
                ("Types" "^\\s-*\\(?:pub\\s-+\\)?\\([[:word:]]+\\)\\s-*::\\s-*\\(?:#[[:word:]]+\\(?:([^)]*)\\)?\\s-+\\)*\\(?:struct\\|enum\\)\\_>" 1)
                ("Constants" "^\\s-*\\(?:pub\\s-+\\)?\\([[:upper:]_][[:upper:][:digit:]_]*\\)\\s-*::" 1)))
  (setq-local imenu-case-fold-search nil)
  (setq-local beginning-of-defun-function #'ardo-beginning-of-defun)
  (setq-local end-of-defun-function #'ardo-end-of-defun))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.ao\\'" . ardo-mode))

;; Language server: `ardo --lsp'.  Eglot (built into
;; Emacs 29) and lsp-mode both know it once loaded; start it with `M-x eglot'
;; or `M-x lsp', or add `eglot-ensure' to `ardo-mode-hook'.
(defcustom ardo-lsp-command '("ardo" "--lsp")
  "Command that starts the Ardo language server.
Use an absolute path when `ardo' is not on `exec-path' (GUI Emacs on
macOS does not inherit the shell's PATH)."
  :type '(repeat string)
  :group 'ardo)

(with-eval-after-load 'eglot
  (defvar eglot-server-programs)
  (add-to-list 'eglot-server-programs `(ardo-mode . ,(lambda (&rest _) ardo-lsp-command))))

(declare-function lsp-register-client "lsp-mode")
(declare-function make-lsp-client "lsp-mode")
(declare-function lsp-stdio-connection "lsp-mode")
(declare-function lsp-activate-on "lsp-mode")
(defvar lsp-language-id-configuration)
(with-eval-after-load 'lsp-mode
  (add-to-list 'lsp-language-id-configuration '(ardo-mode . "ardo"))
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection (lambda () ardo-lsp-command))
                    :activation-fn (lsp-activate-on "ardo")
                    :server-id 'ardo)))

(provide 'ardo-mode)

;;; ardo-mode.el ends here
