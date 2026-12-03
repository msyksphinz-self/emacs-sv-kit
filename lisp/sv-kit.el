;;; sv-kit.el --- SystemVerilog parser, linter and formatter -*- lexical-binding: t; -*-

;; Author: SCARIV project
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: languages, tools, verilog
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; sv-kit glues the tokenizer, parser, linter and formatter together and
;; hands them to Emacs: a Flymake backend, an imenu index, an instantiation
;; template generator and a batch entry point for continuous integration.
;;
;; It is a minor mode, so it layers on top of whatever major mode you
;; already use for Verilog -- `verilog-mode', `verilog-ts-mode' or plain
;; `prog-mode':
;;
;;   (add-hook 'verilog-mode-hook #'sv-kit-mode)
;;
;; Inside a buffer with `sv-kit-mode' on:
;;
;;   C-c C-f   format the buffer          `sv-format-buffer'
;;   C-c C-r   format the region          `sv-format-region'
;;   C-c C-l   list the lint findings     `sv-kit-lint'
;;   C-c C-i   insert an instantiation    `sv-kit-insert-instance'
;;   C-c C-p   add the missing ports      `sv-kit-update-instance'
;;   C-c C-d   declare missing signals    `sv-kit-declare-missing-signals'
;;   C-c C-h   browse the design tree     `sv-hierarchy'
;;   C-c C-n   rename the name at point   `sv-kit-rename'
;;   C-c C-u   jump to a design unit      `sv-kit-goto-unit'

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'flymake)
(require 'sv-lexer)
(require 'sv-parser)
(require 'sv-lint)
(require 'sv-format)
(require 'sv-index)
(require 'sv-ide)
(require 'sv-refactor)
(require 'sv-hierarchy)

(defgroup sv-kit nil
  "SystemVerilog tooling: parser, linter and formatter."
  :group 'languages
  :prefix "sv-kit-")

(defcustom sv-kit-format-on-save nil
  "When non-nil, `sv-kit-mode' formats the buffer before saving it."
  :type 'boolean
  :group 'sv-kit)

(defcustom sv-kit-use-indent-function t
  "When non-nil, `sv-kit-mode' takes over TAB with `sv-format-indent-line'."
  :type 'boolean
  :group 'sv-kit)


;;;; Project scanning

(defun sv-kit-project-root (&optional directory)
  "Return the project root above DIRECTORY, or DIRECTORY itself."
  (sv-index-root directory))

(defun sv-kit-project-files (&optional root-directory)
  "Return every Verilog source under ROOT-DIRECTORY."
  (sv-index-project-files root-directory))

(defun sv-kit-module-table (&optional force)
  "Return the design units of the current project.
The index behind it caches each file against its modification time, so
FORCE only asks for the list of files to be scanned again."
  (when force (sv-index-invalidate))
  (sv-index-lint-table))

;;;; Linting

(defun sv-kit-diagnostics (&optional buffer wait)
  "Return the lint findings of BUFFER, the current one by default.
The checks that reach across files need the project index, which can
take a while the first time in a large design.  Until it exists the
buffer is linted on its own -- the cross-file rules quietly skip
modules they cannot see -- while the index is built in the background,
and Flymake runs again once it is ready.  With WAIT non-nil, and always
in batch where no timer would ever fire, the index is instead built on
the spot, however long that takes."
  (with-current-buffer (or buffer (current-buffer))
    (if (or wait noninteractive (sv-index-project-ready-p))
        (sv-lint-buffer nil (sv-kit-module-table))
      (sv-index-build-in-background nil #'sv-kit--lint-when-indexed)
      (sv-lint-buffer))))

(defun sv-kit--lint-when-indexed (_index)
  "Lint every `sv-kit-mode' buffer again, now that the project index exists."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (bound-and-true-p sv-kit-mode)
                 (bound-and-true-p flymake-mode))
        (flymake-start)))))

;;;###autoload
(defun sv-kit-lint (&optional buffer)
  "Lint BUFFER and show the findings in a `compilation-mode' buffer.

A buffer larger than `sv-index-max-file-size\=' is not linted; that is
the freeze the limit exists to prevent.  Flymake simply stays quiet
about such a buffer, but a command asked for by name has to say so: an
empty finding list would read as a clean file."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (when (sv-index-buffer-large-p buffer)
      (user-error "%s is larger than `sv-index-max-file-size'; it is not linted"
                  (buffer-name buffer)))
    (sv-kit--lint-into-buffer buffer)))

(defun sv-kit--lint-into-buffer (buffer)
  "Lint BUFFER and show its findings, the size check already made."
  (let* ((name (or (buffer-file-name buffer) (buffer-name buffer)))
         (diagnostics (sv-kit-diagnostics buffer t))
         (output (get-buffer-create "*sv-lint*")))
    (with-current-buffer output
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Linting %s\n\n" name))
        (dolist (diagnostic diagnostics)
          (insert (sv-diagnostic-format diagnostic) "\n"))
        (insert (format "\n%d finding(s).\n" (length diagnostics)))
        (goto-char (point-min)))
      (compilation-mode)
      (setq-local compilation-error-regexp-alist '(gnu)))
    (display-buffer output)
    (message "%d finding(s)" (length diagnostics))
    diagnostics))

;;;###autoload
(defun sv-kit-lint-project ()
  "Lint every Verilog source of the current project."
  (interactive)
  (let* ((files (sv-kit-project-files))
         (table (sv-lint-build-module-table files))
         (output (get-buffer-create "*sv-lint*"))
         (total 0))
    (with-current-buffer output
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Linting %d file(s) under %s\n\n"
                        (length files) (sv-kit-project-root)))
        (dolist (file files)
          (dolist (diagnostic (sv-lint-file file table))
            (setq total (1+ total))
            (insert (sv-diagnostic-format diagnostic) "\n")))
        (insert (format "\n%d finding(s).\n" total))
        (goto-char (point-min)))
      (compilation-mode)
      (setq-local compilation-error-regexp-alist '(gnu)))
    (display-buffer output)
    (message "%d finding(s) in %d file(s)" total (length files))))

(defun sv-kit--diagnostic-regions (diagnostics)
  "Return the buffer region each of DIAGNOSTICS covers, as conses of positions.
DIAGNOSTICS must be ordered by line, which is how `sv-lint-buffer'
returns them: the buffer is then walked just once, where looking every
line up from the top would read a large buffer over again per finding."
  (save-excursion
    (goto-char (point-min))
    (let ((line 1))
      (mapcar
       (lambda (diagnostic)
         (forward-line (- (sv-diagnostic-line diagnostic) line))
         (setq line (sv-diagnostic-line diagnostic))
         (let* ((start (min (point-max)
                            (+ (point) (sv-diagnostic-col diagnostic))))
                (end (save-excursion
                       (goto-char start)
                       (if (re-search-forward "[A-Za-z0-9_$]+\\|.\\|\n"
                                              (line-end-position) t)
                           (match-end 0)
                         (min (point-max) (1+ start))))))
           (cons start (max end (1+ start)))))
       diagnostics))))

(defun sv-kit-flymake-backend (report-fn &rest _args)
  "Report the SystemVerilog lint findings of this buffer to REPORT-FN.
A buffer larger than `sv-index-max-file-size' reports no findings;
linting one would hold the session for minutes."
  (if (sv-index-buffer-large-p)
      (funcall report-fn nil)
    (let* ((buffer (current-buffer))
           (diagnostics (sv-kit-diagnostics buffer)))
      (funcall
       report-fn
       (cl-mapcar
        (lambda (diagnostic region)
          (flymake-make-diagnostic
           buffer (car region) (cdr region)
           (cl-case (sv-diagnostic-severity diagnostic)
             (error :error)
             (warning :warning)
             (t :note))
           (format "%s [%s]"
                   (sv-diagnostic-message diagnostic)
                   (sv-diagnostic-rule diagnostic))))
        diagnostics (sv-kit--diagnostic-regions diagnostics))))))


;;;; Navigation and templates

(defun sv-kit--unit-position (tree unit)
  "Return the buffer position where UNIT of TREE starts."
  (let ((vector (plist-get tree :significant))
        (index (plist-get unit :beg)))
    (if (and vector index (< index (length vector)))
        (sv-token-start (aref vector index))
      (point-min))))

(defun sv-kit-imenu-index ()
  "Build an imenu index of the design units in this buffer.
The parse tree comes from `sv-index-buffer', so it is shared with
completion and ElDoc, and a buffer too large to parse yields an empty
index instead of a frozen session."
  (let* ((tree (car (sv-index-buffer)))
         (units '()) (instances '()) (blocks '()) (routines '()))
    (dolist (unit (plist-get tree :units))
      (push (cons (format "%s %s" (plist-get unit :type)
                          (or (plist-get unit :name) "?"))
                  (sv-kit--unit-position tree unit))
            units)
      (dolist (instance (sv-parse-collect unit 'instance))
        (push (cons (format "%s : %s"
                            (or (plist-get instance :name) "?")
                            (plist-get instance :module))
                    (sv-kit--unit-position tree instance))
              instances))
      (dolist (type '(function task))
        (dolist (node (sv-parse-collect unit type))
          (push (cons (format "%s %s" type (or (plist-get node :name) "?"))
                      (sv-kit--unit-position tree node))
                routines)))
      (dolist (node (sv-parse-collect unit 'always))
        (push (cons (format "%s @%d" (plist-get node :kind) (plist-get node :line))
                    (sv-kit--unit-position tree node))
              blocks)))
    (cl-remove-if-not
     #'cdr
     (list (cons "Units" (nreverse units))
           (cons "Instances" (nreverse instances))
           (cons "Subprograms" (nreverse routines))
           (cons "Blocks" (nreverse blocks))))))

;;;###autoload
(defun sv-kit-goto-unit ()
  "Jump to a design unit of this buffer, chosen by name.

A buffer larger than `sv-index-max-file-size\=' is not parsed: this is one
of the two commands that parse it themselves rather than through
`sv-index-buffer\=', so the limit is read here."
  (interactive)
  (when (sv-index-buffer-large-p)
    (user-error "%s is larger than `sv-index-max-file-size'; it is not parsed"
                (buffer-name)))
  (let* ((tree (sv-parse-buffer))
         (choices (mapcar (lambda (unit)
                            (cons (format "%s %s" (plist-get unit :type)
                                          (or (plist-get unit :name) "?"))
                                  (sv-kit--unit-position tree unit)))
                          (plist-get tree :units))))
    (if (null choices)
        (message "No design unit found")
      (let ((choice (completing-read "Design unit: " choices nil t)))
        (push-mark)
        (goto-char (cdr (assoc choice choices)))))))

(defun sv-kit-instance-template (unit &optional instance-name)
  "Return an instantiation of UNIT named INSTANCE-NAME as a string."
  (let* ((name (plist-get unit :name))
         (instance (or instance-name (concat "u_" name)))
         (params (plist-get unit :params))
         (ports (plist-get unit :ports))
         (width (apply #'max 1 (mapcar (lambda (port)
                                         (length (or (plist-get port :name) "")))
                                       ports)))
         (lines '()))
    (push (if params
              (format "%s #(" name)
            (format "%s %s (" name instance))
          lines)
    (when params
      (let ((param-width (apply #'max 1 (mapcar (lambda (param)
                                                  (length (plist-get param :name)))
                                                params))))
        (let ((rest params))
          (while rest
            (push (format "    .%s%s (%s)%s"
                          (plist-get (car rest) :name)
                          (make-string (- param-width
                                          (length (plist-get (car rest) :name)))
                                       ?\s)
                          (plist-get (car rest) :name)
                          (if (cdr rest) "," ""))
                  lines)
            (setq rest (cdr rest)))))
      (push (format "  ) %s (" instance) lines))
    (let ((rest ports))
      (while rest
        (let ((port (car rest)))
          (push (format "    .%s%s (%s)%s"
                        (plist-get port :name)
                        (make-string (- width (length (plist-get port :name))) ?\s)
                        (plist-get port :name)
                        (if (cdr rest) "," ""))
                lines))
        (setq rest (cdr rest))))
    (push "  );" lines)
    (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))

;;;###autoload
(defun sv-kit-insert-instance (name)
  "Insert an instantiation template for the module NAME.
The module is looked up in the project, so its ports and parameters are
filled in for you."
  (interactive
   (let ((table (sv-kit-module-table)))
     (list (completing-read
            "Instantiate module: "
            (let ((names '()))
              (maphash (lambda (key value)
                         (when (and (listp value)
                                    (memq (plist-get value :type)
                                          '(module interface program)))
                           (push key names)))
                       table)
              (sort names #'string<))
            nil t))))
  (let* ((unit (gethash name (sv-kit-module-table))))
    (if (not (and (listp unit) (plist-get unit :name)))
        (user-error "No module named `%s' in this project" name)
      (let ((start (point)))
        (insert (sv-kit-instance-template unit))
        (indent-region start (point))))))


(defun sv-kit--instance-context ()
  "Return the instantiation at point, whether point is in its ports or not."
  (or (sv-ide-instance-context)
      (save-excursion
        (let ((limit (line-end-position 4))
              (found nil))
          (goto-char (line-beginning-position))
          (while (and (not found) (search-forward "(" limit t))
            (let ((context (sv-ide-instance-context (point))))
              (when (and context (sv-index-unit (plist-get context :module)))
                (setq found context))))
          found))))

(defun sv-kit--instance-start (open)
  "Return where the instantiation whose port list opens at OPEN begins.
That is the module name, stepping back over the instance name, an
instance array and a parameter override, whichever are there."
  (save-excursion
    (goto-char open)
    (skip-chars-backward " \t\n")
    ;; An instance array sits between the name and its ports.
    (when (eq (char-before) ?\])
      (ignore-errors (backward-sexp))
      (skip-chars-backward " \t\n"))
    (skip-syntax-backward "w_")
    (skip-chars-backward " \t\n")
    ;; A parameter override sits between the module and the instance name.
    (when (eq (char-before) ?\))
      (ignore-errors (backward-sexp))
      (skip-chars-backward " \t\n")
      (when (eq (char-before) ?#) (backward-char 1))
      (skip-chars-backward " \t\n"))
    (skip-syntax-backward "w_")
    (point)))

;;;###autoload
(defun sv-kit-align-instance-ports ()
  "Line up the parentheses of the connections in the instantiation at point.
Both of them: every `.port (signal)\=' gets its `(\=' on one column and the
`)\=' that closes it on another, over the port list and the parameter
override alike.

    .i_clk   (i_clk  ),
    .i_rst_n (i_rst_n),

The formatter leaves the closing parenthesis where it falls unless
`conn-close\=' is in `sv-format-align\=', so this is how to ask for it one
instantiation at a time.  Add the symbol to that list to have
`sv-format-buffer\=' keep it that way."
  (interactive)
  (let* ((context (or (sv-kit--instance-context)
                      (user-error "Point is not on a module instantiation")))
         (open (plist-get context :open))
         (close (or (plist-get context :close)
                    (user-error "The port list of `%s\=' is never closed"
                                (plist-get context :instance))))
         (sv-format-align (append sv-format-align '(conn-paren conn-close))))
    (save-excursion
      (let ((start (progn (goto-char (sv-kit--instance-start open))
                          (line-beginning-position))))
        (goto-char close)
        (sv-format-region start (line-end-position))))
    (message "%s: lined up %d connection(s)"
             (plist-get context :instance)
             (length (plist-get context :connected)))))

;;;###autoload
(defun sv-kit--connection-block-start (position limit)
  "Return the line a connection at POSITION starts on, comments included.
A comment above a connection describes it, so it belongs to it and a new
connection must not be put between the two.  LIMIT bounds the search."
  (save-excursion
    (goto-char position)
    (beginning-of-line)
    (while (and (> (point) limit)
                (save-excursion
                  (forward-line -1)
                  (and (>= (point) limit)
                       (looking-at-p "[ \t]*\\(//\\|/\\*\\)"))))
      (forward-line -1))
    (max (point) limit)))

(defun sv-kit--connection-markers (open close)
  "Return a record of every connection between OPEN and CLOSE.
Each is (PORT-NAME BLOCK-START EXPRESSION-END LINE-END): where to put a
connection that belongs before this one, where a comma for this one
belongs, and where to put one that belongs after it -- past a comment at
the end of the line, which a comma must stay in front of and a new line
must come after.

They are markers and not positions because inserting one connection
moves everything below it."
  (save-excursion
    (goto-char (1+ open))
    (let ((found '()))
      (while (re-search-forward "\\.\\([A-Za-z_][A-Za-z0-9_$]*\\)[ \t\n]*(?"
                                close t)
        ;; Everything about the match is read before anything moves point:
        ;; `syntax-ppss' moves it, and the rest of this is relative to the
        ;; match rather than to wherever the search left off.
        (let* ((name (match-string-no-properties 1))
               (beg (match-beginning 0))
               (end (match-end 0))
               (name-end (match-end 1))
               (parenthesised (eq (char-before end) ?\())
               (state (save-excursion (syntax-ppss beg)))
               (expression-end nil))
          (goto-char end)
          (cond
           ;; A `.' inside a comment or a string names no port.
           ((or (nth 3 state) (nth 4 state)) nil)
           (parenthesised
            ;; Step over the whole expression, so that the `.' of a struct
            ;; member inside it is not read as another connection.
            (goto-char (1- end))
            (condition-case nil
                (progn (forward-sexp) (setq expression-end (point)))
              (error (goto-char close))))
           ;; `.name' on its own is an implicit connection.
           (t (setq expression-end name-end)))
          (when expression-end
            (push (list name
                        (copy-marker (sv-kit--connection-block-start
                                      beg (1+ open)))
                        (copy-marker expression-end)
                        (copy-marker (save-excursion
                                       (goto-char expression-end)
                                       (min close (line-end-position)))))
                  found))))
      (nreverse found))))

(defun sv-kit--connection-before (port ports connections)
  "Return the record of the first of PORTS declared after PORT that CONNECTIONS has.
A connection for PORT belongs in front of that one."
  (let ((rest ports))
    (while (and rest (not (eq (car rest) port)))
      (setq rest (cdr rest)))
    (let ((after nil))
      (dolist (candidate (cdr rest))
        (unless after
          (setq after (assoc (plist-get candidate :name) connections))))
      after)))

(defun sv-kit--last-connection (connections)
  "Return the record of CONNECTIONS that stands last in the buffer.
The end of the list is where it is, not where declaration order would
put it: the connections already written are not moved."
  (let ((last nil))
    (dolist (record connections)
      (when (or (null last)
                (> (marker-position (nth 2 record))
                   (marker-position (nth 2 last))))
        (setq last record)))
    last))

;;;###autoload
(defun sv-kit-update-instance ()
  "Add the ports the instantiation at point leaves out.
The module is looked up in the project and each missing connection is
written as `.port (port)\=' **where the module declares it**: after the
last port declared before it that is already connected.  The
connections already there are not moved, so a list written in
declaration order stays in it, and a comment above a connection stays
above that connection.

Any connection naming a port the module does not have is reported."
  (interactive)
  (let* ((context (or (sv-kit--instance-context)
                      (user-error "Point is not on a module instantiation")))
         (module (plist-get context :module))
         (unit (or (sv-index-unit module)
                   (user-error "No module named `%s\=' in this project" module)))
         (ports (plist-get unit :ports))
         (connected (plist-get context :connected))
         (missing (cl-remove-if (lambda (port)
                                  (member (plist-get port :name) connected))
                                ports))
         (unknown (cl-remove-if (lambda (name)
                                  (cl-find name ports
                                           :key (lambda (port) (plist-get port :name))
                                           :test #'equal))
                                connected))
         (open (plist-get context :open)))
    (if (null missing)
        (message "%s: every port of `%s' is connected%s"
                 (plist-get context :instance) module
                 (if unknown (format "; unknown: %s" (string-join unknown ", ")) ""))
      (save-excursion
        (goto-char open)
        (forward-sexp)
        (let* ((close (1- (point)))
               (connections (sv-kit--connection-markers open close))
               (appended nil))
          (if (null connections)
              ;; An empty list is ours to write whole.
              (progn
                (goto-char close)
                (skip-chars-backward " \t\n")
                (insert (mapconcat (lambda (port)
                                     (format "\n.%s (%s)"
                                             (plist-get port :name)
                                             (plist-get port :name)))
                                   missing ",")))
            ;; Backwards, so that several ports sharing one neighbour still
            ;; come out in the order the module declares them.
            (dolist (port (reverse missing))
              (let* ((name (plist-get port :name))
                     (before (sv-kit--connection-before port ports connections)))
                (if before
                    (progn (goto-char (nth 1 before))
                           (insert (format ".%s (%s),\n" name name)))
                  ;; Nothing declared after it is connected, so it belongs
                  ;; at the end of the list as the list stands.
                  ;; Working backwards, the first one appended is the one
                  ;; that ends the list, and only it needs no comma.
                  (goto-char (nth 3 (sv-kit--last-connection connections)))
                  (insert (format "\n.%s (%s)%s" name name
                                  (if appended "," "")))
                  (setq appended t))))
            ;; What used to end the list now needs a comma, and it goes in
            ;; front of a comment at the end of that line rather than after.
            (when appended
              (goto-char (nth 2 (sv-kit--last-connection connections)))
              (unless (eq (char-after) ?,)
                (insert ","))))
          (dolist (record connections)
            (dolist (marker (cdr record)) (set-marker marker nil))))
        (goto-char open)
        (let ((start (line-beginning-position)))
          (forward-sexp)
          (sv-format-region start (line-end-position))))
      (message "%s: added %d port(s)%s"
               (plist-get context :instance) (length missing)
               (if unknown (format "; unknown: %s" (string-join unknown ", ")) "")))))

(defcustom sv-kit-reset-value "'0"
  "What `sv-kit-reset-missing-signals\=' resets a signal to.
The default carries no width, so it goes on being right when the width
of a signal changes."
  :type 'string
  :group 'sv-kit)

(defun sv-kit--sensitivity-edges (tokens)
  "Return the edges a sensitivity list of TOKENS triggers on.
Each is a cons of the edge keyword and the signal it qualifies, in the
order written, so the clock comes first and a reset after it."
  (let ((edges '())
        (rest tokens))
    (while rest
      (if (and (member (sv-token-text (car rest)) '("posedge" "negedge"))
               (cdr rest))
          (progn
            (push (cons (sv-token-text (car rest))
                        (sv-token-text (cadr rest)))
                  edges)
            (setq rest (cddr rest)))
        (setq rest (cdr rest))))
    (nreverse edges)))

(defun sv-kit--reset-branches (node reset edge)
  "Split if-NODE into the branch RESET of EDGE polarity asserts, and the other.
The value is a cons of the two, or nil when NODE does not test RESET or
has only one branch.  An active-low reset asserts while its signal reads
zero, which is what a negated condition tests; an active-high one is the
other way round."
  (let* ((texts (mapcar #'sv-token-text (plist-get node :cond)))
         (position (cl-position reset texts :test #'equal))
         (negated (and position (> position 0)
                       (member (nth (1- position) texts) '("!" "~"))
                       t))
         (then (plist-get node :then))
         (else (plist-get node :else)))
    (when (and position then else)
      (if (eq negated (equal edge "negedge"))
          (cons then else)
        (cons else then)))))

(defun sv-kit--reset-split (block)
  "Return the reset and running branches of always_ff BLOCK.
Nil when its sensitivity list names no reset, or when nothing in it
tests that reset with a branch either way."
  (let ((edges (sv-kit--sensitivity-edges (plist-get block :sensitivity)))
        (body (plist-get block :body))
        (split nil))
    (when (cdr edges)
      ;; The clock is written first; any edge after it is a reset.
      (dolist (edge (cdr edges))
        (unless split
          (dolist (node (if (eq (plist-get body :type) 'if)
                            (list body)
                          (plist-get body :stmts)))
            (when (and (not split) (eq (plist-get node :type) 'if))
              (setq split (sv-kit--reset-branches node (cdr edge) (car edge))))))))
    split))

;;;###autoload
(defun sv-kit-reset-missing-signals ()
  "Reset the signals an `always_ff\=' assigns but its reset branch leaves out.
Every `always_ff\=' of the design unit at point is read.  The reset is the
edge-triggered signal its sensitivity list names after the clock, so an
asynchronous reset is what this recognises; a block without one is
counted as skipped and left alone, as is one whose reset branch is a
bare statement rather than a `begin ... end\=' there is room to add to.

Each missing signal gains a `<= \=`sv-kit-reset-value\='\=' at the end of the
reset branch, in the order the block assigns them."
  (interactive)
  (when (sv-index-buffer-large-p)
    (user-error "%s is larger than `sv-index-max-file-size'; it is not parsed"
                (buffer-name)))
  (let* ((tree (car (sv-index-buffer)))
         (significant (plist-get tree :significant))
         (unit (or (sv-ide--enclosing-unit)
                   (car (plist-get tree :units))
                   (user-error "No design unit in this buffer")))
         (edits '())
         (skipped 0)
         (added 0))
    (dolist (block (sv-parse-collect unit 'always))
      (when (eq (plist-get block :kind) 'always_ff)
        (let ((split (sv-kit--reset-split block)))
          (cond
           ((null split) (setq skipped (1+ skipped)))
           ((not (eq (plist-get (car split) :type) 'block))
            (setq skipped (1+ skipped)))
           (t
            (let* ((reset (car split))
                   (running (cdr split))
                   (held (sv-parse-assigned-names reset))
                   ;; `sv-parse-assigned-names\=' hands them back innermost
                   ;; first; the reset block reads better in source order.
                   (missing (nreverse
                             (cl-remove-if (lambda (name) (member name held))
                                           (sv-parse-assigned-names running)))))
              (when missing
                (setq added (+ added (length missing)))
                (push (list (sv-token-start
                             (aref significant (1- (plist-get reset :end))))
                            (sv-token-start
                             (aref significant (plist-get block :beg)))
                            (sv-token-end
                             (aref significant (1- (plist-get block :end))))
                            missing)
                      edits))))))))
    (if (null edits)
        (message "%s: every always_ff signal is reset%s"
                 (plist-get unit :name)
                 (if (> skipped 0)
                     (format "; %d block(s) have no asynchronous reset" skipped)
                   ""))
      (save-excursion
        ;; Bottom up, so that an edit never moves the one above it.
        (dolist (edit (sort edits (lambda (a b) (> (car a) (car b)))))
          (let ((at (nth 0 edit))
                (from (nth 1 edit))
                (stop (copy-marker (nth 2 edit)))
                (names (nth 3 edit)))
            (goto-char at)
            (dolist (name names)
              (insert (format "%s <= %s;\n" name sv-kit-reset-value)))
            ;; The `end\=' took the indentation that now belongs to the first
            ;; line inserted, so the whole block is laid out again.
            (goto-char from)
            (sv-format-region (line-beginning-position) (marker-position stop))
            (set-marker stop nil))))
      (message "Reset %d signal(s)%s" added
               (if (> skipped 0)
                   (format "; skipped %d block(s) with no asynchronous reset"
                           skipped)
                 "")))))

;;;###autoload
(defun sv-kit-declare-missing-signals ()
  "Declare the signals this module assigns to but never declares.
A `logic\=' declaration is inserted for each, just after the declarations
already there, which is what you want after sketching some logic and
before the linter complains.

A buffer larger than `sv-index-max-file-size\=' is not parsed at all, so
there is nothing to read the declarations out of; that is reported as
itself rather than as a buffer holding no design unit."
  (interactive)
  (when (sv-index-buffer-large-p)
    (user-error "%s is larger than `sv-index-max-file-size'; it is not parsed"
                (buffer-name)))
  (let* ((tree (car (sv-index-buffer)))
         (unit (or (sv-ide--enclosing-unit)
                   (car (plist-get tree :units))
                   (user-error "No design unit in this buffer")))
         (declared (sv-parse-declared-names unit))
         (missing (cl-remove-if (lambda (name) (member name declared))
                                (sv-parse-assigned-names unit))))
    (if (null missing)
        (message "Every assigned signal of `%s' is declared" (plist-get unit :name))
      (save-excursion
        (goto-char (sv-kit--declaration-point unit tree))
        (dolist (name (sort missing #'string<))
          (insert (format "logic %s;\n" name)))
        (let ((end (point)))
          (sv-format-region (line-beginning-position
                             (- (length missing)))
                            end)))
      (message "Declared %d signal(s): %s"
               (length missing) (string-join (sort missing #'string<) ", ")))))

(defun sv-kit--declaration-point (unit tree)
  "Return where a new declaration belongs inside UNIT of TREE."
  (let ((line (plist-get unit :line)))
    (dolist (item (plist-get unit :items))
      (when (memq (plist-get item :type) '(decl param genvar typedef import))
        (setq line (max line (plist-get item :line)))))
    (ignore tree)
    (save-excursion
      (goto-char (point-min))
      (forward-line line)
      (line-beginning-position))))

;;;; Minor mode

(defvar sv-kit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-f") #'sv-format-buffer)
    (define-key map (kbd "C-c C-r") #'sv-format-region)
    (define-key map (kbd "C-c C-l") #'sv-kit-lint)
    (define-key map (kbd "C-c C-i") #'sv-kit-insert-instance)
    (define-key map (kbd "C-c C-p") #'sv-kit-update-instance)
    (define-key map (kbd "C-c C-d") #'sv-kit-declare-missing-signals)
    (define-key map (kbd "C-c C-u") #'sv-kit-goto-unit)
    (define-key map (kbd "C-c C-h") #'sv-hierarchy)
    (define-key map (kbd "C-c C-n") #'sv-kit-rename)
    (define-key map (kbd "C-c C-a") #'sv-kit-align-instance-ports)
    (define-key map (kbd "C-c C-s") #'sv-kit-reset-missing-signals)
    map)
  "Keymap of `sv-kit-mode'.")

(defun sv-kit--maybe-format ()
  "Format the buffer when `sv-kit-format-on-save' asks for it."
  (when sv-kit-format-on-save
    (sv-format-buffer))
  nil)

;;;###autoload
(define-minor-mode sv-kit-mode
  "Parser-backed linting, formatting and navigation for SystemVerilog.

\\{sv-kit-mode-map}"
  :lighter " SV"
  :keymap sv-kit-mode-map
  :group 'sv-kit
  (if sv-kit-mode
      (progn
        ;; Indenting a line lexes the buffer up to it, which a buffer
        ;; over `sv-index-max-file-size' cannot afford on every TAB.
        (when (and sv-kit-use-indent-function
                   (not (sv-index-buffer-large-p)))
          (setq-local indent-line-function #'sv-format-indent-line)
          ;; `sv-format-buffer' only ever emits spaces and the linter
          ;; reports tabs, so the indent command must not insert them.
          (setq-local indent-tabs-mode nil))
        (setq-local imenu-create-index-function #'sv-kit-imenu-index)
        (add-hook 'flymake-diagnostic-functions #'sv-kit-flymake-backend nil t)
        (sv-ide-setup)
        (add-hook 'before-save-hook #'sv-kit--maybe-format nil t)
        (when (bound-and-true-p flymake-mode) (flymake-start)))
    (kill-local-variable 'indent-line-function)
    (kill-local-variable 'indent-tabs-mode)
    (kill-local-variable 'imenu-create-index-function)
    (remove-hook 'flymake-diagnostic-functions #'sv-kit-flymake-backend t)
    (sv-ide-teardown)
    (remove-hook 'before-save-hook #'sv-kit--maybe-format t)))

;;;###autoload
(define-minor-mode sv-kit-format-on-save-mode
  "Format SystemVerilog buffers with `sv-format-buffer' before saving."
  :lighter ""
  :group 'sv-kit
  (setq-local sv-kit-format-on-save sv-kit-format-on-save-mode))


;;;; Batch entry point

(defun sv-kit--batch-fail (message &rest arguments)
  "Print MESSAGE formatted with ARGUMENTS on stderr and exit with status 2."
  (princ (apply #'format (concat message "\n") arguments) #'external-debugging-output)
  (kill-emacs 2))

(defconst sv-kit--batch-usage
  "Usage: sv-kit <command> [options] FILE...

Commands:
  lint      report problems found in FILE...
  format    reformat FILE...
  parse     print a summary of the design units in FILE...

Options:
  --write            rewrite the files in place (format)
  --check            exit non-zero if a file is not formatted (format)
  --diff             print a unified diff instead of the result (format)
  --strict           exit non-zero on any finding, not just errors (lint)
  --enable=RULE      turn a rule on, repeatable (lint)
  --disable=RULE     turn a rule off, repeatable (lint)
  --max-line=N       column limit for line-too-long (lint)
  --indent=N         columns per indentation level (format)
  --no-align         do not align columns (format)
  --list-rules       print every rule with its default severity
  --help             print this message
"
  "Help text of the batch interface.")

(defun sv-kit--batch-option (argument)
  "Split ARGUMENT into its option name and value."
  (if (string-match "\\`--\\([^=]+\\)=\\(.*\\)\\'" argument)
      (cons (match-string 1 argument) (match-string 2 argument))
    (cons (string-remove-prefix "--" argument) nil)))

;;;###autoload
(defun sv-kit-batch ()
  "Run sv-kit from the command line.
Reads the sub-command, the options and the file names from `argv'."
  (let ((arguments (prog1 (or argv '()) (setq argv nil)))
        (command nil) (files '()) (write nil) (check nil) (diff nil)
        (strict nil))
    (when (or (null arguments) (member (car arguments) '("--help" "-h" "help")))
      (princ sv-kit--batch-usage)
      (kill-emacs 0))
    (setq command (pop arguments))
    (dolist (argument arguments)
      (if (not (string-prefix-p "--" argument))
          (push argument files)
        (let* ((option (sv-kit--batch-option argument))
               (name (car option))
               (value (cdr option)))
          (pcase name
            ("write" (setq write t))
            ("check" (setq check t))
            ("diff" (setq diff t))
            ("strict" (setq strict t))
            ("no-align" (setq sv-format-align '()))
            ("enable" (setq sv-lint-disabled-rules
                            (remq (intern value) sv-lint-disabled-rules)))
            ("disable" (push (intern value) sv-lint-disabled-rules))
            ("max-line" (setq sv-lint-max-line-length (string-to-number value)))
            ("indent" (setq sv-format-indent-offset (string-to-number value)))
            ("list-rules"
             (dolist (rule sv-lint-rule-alist)
               (princ (format "%-28s %-8s %s\n" (nth 0 rule) (nth 1 rule)
                              (nth 2 rule))))
             (kill-emacs 0))
            ("help" (princ sv-kit--batch-usage) (kill-emacs 0))
            (_ (sv-kit--batch-fail "sv-kit: unknown option %s" argument))))))
    (setq files (nreverse files))
    (unless files (sv-kit--batch-fail "sv-kit: no input files"))
    (dolist (file files)
      (unless (file-readable-p file)
        (sv-kit--batch-fail "sv-kit: cannot read %s" file)))
    (pcase command
      ("lint" (sv-kit--batch-lint files strict))
      ("format" (sv-kit--batch-format files write check diff))
      ("parse" (sv-kit--batch-parse files))
      (_ (sv-kit--batch-fail "sv-kit: unknown command %s" command)))))

(defun sv-kit--batch-lint (files strict)
  "Lint FILES, exiting non-zero on an error or, when STRICT, any finding."
  (let ((table (sv-lint-build-module-table files))
        (errors 0) (total 0))
    (dolist (file files)
      (dolist (diagnostic (sv-lint-file file table))
        (setq total (1+ total))
        (when (eq (sv-diagnostic-severity diagnostic) 'error)
          (setq errors (1+ errors)))
        (princ (concat (sv-diagnostic-format diagnostic) "\n"))))
    (princ (format "%d finding(s) in %d file(s), %d error(s)\n"
                   total (length files) errors))
    (kill-emacs (if (or (> errors 0) (and strict (> total 0))) 1 0))))

(defun sv-kit--batch-format (files write check diff)
  "Format FILES, honouring the WRITE, CHECK and DIFF flags."
  (let ((changed 0))
    (dolist (file files)
      (let* ((original (with-temp-buffer
                         (insert-file-contents file)
                         (buffer-substring-no-properties (point-min) (point-max))))
             (formatted (sv-format-text original)))
        (cond
         ((equal original formatted) nil)
         (t
          (setq changed (1+ changed))
          (cond
           (check (princ (format "%s: needs formatting\n" file)))
           (write
            (with-temp-file file (insert formatted))
            (princ (format "%s: formatted\n" file)))
           (diff
            ;; `call-process' can only write into a buffer, and in batch mode
            ;; that buffer is not standard output; collect it and print it.
            (let ((temporary (make-temp-file "sv-kit" nil ".sv" formatted)))
              (unwind-protect
                  (princ (with-temp-buffer
                           (call-process "diff" nil t nil "-u" file temporary)
                           (buffer-string)))
                (delete-file temporary))))
           (t (princ formatted)))))))
    (when (or check write)
      (princ (format "%d of %d file(s) %s\n" changed (length files)
                     (if write "formatted" "need formatting"))))
    (kill-emacs (if (and check (> changed 0)) 1 0))))

(defun sv-kit--batch-parse (files)
  "Print a summary of the design units found in FILES."
  (dolist (file files)
    (let ((tree (sv-parse-file file)))
      (princ (format "%s\n" file))
      (dolist (unit (plist-get tree :units))
        (princ (format "  %s %s  (%d parameter(s), %d port(s), %d item(s))\n"
                       (plist-get unit :type)
                       (or (plist-get unit :name) "?")
                       (length (plist-get unit :params))
                       (length (plist-get unit :ports))
                       (length (plist-get unit :items))))
        (dolist (port (plist-get unit :ports))
          (princ (format "    %-6s %-24s %s\n"
                         (or (plist-get port :dir) "")
                         (string-trim
                          (concat (or (plist-get port :datatype) "") " "
                                  (sv-parse-token-string (plist-get port :packed))))
                         (plist-get port :name)))))))
  (kill-emacs 0))

(provide 'sv-kit)

;;; sv-kit.el ends here
