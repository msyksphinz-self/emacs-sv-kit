;;; sv-format.el --- Formatter for SystemVerilog -*- lexical-binding: t; -*-

;; Author: SCARIV project
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; Re-indents and tidies SystemVerilog sources.  The formatter deliberately
;; never joins or splits lines: it recomputes the indentation of each line
;; from the token stream, collapses runs of spaces, drops trailing
;; whitespace, and then re-aligns the columns that RTL authors care about --
;; declaration names, assignment operators, instance port connections and
;; trailing comments.  Line breaks stay where the author put them, so the
;; diff of a first run stays readable and the result is stable: formatting an
;; already-formatted file is a no-op.
;;
;; `sv-format-indent-line' is suitable as an `indent-line-function', which
;; makes TAB and `indent-region' work inside any major mode for Verilog.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'sv-lexer)
(require 'sv-parser)

(defgroup sv-format nil
  "Formatting for SystemVerilog sources."
  :group 'tools
  :prefix "sv-format-")

(defcustom sv-format-indent-offset 2
  "Number of columns each level of nesting adds."
  :type 'integer
  :group 'sv-format)

(defcustom sv-format-continuation-offset 4
  "Extra columns added to a line that continues an unfinished expression."
  :type 'integer
  :group 'sv-format)

(defcustom sv-format-align-assign-continuation t
  "When non-nil, line a continued assignment up under its right-hand side.

    assign o = sel ? a :
               b;

Only a line that continues the assignment at its own bracket depth moves;
one inside parentheses keeps the indentation those parentheses give it,
and a right-hand side that starts on a line of its own keeps the plain
`sv-format-continuation-offset'."
  :type 'boolean
  :group 'sv-format)

(defcustom sv-format-indent-unit-body t
  "When non-nil, indent the body of a module, interface or package.
Set it to nil to keep design-unit bodies flush with their header, the
style used by some Verilog code bases."
  :type 'boolean
  :group 'sv-format)

(defcustom sv-format-directive-column 'zero
  "Where to put a line that starts with a preprocessor directive.
`zero' puts `\\=`ifdef\\=' and friends in column 0, `code' indents them
like ordinary statements."
  :type '(choice (const zero) (const code))
  :group 'sv-format)

(defcustom sv-format-align
  '(decl-type decl-range decl-name case-colon assign-op conn-paren comment)
  "Which columns to align across consecutive similar lines.
`decl-type' lines up the data type of ports after their direction,
`decl-range' lines up the bounds of their packed dimension, so that

    logic [ 6: 0] w_a;
    logic [31: 0] w_b;

`decl-name' lines up declared names after their data type, `case-colon'
lines up the colon of case arms, `assign-op' lines up `=' and `<=',
`conn-paren' lines up the opening parenthesis of instance port
connections, `conn-close' lines up the one that closes them, and
`comment' lines up trailing comments.

`conn-close' is the one family not on by default: it pads inside the
parentheses, which not every code base wants.  `sv-kit-align-instance-
ports' turns it on for a single instantiation."
  :type '(set (const decl-type) (const decl-range) (const decl-name)
              (const case-colon) (const assign-op) (const conn-paren)
              (const conn-close) (const comment))
  :group 'sv-format)

(defcustom sv-format-align-max-spread 40
  "Widest column spread an alignment group may have.
A group whose anchors are further apart than this is left alone, so one
very long line cannot push a whole block to the right."
  :type 'integer
  :group 'sv-format)

(defconst sv-format--preprocessor-directives
  '("`ifdef" "`ifndef" "`else" "`elsif" "`endif" "`define" "`undef"
    "`include" "`timescale" "`default_nettype" "`line" "`resetall"
    "`celldefine" "`endcelldefine" "`unconnected_drive" "`nounconnected_drive"
    "`pragma" "`begin_keywords" "`end_keywords")
  "Directives that conventionally sit in column 0.")

(defconst sv-format--closer-alist
  '(("end" . begin) ("endcase" . case)
    ("join" . fork) ("join_any" . fork) ("join_none" . fork)
    (")" . paren) ("]" . bracket) ("}" . brace)
    ("endmodule" . unit) ("endinterface" . unit) ("endpackage" . unit)
    ("endprogram" . unit) ("endclass" . unit) ("endfunction" . unit)
    ("endtask" . unit) ("endgenerate" . unit) ("endgroup" . unit)
    ("endproperty" . unit) ("endsequence" . unit) ("endclocking" . unit)
    ("endspecify" . unit) ("endtable" . unit))
  "Token spellings that close a frame, and the frame kind they close.")

(defconst sv-format--unit-openers
  '("module" "macromodule" "interface" "package" "program" "class" "generate"
    "function" "task" "covergroup" "property" "sequence" "clocking" "specify"
    "table")
  "Token spellings that open a design-unit-like frame.")

(defconst sv-format--body-units
  '("module" "macromodule" "interface" "package" "program" "class" "generate")
  "Design units whose body indentation `sv-format-indent-unit-body' governs.")

(defconst sv-format--dangling-keywords
  '("if" "for" "while" "foreach" "repeat" "forever" "do" "else"
    "always" "always_comb" "always_ff" "always_latch" "initial" "final")
  "Keywords followed by a sub-statement that gains one indentation level.")

(defconst sv-format--assignment-operators
  '("=" "<=" "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "**="
    "<<=" ">>=" "<<<=" ">>>=")
  "Operators whose right-hand side a continuation line lines up under.")

(defconst sv-format--no-continuation-operators
  '("." "::" "@" "#" "'" "'{" ":" "++" "--")
  "Operators that do not make the next line a continuation.")


;;;; Indentation engine

;; Each open construct becomes a frame carrying two columns: `:open', the
;; indentation of the line its opening token appeared on, and `:indent', the
;; indentation its contents get.  A closing token therefore lands back on the
;; column of the line that opened it, whatever happened in between, and a
;; line inside a construct simply takes the `:indent' of the innermost frame.

(defsubst sv-format--kind (frame) (plist-get frame :kind))

(defun sv-format--frame (kind open &optional indented)
  "Return a frame of KIND opened on a line indented to OPEN.
Its contents are indented one step further unless INDENTED is `same'."
  (list :kind kind :open open
        :indent (if (eq indented 'same) open (+ open sv-format-indent-offset))))

(defun sv-format--pop-danglings (stack)
  "Return STACK with every dangling frame on top removed."
  (while (and stack (eq (sv-format--kind (car stack)) 'dangling))
    (setq stack (cdr stack)))
  stack)

(defun sv-format--pop-for (stack text)
  "Close whatever frame TEXT terminates inside STACK.
Return a cons of the remaining stack and the column the closing token
belongs on, or nil when TEXT closes nothing."
  (let ((kind (cdr (assoc text sv-format--closer-alist))))
    (cond
     ((equal text "else")
      (let ((probe stack) (column nil))
        (while (and probe (eq (sv-format--kind (car probe)) 'dangling))
          (setq column (plist-get (car probe) :open))
          (setq probe (cdr probe)))
        (cons probe column)))
     (kind
      (let ((probe (sv-format--pop-danglings stack)))
        ;; Find the frame this token closes.  An unbalanced source must not
        ;; be allowed to unwind frames that are still open around it.
        (let ((search probe))
          (while (and search (not (eq (sv-format--kind (car search)) kind)))
            (setq search (cdr search)))
          (if search
              (cons (cdr search) (plist-get (car search) :open))
            (cons stack nil)))))
     (t (cons stack nil)))))

(defun sv-format--push-for (stack text recent column)
  "Return STACK after TEXT, seen on a line indented to COLUMN, opened a frame.
RECENT holds the spellings of the tokens just seen, most recent first."
  (cond
   ((equal text "(") (cons (sv-format--frame 'paren column) stack))
   ((equal text "[") (cons (sv-format--frame 'bracket column) stack))
   ((equal text "{") (cons (sv-format--frame 'brace column) stack))
   ((equal text "begin")
    (let* ((below (sv-format--pop-danglings stack))
           ;; A `begin' takes over the level its dangling statement had.
           ;; The frames just popped are the dangling ones; the deepest of
           ;; them sits at index (- (length stack) (length below) 1), which
           ;; `last' reaches with (1+ (length below)) elements.
           (open (if (eq below stack)
                     column
                   (plist-get (car (last stack (1+ (length below))))
                              :open))))
      (cons (sv-format--frame 'begin (min column (or open column))) below)))
   ((member text '("case" "casex" "casez" "randcase"))
    (cons (sv-format--frame 'case column) stack))
   ((equal text "fork") (cons (sv-format--frame 'fork column) stack))
   ((member text sv-format--unit-openers)
    (cond
     ;; A prototype or an imported subprogram has no body to indent.
     ((and (member text '("function" "task"))
           (cl-intersection recent '("extern" "pure" "import") :test #'equal))
      stack)
     ;; `assert property (...)' is an assertion, not a declaration.
     ((and (member text '("property" "sequence"))
           (member (car recent) '("assert" "assume" "cover" "restrict" "expect")))
      stack)
     (t (cons (sv-format--frame
               'unit column
               (and (member text sv-format--body-units)
                    (not sv-format-indent-unit-body)
                    'same))
              stack))))
   (t stack)))

(defun sv-format--continuation-p (stack text previous)
  "Return non-nil when a line starting with TEXT continues a previous line.
STACK is the frame stack and PREVIOUS the last significant token."
  (and previous
       (not (assoc text sv-format--closer-alist))
       (not (member text sv-format--preprocessor-directives))
       (let ((previous-text (sv-token-text previous)))
         (or (and (eq (sv-token-type previous) 'operator)
                  (not (member previous-text sv-format--no-continuation-operators)))
             (and (equal previous-text ",")
                  (not (memq (sv-format--kind (car stack))
                             '(paren bracket brace))))))))

(defun sv-format--comment-positions (tokens)
  "Return a hash mapping a count of significant TOKENS to comment-only lines.
The key is how many significant tokens precede the comment, which is what
`sv-format--indent-table' needs to know which block the comment sits in."
  (let ((code-lines (make-hash-table :test #'eq))
        (positions (make-hash-table :test #'eq))
        (seen 0))
    (dolist (tok tokens)
      (unless (sv-token-trivia-p tok)
        (puthash (sv-token-line tok) t code-lines)))
    (dolist (tok tokens)
      (cond
       ((not (sv-token-trivia-p tok)) (setq seen (1+ seen)))
       ((and (memq (sv-token-type tok) '(comment attribute))
             (not (gethash (sv-token-line tok) code-lines)))
        (cl-pushnew (sv-token-line tok) (gethash seen positions)))))
    positions))

(defun sv-format--indent-table (tokens)
  "Return a hash mapping each line of TOKENS to the column it should start at."
  (let* ((significant (vconcat (cl-remove-if #'sv-token-trivia-p tokens)))
         (count (length significant))
         (indents (make-hash-table :test #'eq))
         (stack '())
         ;; Columns of the `if\=' statements still waiting for an `else\='.
         (open-ifs '())
         (pending nil)
         (previous nil)
         (recent '())
         (column 0)
         (current-line -1)
         (comment-positions (sv-format--comment-positions tokens))
         (comment-blocks (make-hash-table :test #'eq)))
    ;; A comment before the first token of all is at the outermost level.
    (dolist (comment (gethash 0 comment-positions))
      (puthash comment 0 comment-blocks))
    (dotimes (index count)
      (let* ((tok (aref significant index))
             (text (sv-token-text tok))
             (line (sv-token-line tok))
             (next (and (< (1+ index) count)
                        (sv-token-text (aref significant (1+ index)))))
             (else-column nil)
             (closed nil))
        ;; An `else\=' whose `if\=' we remember keeps the frames around it: the
        ;; whole conditional is still one statement of its enclosing block.
        (unless (and (equal text "else") open-ifs)
          (setq closed (sv-format--pop-for stack text))
          (setq stack (car closed)))
        ;; A statement hanging off `if\=', `for\=' or `always\=' gains a level as
        ;; soon as it actually starts.
        (when pending
          (cond
           ((equal text "begin") (setq pending nil))
           ((> (length stack) (plist-get pending :depth)) nil)
           ((member text '("(" "[" "@" "#" ")" "]")) nil)
           (t (setq stack (cons (sv-format--frame
                                 'dangling (plist-get pending :column))
                                stack))
              (setq pending nil))))
        (when (and (equal text "else") open-ifs)
          (setq else-column (car (pop open-ifs))))
        (unless (eq line current-line)
          (setq column
                (cond
                 ((and (eq sv-format-directive-column 'zero)
                       (member text sv-format--preprocessor-directives))
                  0)
                 (else-column else-column)
                 (t (+ (or (cdr closed)
                           (if stack (plist-get (car stack) :indent) 0))
                       (if (sv-format--continuation-p stack text previous)
                           sv-format-continuation-offset
                         0)))))
          (puthash line column indents)
          (setq current-line line))
        (when (equal text "if")
          (push (cons column (length stack)) open-ifs))
        (setq stack (sv-format--push-for stack text recent column))
        (when (member text sv-format--dangling-keywords)
          (setq pending (list :column column :depth (length stack))))
        (cond
         ((equal text ";") (setq stack (sv-format--pop-danglings stack)))
         ((and (equal text ":") (eq (sv-format--kind (car stack)) 'case))
          (setq stack (cons (sv-format--frame 'dangling column) stack))))
        ;; A conditional that no `else\=' follows is finished; forget it, so a
        ;; later `else\=' cannot pair with it.
        (when (and (or (equal text ";")
                       ;; A statement ends; a closing bracket does not.
                       (memq (cdr (assoc text sv-format--closer-alist))
                             '(begin case fork unit)))
                   (not (equal next "else")))
          (let ((depth (length stack)))
            (while (and open-ifs (>= (cdar open-ifs) depth))
              (pop open-ifs))))
        (setq previous tok)
        (setq recent (cons text (cl-subseq recent 0 (min 3 (length recent)))))
        ;; Any comment standing between this token and the next sits in
        ;; whichever block is open right here.
        (dolist (comment (gethash (1+ index) comment-positions))
          (puthash comment (if stack (plist-get (car stack) :indent) 0)
                   comment-blocks))))
    (sv-format--fill-comment-indents tokens indents comment-blocks)
    indents))

(defun sv-format--fill-comment-indents (tokens indents comment-blocks)
  "Give every comment-only line of TOKENS an entry in INDENTS.
COMMENT-BLOCKS holds the indentation of the block each comment sits in,
and a comment takes that, or the code below it where that goes deeper --
which is how a comment introducing a block joins the block it describes.

The code *above* deliberately has no say: the line above may be the tail
of a multi-line statement, and the column a continuation was given is
not a level anything can be nested at."
  (let ((code-lines (sort (hash-table-keys indents) #'<))
        (comment-lines '()))
    (dolist (tok tokens)
      (when (and (memq (sv-token-type tok) '(comment attribute))
                 (not (gethash (sv-token-line tok) indents)))
        (cl-pushnew (sv-token-line tok) comment-lines)))
    (dolist (line (nreverse comment-lines))
      (let ((after nil))
        (dolist (code code-lines)
          (when (and (> code line) (null after))
            (setq after (gethash code indents))))
        (puthash line (max (gethash line comment-blocks 0) (or after 0))
                 indents)))))


;;;; Rendering

(defun sv-format--separator (text previous-text had-space)
  "Return the spacing to put before TEXT, which follows PREVIOUS-TEXT.
HAD-SPACE says whether the source had whitespace between the two."
  (cond
   ((member text '("," ";" ")" "]")) "")
   ((member previous-text '("(" "[")) "")
   ((member previous-text '("," ";")) " ")
   (had-space " ")
   (t "")))

(defun sv-format--render (tokens indents)
  "Render TOKENS back to text, indenting each line as INDENTS says."
  (let ((lines '())
        (line (if tokens (sv-token-line (car tokens)) 1))
        (current nil)
        (previous-text nil)
        (space nil))
    (dolist (tok tokens)
      (let ((text (sv-token-text tok))
            (type (sv-token-type tok)))
        (if (eq type 'ws)
            (let ((breaks (cl-count ?\n text)))
              (if (> breaks 0)
                  (progn
                    (push (or current "") lines)
                    (dotimes (_ (1- breaks)) (push "" lines))
                    (setq line (+ line breaks) current nil space nil
                          previous-text nil))
                (setq space t)))
          (if (null current)
              (setq current (make-string (max 0 (gethash line indents 0)) ?\s))
            (setq current (concat current
                                  (sv-format--separator text previous-text space))))
          (setq current (concat current text))
          (setq space nil)
          (setq previous-text text)
          (let ((breaks (cl-count ?\n text)))
            (when (> breaks 0) (setq line (+ line breaks)))))))
    (push (or current "") lines)
    (mapconcat #'identity (nreverse lines) "\n")))


;;;; Column alignment

(defun sv-format--line-tokens (tokens)
  "Group TOKENS into an alist of (LINE . TOKENS), trivia included."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (tok tokens)
      (push tok (gethash (sv-token-line tok) table)))
    (let ((result '()))
      (maphash (lambda (line toks) (push (cons line (nreverse toks)) result)) table)
      (sort result (lambda (a b) (< (car a) (car b)))))))

(defun sv-format--direction-anchor (tokens)
  "Return the token following the direction keyword of a port declaration."
  (let ((significant (cl-remove-if #'sv-token-trivia-p tokens)))
    (when (and (cdr significant)
               (member (sv-token-text (car significant))
                       sv-parse-direction-keywords))
      (cadr significant))))

(defun sv-format--declaration-anchor (tokens)
  "Return the token that starts the declared name of declaration TOKENS."
  (let* ((significant (cl-remove-if #'sv-token-trivia-p tokens))
         (first (car significant)))
    (when (and first
               (or (member (sv-token-text first) sv-parse-direction-keywords)
                   (member (sv-token-text first) sv-lexer-data-types)
                   (member (sv-token-text first) sv-lexer-net-types)
                   ;; A user-defined type: `entry_t e;' or `pkg::entry_t e;'.
                   (and (eq (sv-token-type first) 'ident)
                        (cdr significant)
                        (or (eq (sv-token-type (cadr significant)) 'ident)
                            (equal (sv-token-text (cadr significant)) "::"))))
               ;; Not a module header, an instantiation or a statement.
               (not (sv-parse-find-top significant '("("))))
      (let* ((stop (or (sv-parse-find-top significant '("," ";"))
                       (length significant)))
             (head (cl-subseq significant 0 stop))
             (declarator (sv-parse-declarator head)))
        (when (and (plist-get declarator :name)
                   (not (eq (plist-get declarator :token) (car head))))
          (plist-get declarator :token))))))

(defun sv-format--case-item-p (significant)
  "Return non-nil when SIGNIFICANT looks like the start of a case arm."
  (let ((colon (sv-parse-find-top significant '(":"))))
    (and colon (> colon 0)
         (let ((head (cl-subseq significant 0 colon)))
           (and (null (sv-parse-find-top head '("=" "<=" "?" "(" "begin" "end")))
                (not (member (sv-token-text (car head))
                             '("begin" "end" "fork" "join" "module" "interface"
                               "package" "program" "class" "function" "task"))))))))

(defun sv-format--case-colon-anchor (tokens)
  "Return the colon token of a case arm made of TOKENS."
  (let ((significant (cl-remove-if #'sv-token-trivia-p tokens)))
    (when (sv-format--case-item-p significant)
      (nth (sv-parse-find-top significant '(":")) significant))))

(defun sv-format--assign-anchor (tokens)
  "Return the assignment operator token of statement TOKENS."
  (let* ((significant (cl-remove-if #'sv-token-trivia-p tokens))
         (first (car significant)))
    (when (and significant
               (equal (sv-token-text (car (last significant))) ";")
               (not (sv-format--case-item-p significant))
               (not (member (sv-token-text first)
                            '("for" "while" "if" "case" "casex" "casez"))))
      (let ((position (sv-parse-find-top
                       significant '("=" "<=" "+=" "-=" "|=" "&=" "^="))))
        (when position (nth position significant))))))

(defun sv-format--connection-anchor (tokens)
  "Return the opening parenthesis of a `.port (signal)' connection."
  (let* ((significant (cl-remove-if #'sv-token-trivia-p tokens))
         (first (car significant)))
    (when (and first (equal (sv-token-text first) ".")
               (cdr significant))
      (let ((position (sv-parse-find-top (cddr significant) '("("))))
        (when position (nth position (cddr significant)))))))

(defun sv-format--connection-close-anchor (tokens)
  "Return the parenthesis that closes a `.port (signal)' connection.
Nil when the connection does not close on the line it opened on, there
being no column to line up then."
  (let* ((significant (cl-remove-if #'sv-token-trivia-p tokens))
         (open (sv-format--connection-anchor tokens))
         (depth 0)
         (close nil))
    (when open
      (dolist (tok significant)
        (unless close
          (cond
           ((and (zerop depth) (not (eq tok open))) nil)
           ((equal (sv-token-text tok) "(") (setq depth (1+ depth)))
           ((equal (sv-token-text tok) ")")
            (setq depth (1- depth))
            (when (zerop depth) (setq close tok)))))))
    close))

(defun sv-format--comment-anchor (tokens)
  "Return a trailing comment token of TOKENS, when the line has code first."
  (let ((code nil) (comment nil))
    (dolist (tok tokens)
      (cond
       ((eq (sv-token-type tok) 'comment) (unless comment (setq comment (and code tok))))
       ((not (sv-token-trivia-p tok)) (setq code t))))
    comment))

(defun sv-format--anchor (kind tokens)
  "Return the token KIND wants to align on the line made of TOKENS."
  (cl-case kind
    (decl-type (sv-format--direction-anchor tokens))
    (decl-name (sv-format--declaration-anchor tokens))
    (case-colon (sv-format--case-colon-anchor tokens))
    (assign-op (sv-format--assign-anchor tokens))
    (conn-paren (sv-format--connection-anchor tokens))
    (conn-close (sv-format--connection-close-anchor tokens))
    (comment (sv-format--comment-anchor tokens))
    (t nil)))

(defun sv-format--code-lines (tokens)
  "Return a hash of the lines of TOKENS that carry something besides comments.
Every other line is blank or nothing but comment, which a column family
reads over rather than treating as the end of a group."
  (let ((code (make-hash-table :test #'eq)))
    (dolist (tok tokens)
      (unless (sv-token-trivia-p tok)
        ;; A string or a macro call can span lines; all of them carry code.
        (let ((line (sv-token-line tok))
              (breaks (cl-count ?\n (sv-token-text tok))))
          (dotimes (offset (1+ breaks))
            (puthash (+ line offset) t code)))))
    code))

(defun sv-format--align-pass (text kind)
  "Return TEXT with the KIND anchors of consecutive similar lines aligned."
  (let* ((tokens (sv-lex-string text))
         (lines (vconcat (split-string text "\n")))
         (code (sv-format--code-lines tokens))
         (groups '())
         (current '()))
    (cl-flet* ((flush ()
                 (when (> (length current) 1)
                   (push (nreverse current) groups))
                 (setq current '()))
               ;; Blank lines and comments separate lines that belong
               ;; together -- the paragraphs of a port list, say -- so only
               ;; a line carrying code ends a group.
               (broken-p (previous line)
                 (let ((between (1+ previous))
                       (broken nil))
                   (while (and (not broken) (< between line))
                     (when (gethash between code) (setq broken t))
                     (setq between (1+ between)))
                   broken)))
      (dolist (entry (sv-format--line-tokens tokens))
        (let* ((line (car entry))
               (anchor (sv-format--anchor kind (cdr entry)))
               (indent (and anchor
                            (string-match "\\`[ \t]*" (aref lines (1- line)))
                            (match-end 0))))
          (cond
           ((not (gethash line code)) nil)
           ((null anchor) (flush))
           (t
            (let ((previous (car current)))
              (when (and previous
                         (or (broken-p (nth 0 previous) line)
                             (/= (nth 2 previous) indent)))
                (flush))
              (push (list line (sv-token-col anchor) indent) current))))))
      (flush))
    (dolist (group groups)
      (let* ((columns (mapcar #'cl-second group))
             (target (apply #'max columns)))
        (when (<= (- target (apply #'min columns)) sv-format-align-max-spread)
          (dolist (entry group)
            (let* ((line (cl-first entry))
                   (column (cl-second entry))
                   (text (aref lines (1- line)))
                   (padding (- target column)))
              (when (> padding 0)
                (aset lines (1- line)
                      (concat (substring text 0 column)
                              (make-string padding ?\s)
                              (substring text column)))))))))
    (mapconcat #'identity (append lines nil) "\n")))

(defun sv-format--continuation-columns (tokens)
  "Return a hash mapping lines of TOKENS to the column they should line up on.

Two things put a line in the hash.  Inside a bracket whose opening token
is followed by something on the same line, the contents line up under
that something.  At statement level, a continued assignment lines up
under its right-hand side.  A bracket that ends its line, and a
right-hand side that starts on a line of its own, offer no column to
line up under, so their contents keep the indentation they were given.

TOKENS must carry the columns their text really has, so this runs over
rendered or buffer text, never over source the formatter is about to
re-render."
  (let* ((significant (vconcat (cl-remove-if #'sv-token-trivia-p tokens)))
         (count (length significant))
         (columns (make-hash-table :test #'eq))
         ;; Innermost first.  Each frame is the column its contents line up
         ;; on, or nil when they keep the indentation they were given.
         (frames '())
         ;; The same, for the statement the brackets sit in.
         (statement nil)
         (previous-line nil))
    (cl-flet ((following-column (index line)
                ;; The token after INDEX, when it shares LINE and is not the
                ;; bracket closing again straight away.
                (let ((next (and (< (1+ index) count)
                                 (aref significant (1+ index)))))
                  (and next
                       (eq (sv-token-line next) line)
                       (not (member (sv-token-text next) '(")" "]" "}")))
                       (sv-token-col next)))))
      (dotimes (index count)
        (let* ((tok (aref significant index))
               (text (sv-token-text tok))
               (line (sv-token-line tok))
               (first-on-line (not (eq line previous-line)))
               (closer (member text '(")" "]" "}"))))
          ;; A closing bracket belongs to the frame it ends, not to that
          ;; frame's contents, so it leaves before the line is weighed.
          (when closer
            (setq frames (cdr frames)))
          (when (and first-on-line (not closer))
            (let ((target (if frames (car frames) statement)))
              (when target
                (puthash line target columns))))
          (when (and (null frames) (null statement)
                     (member text sv-format--assignment-operators))
            (setq statement (following-column index line)))
          (when (member text '("(" "[" "{"))
            (push (following-column index line) frames))
          ;; A statement, or one element of a declaration list, ends here.
          (when (and (null frames)
                     (member text '(";" "," "begin" "end")))
            (setq statement nil))
          (setq previous-line line))))
    columns))

(defun sv-format--align-continuations (text)
  "Return TEXT with continued assignments lined up under their right-hand sides."
  (if (not sv-format-align-assign-continuation)
      text
    (let* ((columns (sv-format--continuation-columns (sv-lex-string text)))
           (lines (vconcat (split-string text "\n"))))
      (maphash
       (lambda (line column)
         (when (<= line (length lines))
           (let ((old (aref lines (1- line))))
             (when (string-match "\\`[ \t]*" old)
               (aset lines (1- line)
                     (concat (make-string column ?\s)
                             (substring old (match-end 0))))))))
       columns)
      (mapconcat #'identity (append lines nil) "\n"))))

(defun sv-format--declaration-range (tokens)
  "Return the packed dimension of declaration TOKENS as four tokens.
They are, in order, the token the upper bound starts at, the `:' that
ends it, the token the lower bound starts at and the `]' that ends it --
the two places padding goes and the two columns it lines up on.

Nil when the line has no such dimension, or none worth lining up: not a
declaration, no dimension, a single index rather than a range, a
dimension that follows the declared name and so is unpacked, or a bound
that is an expression rather than a plain integer.  Padding `[1:0]' out
to the width of `[A_W+B_W-1:0]' helps nobody, so a bound naming anything
but a number takes no part."
  (let ((declarator (sv-format--declaration-anchor tokens)))
    (when declarator
      (let* ((significant (vconcat (cl-remove-if #'sv-token-trivia-p tokens)))
             (count (length significant))
             (depth 0)
             (open nil) (colon nil) (close nil)
             (index 0))
        (while (and (< index count) (null close)
                    (not (eq (aref significant index) declarator)))
          (let ((text (sv-token-text (aref significant index))))
            (cond
             ((equal text "[")
              (setq depth (1+ depth))
              (when (= depth 1) (setq open index)))
             ((equal text "]")
              (when (and (= depth 1) colon) (setq close index))
              (setq depth (max 0 (1- depth))))
             ((and (= depth 1) open (null colon) (equal text ":"))
              (setq colon index))))
          (setq index (1+ index)))
        (when (and open colon close
                   ;; One token each side, and a number at that.
                   (= colon (+ open 2)) (= close (+ colon 2))
                   (string-match-p "\\`[0-9]+\\'"
                                   (sv-token-text (aref significant (1+ open))))
                   (string-match-p "\\`[0-9]+\\'"
                                   (sv-token-text (aref significant (1+ colon)))))
          (list (aref significant (1+ open))
                (aref significant colon)
                (aref significant (1+ colon))
                (aref significant close)))))))

(defun sv-format--pad-at (text column width)
  "Return TEXT with WIDTH spaces inserted at COLUMN."
  (if (<= width 0)
      text
    (concat (substring text 0 column)
            (make-string width ?\s)
            (substring text column))))

(defun sv-format--align-ranges (text)
  "Return TEXT with the packed dimensions of neighbouring declarations aligned.
The `:' of every range in a run of declarations lands on one column and
so does the `]', which right-aligns both bounds:

    logic [31:16] w_hi;
    logic [ 7: 0] w_lo;

A declaration carrying no dimension is passed over rather than taken for
the end of the run, so one plain `logic' between two vectors does not
stop them lining up with each other."
  (if (not (memq 'decl-range sv-format-align))
      text
    (let* ((tokens (sv-lex-string text))
           (lines (vconcat (split-string text "\n")))
           (code (sv-format--code-lines tokens))
           (groups '())
           (current '())
           (previous nil))
      (cl-flet* ((flush ()
                   (when (cdr current) (push (nreverse current) groups))
                   (setq current '() previous nil))
                 (broken-p (from line)
                   (let ((between (1+ from)) (broken nil))
                     (while (and (not broken) (< between line))
                       (when (gethash between code) (setq broken t))
                       (setq between (1+ between)))
                     broken))
                 (indent-of (line)
                   (string-match "\\`[ \t]*" (aref lines (1- line)))
                   (match-end 0)))
        (dolist (entry (sv-format--line-tokens tokens))
          (let ((line (car entry)))
            (cond
             ((not (gethash line code)) nil)
             ((null (sv-format--declaration-anchor (cdr entry))) (flush))
             (t
              (let ((indent (indent-of line))
                    (range (sv-format--declaration-range (cdr entry))))
                (when (and previous
                           (or (broken-p (car previous) line)
                               (/= (cdr previous) indent)))
                  (flush))
                (setq previous (cons line indent))
                (when range (push (cons line range) current)))))))
        (flush))
      (dolist (group groups)
        (let* ((colons (mapcar (lambda (e) (sv-token-col (nth 1 (cdr e)))) group))
               (colon-target (apply #'max colons))
               ;; The upper bound's padding shifts the `]' along with it, so
               ;; the closing column is weighed after that padding is known.
               (closes (mapcar (lambda (e)
                                 (+ (sv-token-col (nth 3 (cdr e)))
                                    (- colon-target
                                       (sv-token-col (nth 1 (cdr e))))))
                               group))
               (close-target (apply #'max closes)))
          (when (and (<= (- colon-target (apply #'min colons))
                         sv-format-align-max-spread)
                     (<= (- close-target (apply #'min closes))
                         sv-format-align-max-spread))
            (dolist (entry group)
              (let* ((line (car entry))
                     (range (cdr entry))
                     (upper (sv-token-col (nth 0 range)))
                     (colon (sv-token-col (nth 1 range)))
                     (lower (sv-token-col (nth 2 range)))
                     (close (sv-token-col (nth 3 range)))
                     (upper-pad (- colon-target colon))
                     (lower-pad (- close-target (+ close upper-pad)))
                     (text (aref lines (1- line))))
                ;; Right to left: the lower insertion must not move the
                ;; column the upper one is about to use.
                (setq text (sv-format--pad-at text lower lower-pad))
                (setq text (sv-format--pad-at text upper upper-pad))
                (aset lines (1- line) text))))))
      (mapconcat #'identity (append lines nil) "\n"))))

(defun sv-format--align (text)
  "Align every column family `sv-format-align' asks for inside TEXT."
  (when (memq 'decl-type sv-format-align)
    (setq text (sv-format--align-pass text 'decl-type)))
  ;; The dimension sits between the type and the name: after the type has
  ;; found its column, and before the name looks for its own.
  (setq text (sv-format--align-ranges text))
  (dolist (kind '(decl-name case-colon assign-op conn-paren conn-close))
    (when (memq kind sv-format-align)
      (setq text (sv-format--align-pass text kind))))
  ;; A continuation lines up under a column `assign-op' may just have moved,
  ;; and comments are aligned against the result of that.
  (setq text (sv-format--align-continuations text))
  (when (memq 'comment sv-format-align)
    (setq text (sv-format--align-pass text 'comment)))
  text)


;;;; Entry points

(defun sv-format-text (text)
  "Return the formatted form of the SystemVerilog source TEXT."
  (let* ((tokens (sv-lex-string text))
         (indents (sv-format--indent-table tokens)))
    (sv-format--align (sv-format--render tokens indents))))

(defun sv-format--replace-lines (beg end new-text)
  "Replace the text between BEG and END with NEW-TEXT, line by line.
Only lines that actually change are touched, which keeps point, markers
and the undo history intact."
  (save-excursion
    (let ((new-lines (split-string new-text "\n"))
          (line-start beg)
          (changed 0))
      (goto-char beg)
      (while (and new-lines (< line-start end))
        (let* ((line-end (min end (line-end-position)))
               (old (buffer-substring-no-properties line-start line-end))
               (new (car new-lines)))
          (unless (equal old new)
            (setq changed (1+ changed))
            (let ((offset (- (point) line-start)))
              (delete-region line-start line-end)
              (goto-char line-start)
              (insert new)
              (setq end (+ end (- (length new) (length old))))
              (ignore offset)))
          (setq new-lines (cdr new-lines))
          (goto-char (min (point-max) (1+ (line-end-position))))
          (setq line-start (point))))
      changed)))

;;;###autoload
(defun sv-format-region (beg end)
  "Format the SystemVerilog source between BEG and END.
The region is widened to whole lines; indentation is computed from the
start of the buffer so that the region's nesting is known."
  (interactive "r")
  (let* ((beg (save-excursion (goto-char beg) (line-beginning-position)))
         (end (save-excursion (goto-char end) (line-end-position)))
         (tokens (sv-lex (point-min) (point-max)))
         (indents (sv-format--indent-table tokens))
         (first-line (line-number-at-pos beg))
         (last-line (line-number-at-pos end))
         (region-tokens (cl-remove-if-not
                         (lambda (tok)
                           (and (>= (sv-token-line tok) first-line)
                                (<= (sv-token-line tok) last-line)))
                         tokens))
         (rendered (sv-format--align
                    (sv-format--render region-tokens indents))))
    (sv-format--replace-lines beg end rendered)))

;;;###autoload
(defun sv-format-buffer ()
  "Format the whole buffer as SystemVerilog."
  (interactive)
  (let ((formatted (sv-format-text
                    (buffer-substring-no-properties (point-min) (point-max)))))
    (sv-format--replace-lines (point-min) (point-max) formatted)))

;;;###autoload
(defun sv-format-indent-region (beg end)
  "Reindent every line between BEG and END, touching only leading whitespace.
Suitable as an `indent-region-function': unlike `sv-format-region' it
leaves the rest of each line alone, and it lexes the buffer once instead
of once per line."
  (interactive "r")
  (let* ((tokens (sv-lex (point-min) (point-max)))
         (indents (sv-format--indent-table tokens))
         (end-marker (copy-marker end)))
    (save-excursion
      (goto-char beg)
      (beginning-of-line)
      (while (< (point) end-marker)
        (let ((column (gethash (line-number-at-pos (point)) indents)))
          (when (and column (not (looking-at-p "[ \t]*$")))
            (indent-line-to column)))
        (forward-line 1)))
    ;; The column a continuation lines up on is only known once the lines
    ;; above it carry their final indentation, so it takes a second look.
    (when sv-format-align-assign-continuation
      (let ((columns (sv-format--continuation-columns
                      (sv-lex (point-min) (point-max)))))
        (save-excursion
          (goto-char beg)
          (beginning-of-line)
          (while (< (point) end-marker)
            (let ((column (gethash (line-number-at-pos (point)) columns)))
              (when (and column (not (looking-at-p "[ \t]*$")))
                (indent-line-to column)))
            (forward-line 1)))))
    (set-marker end-marker nil)))

;;;###autoload
(defun sv-format-indent-line ()
  "Indent the current line as SystemVerilog.
Suitable as an `indent-line-function'."
  (interactive)
  (let* ((line (line-number-at-pos (line-beginning-position)))
         (tokens (sv-lex (point-min) (min (point-max)
                                          (1+ (line-end-position)))))
         (indents (sv-format--indent-table tokens))
         ;; Everything above this line already carries its real columns,
         ;; so the continuation column can be read off the same lex.
         (column (or (and sv-format-align-assign-continuation
                          (gethash line (sv-format--continuation-columns
                                         tokens)))
                     (gethash line indents))))
    (when column
      (let ((offset (- (point) (line-beginning-position)))
            (old (current-indentation)))
        (indent-line-to column)
        (when (> offset old)
          (goto-char (min (point-max)
                          (+ (line-beginning-position)
                             (+ offset (- column old))))))))))

(provide 'sv-format)

;;; sv-format.el ends here
