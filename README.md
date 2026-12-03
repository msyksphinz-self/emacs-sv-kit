# sv-kit — a SystemVerilog parser, linter and formatter for Emacs

[![check](https://github.com/msyksphinz-self/emacs-sv-kit/actions/workflows/check.yml/badge.svg)](https://github.com/msyksphinz-self/emacs-sv-kit/actions/workflows/check.yml)

**English** · [日本語](README.ja.md)

An Emacs Lisp package that handles SystemVerilog through a **lexer, a parser
and a syntax tree** rather than by wrestling it with regular expressions.
Highlighting, linting, formatting, indentation, completion, jump-to-definition,
ElDoc and imenu all sit on that one tree. No external tool (Verilator, Verible)
and no other Verilog package is needed: Emacs on its own is enough.

| File | Role |
| --- | --- |
| `lisp/sv-lexer.el` | Tokenizer. Comments and whitespace are kept, so the source can be rebuilt |
| `lisp/sv-parser.el` | Recursive-descent parser. Design units, ports, declarations, procedural statements and instances become a tree |
| `lisp/sv-lint.el` | Static checks over the tree (30 rules), with pragma-based suppression |
| `lisp/sv-format.el` | Indentation, whitespace normalisation and column alignment |
| `lisp/sv-width.el` | Constant folding and bit-width inference |
| `lisp/sv-index.el` | Symbol index for the buffer and the project (cached per file) |
| `lisp/sv-ide.el` | Completion, jump-to-definition (xref) and ElDoc |
| `lisp/sv-refactor.el` | Renaming, tree-based and project-wide |
| `lisp/sv-hierarchy.el` | Design hierarchy browser (finds the top itself, expands lazily) |
| `lisp/sv-kit.el` | Emacs integration (Flymake, imenu, key bindings) and the CLI |
| `lisp/sv-mode.el` | The major mode: syntax table, highlighting, indentation, motion |
| `bin/sv-kit` | Command-line version, for CI |

## Installation

```elisp
(add-to-list 'load-path "/path/to/emacs-sv-kit/lisp")
(require 'sv-mode)
```

That is all it takes for `.sv` / `.svh` / `.v` / `.vh` to open in `sv-mode`
with **highlighting, indentation and linting (Flymake)** on. Nothing else to
configure.

If you would rather keep using `verilog-mode` or `verilog-ts-mode`, you can
layer the minor mode `sv-kit-mode` on top of them instead. Highlighting and
indentation then stay the ones you already had, and only linting, formatting,
imenu and instance insertion are added.

```elisp
(require 'sv-kit)
(add-hook 'verilog-mode-hook #'sv-kit-mode)
(add-hook 'verilog-mode-hook #'flymake-mode)
```

## Highlighting

font-lock works by regular expression rather than through the parser, so it
stays cheap while you type (measured: 24 files, 27 KB, fontified in 0.13 s).
**The one thing it does ask the parser for is the names of types declared on
the spot**, so a `typedef` you wrote yourself is coloured like a built-in type.

What gets its own colour:

- Keywords and data types (`logic`, `wire`, `parameter`, `typedef`, …)
- Numeric literals (`8'hff`, `'0`, `1.5e-3`, `10ns`) and strings
- Compiler directives and macros (`` `ifdef ``; `` `else `` is not mistaken for
  the keyword `else`)
- The names of `module` / `interface` / `package` / `class` / `function` / `task`
- Declared signal names, parameter names and loop variables (including the `i`
  of `for (int i = 0; ...)`)
- Instances, telling the module name apart from the instance name `u_foo`
- Port names in `.i_clk (clk)`, and the labels of `begin : name` /
  `endmodule : name`
- Type names `typedef`'d in the file, and enum literals

The faces are `sv-mode-port-face`, `sv-mode-label-face`,
`sv-mode-directive-face` and `sv-mode-instance-face`. For fewer colours, set
`font-lock-maximum-decoration` to 1 or 2. To pick up a `typedef` you have just
written, `C-c C-t` (`sv-mode-update-user-types`; it also runs on save).

## Indentation

Indentation is computed from the same token stream the parser reads, so the
cases regular expressions find hard — a chain of `if` / `else` without `begin`,
case items, multi-line port lists, the inside of `generate` — do not fall
apart. An `end` always returns to the **starting column of the line** its
`begin` was on.

- `TAB` — indent this line (`sv-format-indent-line`)
- `C-M-\` — indent the region (`sv-format-indent-region`, lexing the buffer
  once rather than once per line)
- Typing `end` or `else` reindents the line as you finish the word
  (turn it off with `(setq sv-mode-electric-keywords nil)`)

For whitespace normalisation and column alignment on top of indentation, use
the formatter described below (`C-c C-f`).

## Key bindings

With `sv-mode` (or `sv-kit-mode`) on:

| Key | Command | What it does |
| --- | --- | --- |
| `C-c C-f` | `sv-format-buffer` | Format the whole buffer |
| `C-c C-r` | `sv-format-region` | Format the region only |
| `C-c C-l` | `sv-kit-lint` | List the findings in a `compilation-mode` buffer (`M-g n` to step) |
| `C-c C-i` | `sv-kit-insert-instance` | Insert an instance template from a module in the project |
| `C-c C-p` | `sv-kit-update-instance` | Add the unconnected ports to the instance at point |
| `C-c C-d` | `sv-kit-declare-missing-signals` | Declare as `logic` the signals assigned but never declared |
| `M-.` / `M-?` | `xref-find-definitions` / `-references` | Jump to the definition / list the references |
| `C-M-i` | `completion-at-point` | Completion that reads its context |
| `C-c C-u` | `sv-kit-goto-unit` | Jump to a design unit in the file |
| `C-c C-h` | `sv-hierarchy` | Open the design hierarchy browser |
| `C-c C-n` | `sv-kit-rename` | Rename the name at point |
| `C-c C-a` | `sv-kit-align-instance-ports` | Line up the `(` and `)` of an instance |
| `C-c C-s` | `sv-kit-reset-missing-signals` | Add the unreset signals to the reset block |
| `C-c C-t` | `sv-mode-update-user-types` | Re-read the `typedef`s and refresh the highlighting |
| `C-M-a` / `C-M-e` | `beginning-of-defun` / `end-of-defun` | Move by module or function |

To format on save, `M-x sv-kit-format-on-save-mode`, or
`(setq sv-kit-format-on-save t)`.

## Completion, jump-to-definition and ElDoc

All three rest on a project-wide index (`sv-index`). The index is cached per
file against its modification time, so every run after the first is close to
free (measured: 0.08 s for the first pass over 24 files, 0.4 ms after that).

**Completion** (from `C-M-i` / company / corfu — not `C-c C-i`)

The candidates change with the context at point.

- Right after the `.` of an instance → **the ports that module actually has**,
  and only the ones not yet connected. The annotation gives the direction and
  the type
- Right after the `.` of a signal → **the members of that struct**. Nesting
  (`pkt.head.` → the inner members) and array elements (`arr[2].`) are followed
  too. The type may be `typedef`'d in the same file or in another file in the
  project
- Right after `` ` `` → the `` `define `` macros in the project
- Right after `$` → system tasks
- Otherwise → the signals, parameters and types of the enclosing module first,
  then the module names in the project, then keywords

**Jump to definition** (`M-.`)

Lands on the declaration, whether the name is a signal, a parameter, a type, an
enum literal, a function or a module. Modules and `typedef`s in other files
count too. `M-?` lists the references, and `C-M-.` searches names by pattern.

**ElDoc**

Shows the declaration of the name under point on one line. Over an instance
port name such as `.i_data` it shows **the declaration on the connected
module's side**; over a struct member, **the member's declaration in that
type**.

```
sub_block.i_data: input logic [W-1:0]
outer_t.head: inner_t head
logic [7:0] w_data  [var in probe]
```

## Large generated files

Parsing a netlist or a harness of tens of megabytes in Lisp is a freeze
measured in minutes all on its own. So a file larger than
`sv-index-max-file-size` (2 MB by default) is **left out of the deep
analysis**. Keyword highlighting still works and the file opens at once, but
in that buffer linting, user-type highlighting, completion, ElDoc and
parser-driven indentation stop, and the project index skips that one file
(the echo area says so when you open it).

Listing a project's files is instant wherever git is available, through
`git ls-files`. Walking a tree where it is not, the scan gives up after
`sv-index-scan-seconds` (10 by default) and indexes whatever it found by
then, so even an enormous repository on NFS will not stall the session.

```elisp
(setq sv-index-max-file-size (* 8 1024 1024)) ; analyse up to 8 MB
(setq sv-index-max-file-size nil)             ; no limit, at your own risk
(setq sv-index-scan-seconds 30)               ; for a slow file server
```

## Handy commands

- `C-c C-a` (`sv-kit-align-instance-ports`) — line up the connections of the
  instance at point, the `)` as well as the `(`. A parameter override `#(...)`
  is lined up along with it

  ```systemverilog
  verilog_test #(
    .NUM (NUM)
  ) u_verilog_test (
    .i_clk   (i_clk  ),
    .i_rst_n (i_rst_n),
    .a_in    (a_in   ),
    .c_out   (c_out  )
  );
  ```

  Lining the `)` up means padding inside the parentheses, which the formatter
  does not do by default. To have it survive `C-c C-f`, use
  `(add-to-list 'sv-format-align 'conn-close)`

- `C-c C-s` (`sv-kit-reset-missing-signals`) — read every `always_ff` in the
  module, find **the signals it assigns but never resets**, and append
  `<= '0;` for each at the end of the reset block, in the order the block
  assigns them

  ```systemverilog
  // before
  always_ff @(posedge i_clk, negedge i_rst_n) begin
    if (!i_rst_n) begin
      r_a <= 1'b0;
    end else begin
      r_a <= x;
      r_b <= y;    // r_b is never reset
    end
  end

  // after -- r_b <= '0; is added
      r_a <= 1'b0;
      r_b <= '0;
    end else begin
  ```

  The reset is **the edge-triggered signal the sensitivity list names after the
  clock**. With `negedge i_rst_n` the reset asserts while the signal reads
  zero, so `if (!i_rst_n)` resets in the then branch and `if (i_rst_n)` in the
  else; `posedge rst` is the other way round. An `always_ff` whose sensitivity
  list names no reset is synchronous, is left alone, and is only counted in the
  report. The value is `sv-kit-reset-value`

- `C-c C-p` (`sv-kit-update-instance`) — add to the instance at point the ports
  the module definition has and the instance does not, as `.port (port)`,
  **each where the module declares it**: in front of the connection that comes
  next in declaration order. The connections already written are not moved, so
  a list written in declaration order stays in it, and a comment above a
  connection stays above that connection. If a connection names a port the
  definition lacks, you are told which. Running it again changes nothing

  ```systemverilog
  // C-c C-p on an instance with only .o_data (q) connected
  sub_block u_sub (
    .i_clk  (i_clk),     // put where it is declared
    .i_data (i_data),
    .o_data (q)
  );
  ```
- `C-c C-d` (`sv-kit-declare-missing-signals`) — find the signals that are
  assigned but not declared and declare them as `logic`, just after the
  declarations already there. Sketch the logic first and declare it all at
  once afterwards
- `C-c C-i` (`sv-kit-insert-instance`) — pick a module name and get an instance
  template
- `C-c C-n` (`sv-kit-rename`) — rename the name at point. It works **from the
  syntax tree rather than by search and replace**, so comments, strings and
  same-named struct members are not caught up in it. The reach depends on what
  the name is.

  | Target | Reach |
  | --- | --- |
  | Signal, parameter, type, instance name | The declaration and every reference within that design unit |
  | Port | The above, plus the `.port` names of every instantiation in the project (with confirmation) |
  | module / interface / package | The definition and every instantiation in the project (with confirmation) |

  Where this tells most is `.sig (sig)`. The left-hand side is a name belonging
  to **the connected module** and the right-hand side a signal of **this
  file**, so renaming a local `sig` changes only the right.

  ```systemverilog
  // the result of renaming `logic count;' to w_total
  logic [3:0] w_total;                       // the declaration
  assign x = w_total + 1;                    // a reference
  assign y = w_rec.count;                    // a struct member is another thing: unchanged
  assign z = "count";                        // a string: unchanged
  sub u_sub (.count (w_total));              // the port name stays, the expression changes
  ```

  When the same name is declared in **more than one scope** of a single unit —
  a `localparam` in each arm of a `generate`, say — the name alone cannot say
  which you mean, so it stops and shows you the line numbers. It also stops if
  the new name is already taken. After a port rename it repairs the
  `.port (...)` alignment it disturbed (`sv-refactor-realign-after-rename`).
  Changes to other files are left modified rather than saved by default, so you
  can read the diff before saving (`sv-refactor-save-after-rename` changes
  that).

`M-x hs-minor-mode` folds `begin`/`end`, `case`/`endcase` and
`module`/`endmodule` as well; the motion functions `hideshow` needs are already
registered.

## Design hierarchy browser

`C-c C-h` (`sv-hierarchy`) reads the project and shows the instance hierarchy.
**It works out the top module itself** — the one no other module instantiates —
so it asks you nothing and simply opens.

```
+ top_block -- top_block.sv
```

`TAB` opens one level at a time.

```
- top_block -- top_block.sv
  + u_first : sub_block -- sub_block.sv
  + u_second : sub_block -- sub_block.sv
```

| Key | What it does |
| --- | --- |
| `TAB` | Open or close this line |
| `RET` | Jump to **where this line is instantiated** |
| `o` | Jump to the module's **definition** |
| `c` | Show what else instantiates this module |
| `*` | Expand everything below point (as far as `sv-hierarchy-max-depth`) |
| `g` | Re-read the design and redraw |

`C-u C-c C-h` lets you pick a module and see only its subtree. A recursive
instance, or a module from outside the project, is marked `(recursive)` or
`(not in this project)` and stops there.

**The tree is built only for the lines you open.** In a real design the same
module turns up in dozens of places, so drawing all of it first would be both
enormous and slow (measured over PULP's axi + common_cells, 252 files and 341
units: 4.7 s to build the index the first time, 1.5 s to show the tree, 0.1 s
per `TAB`).

## Linter

Flymake is on by default in `sv-mode`, so findings appear as you edit (turn it
off with `(setq sv-mode-enable-flymake nil)`). `C-c C-l` lists them, and
`M-x sv-kit-lint-project` checks the whole project.

It catches blocking assignments inside `always_ff`, latches that come out of
`always_comb`, a `case` without a default, undeclared and unused signals,
outputs that are never driven, positional port connections, and more.

```console
$ bin/sv-kit lint common/rtl/bit/bit_cnt.sv
common/rtl/bit/bit_cnt.sv:10:1: info: Generate block has no label; name it `begin : name'. [unlabeled-generate-block]
common/rtl/bit/bit_cnt.sv:14:1: warning: `lo' is declared but never used. [unused-declaration]
```

`bin/sv-kit lint --list-rules` lists them all. The default severities are the
three steps `error` / `warning` / `info`. The main ones:

- `blocking-in-always-ff` — `=` inside `always_ff` (automatic variables inside
  a block are excepted)
- `nonblocking-in-always-comb` — `<=` in combinational logic
- `implicit-latch` — a signal not assigned on every path (an `if` with no
  `else`, and so on)
- `case-without-default` — a `case` with no default and no `unique` /
  `priority`
- `incomplete-sensitivity` — a signal missing from the sensitivity list of
  `always @(a)`
- `undeclared-identifier` / `unused-declaration` / `unused-parameter`
- `undriven-output` — an output port that is never driven
- `instance-unknown-port` / `instance-missing-port` — port names checked
  against the module definition in the same project
- `positional-port-connection` / `unconnected-port`
- `width-truncation` — an assignment that drops the upper bits (from width
  inference)
- `constant-overflow` — a constant that does not fit the width assigned to
- `port-width-mismatch` — a connection whose width differs from the port's
  (off by default)
- `multiple-drivers` — one signal driven by several `always` or `assign`
  (part-selects excepted)
- `assignment-to-input` — an assignment to an input port
- `duplicate-case-label` — the same case label twice (the second is
  unreachable)
- `mixed-assignment-style` — `=` and `<=` mixed inside one `always`
- `module-filename-mismatch`, `unlabeled-generate-block`,
  `duplicate-declaration`
- `line-too-long`, `trailing-whitespace`, `tab-indentation`

### Width checking

`sv-width.el` **folds constant expressions** and **infers the width of an
expression** from them. Parameters are resolved through each other, so a chain
such as `localparam PTR = $clog2(D)` works, and `$clog2`, `$bits`, casts,
packed structs and several dimensions are all handled.

```systemverilog
logic [7:0] i_a;
logic [3:0] o_q;
assign o_q = i_a;        // width-truncation: 8 bits assigned to 4
assign o_q = 5'd20;      // constant-overflow: 20 does not fit in 4 bits
```

To avoid false positives it is built to **say nothing about what it does not
know**.

- An expression of no settled width — a type parameter, an unresolved type, a
  parameter it cannot evaluate — is not checked. Something that "has a width
  but cannot be evaluated" is never assumed to be one bit
- An unsized literal (`42`, `'0`) takes its width from its context, so it is
  left out of width comparisons. The one thing still reported is a constant
  whose *value* does not fit
- **The conditions of a `generate` are evaluated** and only the arm that is
  really elaborated is checked, so the `if (Width == 1)` arm is never read on
  the assumption that Width is 8
- An array element `x[i]` is not assumed to be one bit (for an array of
  structs it is the element's width)

`port-width-mismatch` reaches across modules and compares after evaluating
parameter overrides, but it loses accuracy on designs that lean on type
parameters, so it is off by default. To turn it on:
`(setq sv-lint-disabled-rules (delq 'port-width-mismatch sv-lint-disabled-rules))`.

### Suppressing findings

```systemverilog
logic unused;                                  // sv-lint: disable=unused-declaration
// sv-lint: disable-next-line=case-without-default
case (sel) ...
// sv-lint: disable-file=line-too-long
/* verilator lint_off CASEINCOMPLETE */        // Verilator's pragmas are honoured too
```

So that the `verilator lint_off` comments already in your code keep earning
their keep, Verilator's warning codes are read as the rules they correspond to
(`sv-lint-verilator-alias` changes the mapping).

Some settings:

```elisp
(setq sv-lint-max-line-length 120)
(setq sv-lint-disabled-rules '(line-too-long))
;; enforce a naming convention for ports (off by default)
(setq sv-lint-disabled-rules (delq 'port-naming sv-lint-disabled-rules))
(setq sv-lint-port-prefixes '((input . "\\`i_") (output . "\\`o_")))
```

## Formatter

**It never splits or joins a line.** How you wrapped a line is taken as what
you meant, and all it does is

1. recompute each line's indentation from the token stream,
2. squeeze runs of whitespace to one and strip trailing whitespace and tabs,
3. line up columns (port types, **the `:` and `]` of a bit range**, declared
   names, the colon of case items, `=`, `.port (`, trailing comments).

The result is **idempotent** — a second pass changes nothing — and **leaves the
token stream untouched**, which is to say it cannot change the meaning. Both
are held to by tests.

```systemverilog
// before
always_comb begin
case (r_a)
0 : q = 1;
default : q = 0;
endcase
end
sub u_sub (
.a (clk),
.bbb (q));

// after
always_comb begin
  case (r_a)
    0       : q = 1;
    default : q = 0;
  endcase
end
sub u_sub (
  .a   (clk),
  .bbb (q));
```

Bit ranges are lined up on two columns rather than one, so that both the `:`
and the `]` of a block of declarations fall in line. A bound that is not a
plain integer takes no part: padding `[1:0]` out to the width of
`[A_W+B_W-1:0]` helps nobody.

```systemverilog
logic [31:16] w_hi;
logic [ 7: 0] w_lo;
logic [A_W-1:0] w_a;   // built from a parameter: left as written
```

The main settings:

```elisp
(setq sv-format-indent-offset 2)        ; one level of indentation
(setq sv-format-continuation-offset 4)  ; the extra indent of a continuation line
(setq sv-format-indent-unit-body nil)   ; do not indent the body of a module (the style of this repository)
(setq sv-format-align '(decl-name assign-op))  ; align less; nil for no alignment at all
(add-to-list 'sv-format-align 'conn-close)     ; align the ) of .port (sig) too (off by default)
(setq sv-format-align (remq 'decl-range sv-format-align))  ; stop aligning bit ranges
(setq sv-format-directive-column 'code) ; treat `ifdef as code rather than pinning it to column 0
```

## Command line / CI

```console
$ bin/sv-kit lint  --strict  $(find rtl -name '*.sv')   # exit 1 if anything is reported
$ bin/sv-kit format --check  rtl/foo.sv                 # exit 1 if unformatted
$ bin/sv-kit format --write  rtl/foo.sv                 # format in place
$ bin/sv-kit format --diff   rtl/foo.sv                 # show the diff
$ bin/sv-kit parse           rtl/foo.sv                 # show the port list
```

`make lint`, `make format-check` and `make test` are there as well
(`make help` lists them).

## Licence

Apache License 2.0. Every source file carries
`SPDX-License-Identifier: Apache-2.0`.

## Development

```console
$ make check   # byte-compile (warnings are errors) + 147 ERT tests
```

GitHub Actions runs `make check` against Emacs 27.2, 28.2, 29.4, 30.1 and
snapshot.

The parser throws nothing. Syntax it cannot make sense of is skipped to the
next `;` or `end`, so it degrades locally and the linter and formatter keep
working on macro-heavy code and half-written files.

## Validation

Checked continuously against real-world SystemVerilog. Over PULP's
[axi](https://github.com/pulp-platform/axi) and
[common_cells](https://github.com/pulp-platform/common_cells) — **225 files and
314 design units** of code leaning hard on interfaces, packages, structs,
assertions, `` `ifdef `` and macros:

- **no** parse errors
- the formatter changed not one token (the meaning held) and was idempotent
  **on every file**
- the lint findings were worked down from 1939 to 979. False positives from
  `duplicate-declaration` reached **zero** once scopes and `` `ifdef `` arms
  were accounted for
- width checking reported 9 findings across the 225 files, every one a real
  truncation

The parser bugs this turned up — an `endmodule` lost right after an
`` `endif ``, unbalanced parentheses in the assignment pattern `'{...}`, a
macro statement swallowing the statement after it — are all fixed, with
regression tests.

The corpus can be reproduced locally.

```console
$ git clone --depth 1 https://github.com/pulp-platform/axi          /tmp/axi
$ git clone --depth 1 https://github.com/pulp-platform/common_cells /tmp/common_cells
$ ./bin/sv-kit lint $(find /tmp/axi /tmp/common_cells -name '*.sv')
$ ./bin/sv-kit format --check $(find /tmp/axi /tmp/common_cells -name '*.sv')
```
