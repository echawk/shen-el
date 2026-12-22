# Shen for Emacs Lisp

[Shen](https://shenlanguage.org) running natively in GNU Emacs (29.1+).
It currently tracks kernel **43.7**.

The KLambda kernel is compiled ahead of time into plain Emacs Lisp `defun`s.
That code is then byte-compiled and, where Emacs supports it, native-compiled.
There is no interpreter or trampoline at run time.

- Shen function `f` becomes `shen/f`.
- Shen global `*g*` becomes the variable `shen/*g*`.
- Self tail calls compile to `while` loops.
- Hot primitives are open-coded.

## Layout

| Path | Contents |
|---|---|
| `kernel/` | Git submodule: [Shen-Language/shen-sources](https://github.com/Shen-Language/shen-sources) @ `shen-43.6` |
| `klambda/` | KL generated from `kernel/` (`make klambda SHEN=...`); `klambda/SOURCE` records the commit |
| `src/shen-el-compiler.el` | KL reader and KL → Emacs Lisp compiler |
| `src/shen-el-primitives.el` | KL primitives and runtime |
| `src/shen-el-overwrite.el` | Native replacements for hot kernel functions |
| `src/shen-el.el` | Boot, launcher, Emacs commands |
| `compiled/` | Generated kernel `.el`/`.elc` (build output) |
| `bin/shen-el` | Command-line launcher |

## Building

```sh
git clone --recurse-submodules <repo> shen-el
cd shen-el
make            # klambda -> compiled/*.el, then byte + native compile
make test       # Emacs Lisp and Shen kernel test suites
```

`SHEN_ELISP_NATIVE=0 make` skips native compilation. The build needs only
Emacs. Regenerating `klambda/` from the submodule needs some working Shen:

```sh
make klambda SHEN=/path/to/shen
```

## Loading it with use-package

For a VC install, allow this package's build command and translate the
bundled KLambda sources during installation:

```elisp
(with-eval-after-load 'package-vc
  (add-to-list 'package-vc-allow-build-commands 'shen-el))

(use-package shen-el
  :ensure nil
  :vc (:url "https://github.com/echawk/shen-el"
        :rev :newest
        :lisp-dir "src/"
        :make "translate")
```

The build command runs from the repository root and creates `compiled/`,
which the launcher and in-process commands need.  Package VC compiles the
Lisp files in `src/` during installation.  After changing an existing VC
installation, reinstall or upgrade the package to run the build command.

For a manual checkout, build it and add `src/` to your load path:

```elisp
(use-package shen-el
  :load-path "~/src/shen-el/src"
  :commands (shen-repl shen-elisp-eval shen-elisp-eval-region shen-elisp-load-file)
  :custom
  (shen-elisp-max-lisp-eval-depth 200000))
```

Run `make` first, so that `compiled/` exists. The kernel loads the first
time you use a command (`shen-elisp-boot`); this takes about 0.2 s.

## Commands and interaction

| Command | What it does |
|---|---|
| `M-x shen-repl` | Shen REPL in a comint buffer (runs `bin/shen-el repl`) |
| `M-x shen-elisp-eval-region` | Evaluate the region in this Emacs; result in the echo area |
| `M-x shen-elisp-load-file` | `load` a `.shen` file into this Emacs |
| `(shen-elisp-eval "(+ 1 2)")` | Evaluate a string from Lisp; returns the Shen value (here `3`) |

Shen values are ordinary Lisp data: lists are lists, symbols are symbols,
and `true`/`false` are the symbols `true` and `false`. That means you can
call Shen from Lisp directly:

```elisp
(shen-elisp-eval "(define double X -> (* 2 X))")
(shen/double 21)                       ;=> 42
(shen/map (shen/fn 'double) '(1 2 3))  ;=> (2 4 6)
```

From Shen, `(elisp.F A B)` calls the Emacs Lisp function `F`, and
`(elisp. "(form)")` embeds a literal Emacs Lisp form:

```shen
(elisp.message "hello from %s" "Shen")
(elisp.buffer-name)
```

Inside Emacs, `output` and `print` go to `standard-output` (the echo area or
`*Messages*`). Use `shen-repl` when you want a terminal-style session.

## Command line

```sh
bin/shen-el                        # REPL
bin/shen-el eval -e '(+ 1 2)'
bin/shen-el script file.shen
bin/shen-el --help
```

Leave the REPL with `(shen-elisp.exit)`; `(shen-elisp.exit N)` sets the exit
status.

## Bifrost

Shen/Elisp is supported as a port in [Bifrost](https://github.com/pyrex41/bifrost),
the Shen port comparison harness. Bifrost drives `bin/shen-el` through its
`eval`, `script`, `repl`, and `--version` commands and includes it in the
agreement matrix against other Shen ports.

To use with Bifrost, check out this repo alongside the other ports (e.g. as
`../shen-elisp`) and run:

```sh
bifrost impls --versions          # lists shen-elisp when the launcher resolves
bifrost eval -e '(+ 1 2)' --impl shen-elisp
bifrost repl --impl shen-elisp
```

The adapter is experimental (Emacs 29.1+ required) and tracks ShenOSKernel 43.7.
See [pyrex41/bifrost#49](https://github.com/pyrex41/bifrost/issues/49) and
[pyrex41/bifrost#50](https://github.com/pyrex41/bifrost/pull/50).

## License

BSD 3-Clause. The kernel sources and generated code are © Mark Tarver; see
`kernel/LICENSE.txt`.
