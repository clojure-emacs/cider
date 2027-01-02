# Changelog

<!-- Entries are one line per item and section headings repeat for every release,
     so the line-length and duplicate-heading rules don't fit this file. -->
<!-- markdownlint-disable MD013 MD024 -->

## master (unreleased)

### New features

- [#4295](https://github.com/clojure-emacs/cider/pull/4295): Make documentation, eldoc and `cider-find-var` work for vars on nREPL servers with neither an `info` nor a `lookup` op (e.g. the one built into Jolt), by looking the var up with an eval.
- [#4235](https://github.com/clojure-emacs/cider/issues/4235): Let `cider-eval-result-display` be `none`, to show the results of interactive evaluations neither in an overlay nor in the echo area.
- [#4282](https://github.com/clojure-emacs/cider/pull/4282): Add `cider-load-stale-buffers`, which has the commands that run tests and `cider-run` first load the buffers edited since they were loaded, so that they don't run the code as it was before the edits; it's off by default.
- [#4285](https://github.com/clojure-emacs/cider/pull/4285): Read the standard input of an evaluation sent from the REPL in the REPL buffer, after its output, instead of at the minibuffer; `cider-stdin-source` picks between the two.
- [#4288](https://github.com/clojure-emacs/cider/pull/4288): Let the input of an evaluation come from a file (`C-c C-f`) or be written in a buffer of its own (`C-c C-e`), from both the stdin minibuffer prompt and the REPL, and give the prompt its own history.
- [#4275](https://github.com/clojure-emacs/cider/pull/4275): Add `cider-profile-list` (`C-c C-= l`), which lists the vars and namespaces being profiled, and `cider-unprofile-all` (`C-c C-= u`), which stops profiling all of them.
- [#4260](https://github.com/clojure-emacs/cider/pull/4260): Show eldoc for vars and special forms when the nREPL server doesn't have cider-nrepl, using nREPL's own `lookup` op.
- [#4257](https://github.com/clojure-emacs/cider/pull/4257): Make dynamic font-locking, dynamic indentation and the namespace load-state indicator work against Clojure nREPL servers without cider-nrepl, by computing what the `track-state` middleware reports with an eval.
- [#4257](https://github.com/clojure-emacs/cider/pull/4257): Make dynamic font-locking, dynamic indentation and the namespace load-state indicator work against nREPL servers without cider-nrepl (plain Clojure, nbb, Basilisp, let-go), by computing what the `track-state` middleware reports with an eval.
- [#4257](https://github.com/clojure-emacs/cider/pull/4257): Make macroexpansion, `cider-undef`, `cider-undef-all`, the namespace browser and the namespace prompts work against nREPL servers without cider-nrepl, by standing in for the missing ops with an eval.
- [#4257](https://github.com/clojure-emacs/cider/pull/4257): Make `cider-find-ns` work against nREPL servers without cider-nrepl, for namespaces loaded from a file.
- [#4256](https://github.com/clojure-emacs/cider/pull/4256): Tag the completion candidates of deprecated vars with `:company-deprecated`, so `company-mode` and `corfu` strike them through.
- [#4255](https://github.com/clojure-emacs/cider/pull/4255): Complete the locals of the breakpoint in the debugger's expression prompts (`e`, `P`, `j`), which also resolve what is typed in the namespace of the code being debugged.
- [#4241](https://github.com/clojure-emacs/cider/pull/4241): Add `cider-inspect-diff` (`C-c C-i =`), which shows how the values of two expressions differ in the inspector.
- [#4242](https://github.com/clojure-emacs/cider/pull/4242): Complete the names of the project's resources (the non-code files in the classpath directories) inside the string of a `resource` call, e.g. `(io/resource "con|")`.
- [#4219](https://github.com/clojure-emacs/cider/pull/4219): Add `cider-ns-clean` (`C-c M-n c`), which removes the requires, aliases, referred names and imports the code doesn't use from the `ns` form, using cider-nrepl's `cider/clean-ns` op, and leaves the rest of the form as it's written.
- [#4218](https://github.com/clojure-emacs/cider/pull/4218): Add magic requires (`cider-ns-magic-requires`, off by default): typing a slash after an alias the `ns` form lacks adds the require it needs, going by the aliases the project already uses, with `cider-ns-magic-require-aliases` as the fallback.
- [#4217](https://github.com/clojure-emacs/cider/pull/4217), [#4222](https://github.com/clojure-emacs/cider/issues/4222): Add `cider-ns-add-missing` (`C-c M-n m`), which adds the require or import the symbol at point needs, using cider-nrepl's `cider/resolve-missing` op, or the namespace the alias of an auto-resolved keyword like `::config/aero` stands for.
- [#4216](https://github.com/clojure-emacs/cider/pull/4216): Add `cider-ns-add-require` (`C-c M-n a`) and `cider-ns-add-import` (`C-c M-n i`), which add a require or an import to the `ns` form, completing against the REPL when connected; `cider-ns-edit-actions` controls whether the `ns` form then gets sorted and evaluated.
- [#4206](https://github.com/clojure-emacs/cider/pull/4206): Show test progress while the tests run: with `cider-test-stream-results` (on by default) the echo area keeps a running count and failing tests land in the report as soon as they finish, without the report taking the focus until the run is over.
- [#4179](https://github.com/clojure-emacs/cider/pull/4179): Add `cider-flash-evaluated-region` (off by default), which briefly flashes the region an evaluation command sent, so you can see which form it picked.
- [#4176](https://github.com/clojure-emacs/cider/pull/4176): Add `cider-inspect-menu` (`C-c C-i`), listing every way to start an inspection (last sexp, sexp at point, defun, last result, or an expression you type), so they're no longer reachable only by counting prefix arguments to `cider-inspect`.
- [#4173](https://github.com/clojure-emacs/cider/pull/4173): Give the rest of the form commands an "at point" variant, as evaluation and tap already had: `cider-inspect-sexp-at-point`, `cider-pprint-eval-sexp-at-point`, `cider-macroexpand-1-at-point`, `cider-macroexpand-all-at-point`, `cider-format-edn-sexp-at-point` and `cider-insert-sexp-at-point-in-repl`, so you no longer have to move point after a form to act on it.
- [#4164](https://github.com/clojure-emacs/cider/pull/4164): Resolve container-published nREPL ports: `cider-connect` suggestions from a `/docker:`/`/podman:` buffer are translated to the host ports they're published on, and jack-in over tramp-container connects back through the published port instead of failing on the unreachable container name.
- [#4142](https://github.com/clojure-emacs/cider/pull/4142): Bring CIDER's dynamic font-locking (highlighting REPL-defined macros, functions, vars and deprecated/instrumented/traced symbols) to `clojure-ts-mode` buffers via tree-sitter; previously it only worked under `clojure-mode`.
- [#4145](https://github.com/clojure-emacs/cider/pull/4145): Add `cider-preferred-clojure-mode` (default `auto`) controlling which Clojure major mode CIDER uses to font-lock the code it renders (REPL input/results, doc examples, overlays, xref labels, etc.); when set to (or auto-detecting) `clojure-ts-mode`, those snippets get tree-sitter highlighting instead of `clojure-mode`'s.
- [#4146](https://github.com/clojure-emacs/cider/pull/4146): Have CIDER's own Clojure display buffers (macroexpansion, evaluation results, tracing) honor `cider-preferred-clojure-mode` too, so they open in `clojure-ts-mode` when that's your preference instead of always `clojure-mode`.
- [#4143](https://github.com/clojure-emacs/cider/pull/4143): Highlight the `#break`/`#dbg`/`#light` debugging reader tags in `clojure-ts-mode` buffers too.
- [#4117](https://github.com/clojure-emacs/cider/pull/4117): Add `cider-use-completing-read-for-symbol` (off by default): when enabled, symbol prompts (e.g. `cider-doc`, `cider-find-var`) read through `completing-read` over a lazy, runtime-backed collection, so they work with `completing-read` UIs (Vertico, Ivy, Helm) and annotate candidates with their type and namespace; `cider-completion-symbol-prompt-min-length` (default 2) sets how much you type before the runtime is queried.
- [#4129](https://github.com/clojure-emacs/cider/pull/4129): Render completion annotations as an aligned type/namespace column (via an `affixation-function`) in UIs that support it, such as the built-in `*Completions*`, Corfu and Vertico.
- [#3839](https://github.com/clojure-emacs/cider/pull/3839): Add jack-in support for ClojureCLR (`cljr` projects with a `deps-clr.edn`) and recognize a ClojureCLR nREPL server in the REPL banner and the connection info.
- [#4290](https://github.com/clojure-emacs/cider/pull/4290): Recognize a [Jolt](https://github.com/jolt-lang/jolt) nREPL server and add jack-in support for it (prefix 7 of `cider-jack-in-universal`).

### Changes

- [#4294](https://github.com/clojure-emacs/cider/pull/4294): Stop treating a server of another runtime (Babashka, nbb, Basilisp, ClojureCLR, Jolt and so on) as a Clojure setup that lacks cider-nrepl: `cider-doctor` and the error for a missing op no longer point at cider-nrepl there, and the REPL banner and `cider-doctor` say when a server can't interrupt evaluations or ask for input.
- [#4278](https://github.com/clojure-emacs/cider/pull/4278): Make `cider-find-var-file` and `cider-second-sexp-in-list` obsolete, as nothing in CIDER calls them anymore.
- [#4276](https://github.com/clojure-emacs/cider/pull/4276): Return from a synchronous request as soon as its response is in, where every one of them, like the ones of completion and `cider-find-var`, waited some 20ms longer.
- [#4277](https://github.com/clojure-emacs/cider/pull/4277): Ask the server only for where a symbol is defined when jumping to it, as `cider-find-var`, `xref-find-definitions` and the stacktrace buffer do, or for its name when that's all a command needs, where they got everything known of it: for a class that was all its members.
- [#4272](https://github.com/clojure-emacs/cider/pull/4272): Stop asking the server on every cursor move for the eldoc of a symbol it knows nothing of, like a local: eldoc remembers the answers for the symbols of a buffer until the next evaluation.
- [#4272](https://github.com/clojure-emacs/cider/pull/4272): Show a Java field under its name in eldoc with a cider-nrepl older than 0.66 too, where only its class was shown.
- [#4271](https://github.com/clojure-emacs/cider/pull/4271): Show the types of the arguments of Java methods and constructors in eldoc, the constructors of a class for `Classname.`, and static methods and fields under their own names, with cider-nrepl 0.66 or newer.
- [#4270](https://github.com/clojure-emacs/cider/pull/4270): Stop showing the inputs of Datomic queries in the eldoc of `datomic.api/q`; `cider-eldoc-display-context-dependent-info` is obsolete and does nothing.
- [#4269](https://github.com/clojure-emacs/cider/pull/4269): Run the tests of the project through cider-nrepl's `cider/test` op too, where it's 0.66 or newer, instead of the deprecated `cider/test-all`.
- [#4266](https://github.com/clojure-emacs/cider/pull/4266): Take the locations of the test vars from the test report when it has them, instead of asking the server about each var after a test run.
- [#4267](https://github.com/clojure-emacs/cider/pull/4267): Put the note of a compiler error on its code in a file that isn't open in a buffer too, using the location the stacktrace has for it.
- [#4236](https://github.com/clojure-emacs/cider/issues/4236), [#4264](https://github.com/clojure-emacs/cider/pull/4264): Have `cider-eval-dwim` evaluate the expression at point, or the form before it, when point is outside of a top-level form, instead of the next top-level form.
- [#4263](https://github.com/clojure-emacs/cider/pull/4263): Reload through cider-nrepl's `cider/reload` op in `cider-ns-refresh`, which takes the tool and the modes as options, where it picked among six ops.
- [#4263](https://github.com/clojure-emacs/cider/pull/4263): Reload with clj-reload in `cider-ns-refresh` by default (`cider-ns-code-reload-tool`), where the default was tools.namespace: it keeps the values of `defonce`s and needs no setup.
- [#4262](https://github.com/clojure-emacs/cider/pull/4262): Have `cider-doctor` list the features that work without their cider-nrepl op apart from the ones that are unavailable, each with what it loses, and report a server without cider-nrepl as a warning instead of an error.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Recognize Basilisp nREPL servers as a runtime of their own and name it in `cider-describe-connection`.
- [#4250](https://github.com/clojure-emacs/cider/pull/4250): Name the buffer, the number of buffers or the project in the yes/no questions about reusing dead REPL buffers and loading all the namespaces of a project.
- [#4249](https://github.com/clojure-emacs/cider/pull/4249): Give the namespace, buffer and command prompts a completion category (`cider-namespace`, `buffer`, `command`), so Marginalia, Embark and `completion-category-overrides` can tell what is being picked.
- [#4248](https://github.com/clojure-emacs/cider/pull/4248): Complete the aliases argument of the jack-in menu over the aliases in the project's `deps.edn` and the user's, with `cider-clojure-cli-aliases` as the default.
- [#4248](https://github.com/clojure-emacs/cider/pull/4248): Complete keywords in the prompt of `cider-find-keyword`, offer the file name at point as a default in `cider-find-resource`, and have `cider-find-dwim` hand back a name it could not resolve for correcting.
- [#4248](https://github.com/clojure-emacs/cider/pull/4248): Complete the symbol in the prompts of `cider-who-calls`, `cider-who-implements`, `cider-who-macroexpands` and their relatives, and in `cider-run`, which offers `-main` as the default.
- [#4247](https://github.com/clojure-emacs/cider/pull/4247): Read namespaces through one prompt that keeps them in a history of their own, offers the namespace of the buffer on `M-n`, and defaults to it in `cider-browse-ns` and `cider-profile-ns-toggle`.
- [#4247](https://github.com/clojure-emacs/cider/pull/4247): Have `M-n` in a prompt go on from the default to the definition around point and its qualified name (symbol prompts) or to the region and `*1` (expression prompts).
- [#4246](https://github.com/clojure-emacs/cider/pull/4246): Offer the symbol or form at point as a default in every prompt that reads Clojure instead of typing it into some of them, complete there in the namespace of the buffer the command was called from, and keep symbols and test selectors in histories of their own.
- [#4246](https://github.com/clojure-emacs/cider/pull/4246): Show the default of the prompts that spelled it out by hand through `format-prompt`, so they follow `minibuffer-default-prompt-format`, and stop the keyword prompt of `cider-find-keyword` from offering `nil`.
- [#4241](https://github.com/clojure-emacs/cider/pull/4241): Show the Java modifiers of a class member and the protocol a method belongs to in the doc buffer.
- [#4241](https://github.com/clojure-emacs/cider/pull/4241): Tell the server to let go of the inspected value when the inspector buffer is killed.
- [#4242](https://github.com/clojure-emacs/cider/pull/4242): Take the signature shown for a function or macro completion candidate from the `cider/complete` response, where it took a request per candidate, and from nREPL's `lookup` op when cider-nrepl isn't around.
- [#4239](https://github.com/clojure-emacs/cider/pull/4239): Stop marking the executables jack-in runs (`cider-clojure-cli-command`, `cider-shadow-cljs-command`, `cider-gradle-command`, `cider-babashka-command`, `cider-nbb-command`, `cider-basilisp-command`) as safe local variables, so Emacs asks before a project's `.dir-locals.el` sets one; the parameters and the aliases can still be set without a prompt.
- [#4239](https://github.com/clojure-emacs/cider/pull/4239): Let a project set `cider-path-translations` in `.dir-locals.el` without Emacs asking about it, as long as it is an alist of strings.
- [#4240](https://github.com/clojure-emacs/cider/pull/4240): Have all the popup buffers follow `cider-auto-select-buffer`, not just the six that used to have an option of their own: apropos, the references and "who" trees, the namespace and spec browsers, the classpath, macroexpansions, ClojureDocs, tracing, taps, the output buffer, the nREPL listings and the REPL help each get a name the option's list form takes. A list naming the buffers to select no longer selects those, so the option also takes a list starting with `not`, naming the buffers to leave alone (e.g. `'(not error)`).
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Bump the Clojure that `cider-jack-in-auto-inject-clojure` injects as `latest` to 1.12.7.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Warn about nREPL older than 1.0 on connect and in `cider-doctor`, as the manual says CIDER needs it, where the check still let 0.6 through.
- [#4206](https://github.com/clojure-emacs/cider/pull/4206), [#4217](https://github.com/clojure-emacs/cider/pull/4217), [#4218](https://github.com/clojure-emacs/cider/pull/4218), [#4219](https://github.com/clojure-emacs/cider/pull/4219), [#4256](https://github.com/clojure-emacs/cider/pull/4256), [#4263](https://github.com/clojure-emacs/cider/pull/4263), [#4265](https://github.com/clojure-emacs/cider/pull/4265), [#4271](https://github.com/clojure-emacs/cider/pull/4271), [#4273](https://github.com/clojure-emacs/cider/pull/4273), [#4277](https://github.com/clojure-emacs/cider/pull/4277): Bump the injected `cider-nrepl` to [0.66.0-alpha4](https://github.com/clojure-emacs/cider-nrepl/blob/v0.66.0-alpha4/CHANGELOG.md#0660-alpha4-2026-12-23), which adds the ops behind the new ns editing commands (`cider/resolve-missing`, `cider/resolve-alias` and `cider/clean-ns`), streams test progress while the tests run, and fixes inspecting and testing ClojureScript on shadow-cljs, refreshing namespaces that the REPL refers to, and rerunning tests after a fixture threw, and has the `cider/reload` op for both reload tools.
- [#4207](https://github.com/clojure-emacs/cider/pull/4207): Turn `cider-test-fail-fast` off by default, so a test run goes through all the tests and streams their failures as they come in, instead of stopping at the first one.
- [#4184](https://github.com/clojure-emacs/cider/pull/4184): Move `cider-jump-to-comment` from `C-c C-j v` to `C-c C-j j`, so `v` under the insert prefix is `cider-insert-sexp-at-point-in-repl` like the other at-point commands; the macroexpand and pretty-print at-point variants are now also in the plain `cider-macroexpand-map`/`cider-eval-pprint-commands-map`, not just the menus.
- [#2854](https://github.com/clojure-emacs/cider/issues/2854): Leave keys with a `nil` value out of nREPL requests (at any nesting depth) instead of sending them as empty lists; `nrepl-bencode` now encodes vectors as lists, so `[]` is the way to send an empty list on purpose, which is also what nREPL reads as false on keys ending in `?`.
- [#4177](https://github.com/clojure-emacs/cider/pull/4177): Rename `cider-format-defun` to `cider-format-defun-at-point` and `cider-send-to-comment` to `cider-send-defun-to-comment`, so they name the form they operate on like the rest of the form commands; the old names remain as obsolete aliases.
- [#4175](https://github.com/clojure-emacs/cider/pull/4175): Have the "at point" commands (`cider-eval-sexp-at-point` and friends) fall back to the form preceding point when there's nothing at point, instead of erroring, so they can stand in for their `last-sexp` counterparts.
- [#4166](https://github.com/clojure-emacs/cider/pull/4166): Treat the contents of a `comment` form as top level in the whole defun command family (pretty-printing, eval-to-comment, inspect, format, debug, etc.), not just `cider-eval-defun-at-point` and `cider-eval-dwim`; CIDER's commands no longer depend on `clojure-toplevel-inside-comment-form`.
- [#4160](https://github.com/clojure-emacs/cider/pull/4160): Stop offering the previous session's port as the `cider-connect` default when nothing is listening on it anymore; the host is still offered and port inference takes over.
- [#4159](https://github.com/clojure-emacs/cider/pull/4159): Make `cider-default-nrepl-port` customizable, keep `cider-connect` usable when Tramp's ssh-config completion errors, and document how port suggestions are computed in a new "How CIDER Finds Ports" manual section.
- [#4155](https://github.com/clojure-emacs/cider/pull/4155): `cider-eval-defun-at-point` (`C-c C-c`/`C-M-x`) now evaluates the enclosed form when invoked inside a `comment` block, matching `cider-eval-dwim` and other Clojure editors.
- [#4153](https://github.com/clojure-emacs/cider/pull/4153): Report the jack-in command in `cider-doctor`, right below its cider-nrepl version check, and add `cider-repl-describe-startup` and `cider-repl-help` to the REPL menu.
- [#4149](https://github.com/clojure-emacs/cider/pull/4149): Make the nREPL message log easier to reach: add "Show nREPL messages" to the nREPL menu, reflect the logging toggle's on/off state there, and have `nrepl-show-messages` offer to enable logging when it's off instead of erroring.
- [#4258](https://github.com/clojure-emacs/cider/pull/4258): Have `cider-who-implements` jump to the methods of a multimethod that are defined outside the project, e.g. in a library.
- [#4284](https://github.com/clojure-emacs/cider/pull/4284): Have `cider` say that it needs an interactive Emacs and name the commands to call from Lisp, instead of failing with "Error reading from stdin" in a batch Emacs.
- [#4287](https://github.com/clojure-emacs/cider/pull/4287): Bump the injected nREPL to [1.8.0](https://github.com/nrepl/nrepl/releases/tag/v1.8.0), which fixes the end of an evaluation's input getting lost or failing when it follows text that isn't read yet.

### Bugs fixed

- [#4298](https://github.com/clojure-emacs/cider/pull/4298): Keep code that reads `*in*` (e.g. `read-line`) from blocking a Basilisp REPL started with jack-in for good; the read now fails right away there.
- [#4289](https://github.com/clojure-emacs/cider/pull/4289): Ask for the input that a test, or a function run around a reload, reads from the standard input, instead of leaving it waiting for good.
- [#4268](https://github.com/clojure-emacs/cider/pull/4268): Fix quitting the debugger (`q`), which printed `QUIT` and went on to the next breakpoint, by bumping the injected `cider-nrepl` to 0.65.1.
- [#4263](https://github.com/clojure-emacs/cider/pull/4263): Call `cider-ns-refresh-before-fn` when `cider-ns-refresh` clears first (`C-u C-u`) with clj-reload, by sending `clear` with the reload, where a function in a namespace of the project was unloaded before it could be called.
- [#4263](https://github.com/clojure-emacs/cider/pull/4263): Put each of clj-reload's progress messages on a line of its own in the `cider-ns-refresh` log, where they ran together.
- [#4263](https://github.com/clojure-emacs/cider/pull/4263): Refresh the load-state indicators of the buffers `cider-ns-refresh` reloaded with clj-reload, and list the reloaded namespaces in the log, which only happened with tools.namespace.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Fix `cider-find-ns` opening a directory when Babashka can't tell where a namespace lives.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Have `cider-interrupt` say so when the nREPL server has no way to interrupt an evaluation.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Make `cider-apropos` work on Babashka, and refuse it in hosted ClojureScript REPLs, where it returned Clojure vars.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Show the nREPL version in the REPL banner and `cider-describe-connection` for Babashka releases that run nREPL itself, where they said `babashka.nrepl nil`.
- [#4259](https://github.com/clojure-emacs/cider/pull/4259): Stop the doc buffer from saying "Method of the protocol" for plain functions when the server doesn't have cider-nrepl.
- [#4252](https://github.com/clojure-emacs/cider/pull/4252): Make the pretty-print menu take the key sequences of the keymap it replaced, so `C-c C-v C-f c d` pretty-prints the defun into a comment again.
- [#4253](https://github.com/clojure-emacs/cider/pull/4253): Fix the first jack-in of an Emacs session naming its server buffer `*nrepl-server %s*`.
- [#4247](https://github.com/clojure-emacs/cider/pull/4247): Fix `cider-toggle-trace-ns` tracing the namespace the REPL is in instead of the namespace of the buffer it is called from.
- [#4246](https://github.com/clojure-emacs/cider/pull/4246): Prompt with words instead of the bare switch (`--ns=`, `--aliases=`) for the menu arguments that read a value.
- [#4188](https://github.com/clojure-emacs/cider/pull/4188): Stop `cider-connect` from suggesting the port of a REPL connected to another host as a port on the local one.
- [#4188](https://github.com/clojure-emacs/cider/pull/4188): Stop `cider-connect` from suggesting the socket file of a REPL connected through a unix socket as a port.
- [#4188](https://github.com/clojure-emacs/cider/pull/4188): Stop `cider-connect` from suggesting the port of a REPL buffer whose connection is closed.
- [#4188](https://github.com/clojure-emacs/cider/pull/4188): Fix `cider-connect` losing the port suggestions of all the open REPL buffers while the REPL help (`*cider-repl-help*`) or another buffer named like a REPL was around.
- [#4242](https://github.com/clojure-emacs/cider/pull/4242): Fix the completion context inside `(comment ...)`, a reader conditional or a form with keyword metadata like `^:dev`, where the prefix marker landed in the wrong place.
- [#4242](https://github.com/clojure-emacs/cider/pull/4242): Send the form around point as the completion context when there is no symbol at point, where it was dropped.
- [#4243](https://github.com/clojure-emacs/cider/pull/4243): Bring back the keys the jack-in and doc menus dropped: the control-key variants under `C-c C-x` (`C-c C-x C-j C-j` and the like) and `f`/`e` under `C-c C-d` for searching the doc strings.
- [#4243](https://github.com/clojure-emacs/cider/pull/4243): Hand a prefix argument typed before the key of a menu (`C-u C-c C-x j j`, `C-u C-c C-t l`, `C-u C-c M-n r`, `C-u C-c C-d d`) on to the command picked from it, as it worked before those prefix keys became menus.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Fix `cider-eval-defun-up-to-point` sending code that doesn't read when point is after a line comment or inside a string, or when a comment or a string before point holds a delimiter.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Fix the `clojure` command line jack-in builds when both `cider-clojure-cli-global-aliases` and `cider-clojure-cli-aliases` are set and the latter starts with `-M` or `-A`.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Fall back to the linked session, with a warning, while the session set with `cider-set-default-session` doesn't exist, instead of finding no REPL at all.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Stop enabling the `cider` completion style in every `cider-mode` buffer, which undid `(cider-enable-cider-completion-style -1)` and moved `cider` to the front of the styles set for the `cider` category in `completion-category-overrides`; it is now enabled only while the category has no styles and the style wasn't turned off.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Fix `cider-eval-defun-up-to-point` inside a `comment` form, where it evaluated the `comment` up to point instead of the form within it.
- [#4244](https://github.com/clojure-emacs/cider/pull/4244): Fix the Customize types of `cider-print-quota`, `nrepl-sync-request-timeout`, `cider-connection-message-fn`, `cider-eval-result-duration` and `cider-known-endpoints`, which rejected values the manual recommends.
- [#4239](https://github.com/clojure-emacs/cider/pull/4239): Fix the Customize types of the options that take a string but default to `nil`, of `cider-repl-init-code`, `cider-repl-history-file`, `cider-default-cljs-repl` and `cider-completion-annotations-alist`, and the missing or malformed version information of some forty options.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Fix the dead manual links in the errors about a ClojureScript REPL's missing requirements.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Fix `cider-test-ediff` opening two empty buffers for a failed comparison of strings, numbers or collections of different kinds.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Make `cider-profile-clear` confirm that it cleared the data, and `cider-profile-toggle` say when the var is missing or isn't a function.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Show traced calls that throw in the `*cider-trace*` buffer, where their call lines were left without a result.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Show the error when the `ns` form evaluated ahead of a buffer's first evaluation fails, and try it again next time, instead of leaving the evaluated form to fail on a missing alias.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Make `cider-eval-last-sexp-and-replace` evaluate the form once instead of twice, and leave it in place when its evaluation fails.
- [#4237](https://github.com/clojure-emacs/cider/pull/4237): Limit `cider-apropos` to the namespace it was given, which the search had stopped honoring, and make `xref-find-apropos` search every namespace and ignore case.
- [#4233](https://github.com/clojure-emacs/cider/issues/4233): Fix Emacs hanging in font-lock in `clojure-ts-mode` on a binding form like `(ns ...)` inside a docstring. Dynamic font-lock now skips binding forms inside strings and comments.
- [#4234](https://github.com/clojure-emacs/cider/issues/4234): Fix the ClojureDocs commands of the doc buffer finding nothing for a symbol looked up through an alias, like `str/split`.
- [#2874](https://github.com/clojure-emacs/cider/issues/2874): Fix `cider-clojuredocs-web` opening a page that doesn't exist from a ClojureScript buffer: a `cljs.` namespace, like `cljs.core`, now leads to the page of its Clojure counterpart.
- [#4214](https://github.com/clojure-emacs/cider/issues/4214): Fix the evaluation commands doing nothing, with a spinner that never stops, when the session has no REPL for the buffer: a ClojureScript buffer with only a Clojure REPL, or a ClojureScript REPL that isn't ready yet; they now say so.
- [#4209](https://github.com/clojure-emacs/cider/issues/4209): Recognize Babashka 1.13.221+ as Babashka, not JVM Clojure, now that it reports a Clojure version too; connecting to it ran the cider-nrepl checks and setup and failed with an error about `cider/init-debugger`.
- [#4224](https://github.com/clojure-emacs/cider/issues/4224): Fix eldoc showing `.nil: ()` for a symbol cider-nrepl knows nothing about (a local, a typo), where it now shows nothing, or the arglists of the enclosing function.
- [#4226](https://github.com/clojure-emacs/cider/pull/4226): Fix the conversion of modern `:style/indent` specs for `clojure-mode` and `clojure-ts-mode`, where an `:inner` rule with a position but no `:block` rule, like `[[:inner 1 0]]`, broke indentation and `[:inner 0]` next to a `:block` rule indented the arguments instead.
- [#4219](https://github.com/clojure-emacs/cider/pull/4219): Name only the op in the error a timed-out sync request gives, instead of the whole request, which could carry a whole file.
- [#4203](https://github.com/clojure-emacs/cider/issues/4203): Make `RET` in the REPL hold back unbalanced maps, vectors, sets, reader conditionals, namespaced maps and metadata-prefixed forms (e.g. `{:a 1`, `[1 2`, `#{1`, `#?(:clj 1`, `#:a{:b 1`, `^{:x 1} [a`) like it does unbalanced lists, instead of sending them to fail with an EOF reader error; extra closing `]` and `}` are tolerated like extra `)`.
- [#4212](https://github.com/clojure-emacs/cider/pull/4212): Finish setting up connections to servers without cider-nrepl (e.g. a plain nREPL server or Babashka), where the attempt to start the debugger stopped `cider-connected-hook`, `cider-repl-init-function` and `cider-auto-mode` from running.
- [#4211](https://github.com/clojure-emacs/cider/pull/4211): Bump the injected `piggieback` to [0.8.0](https://github.com/nrepl/piggieback/blob/0.8.0/CHANGES.md#080-2026-10-08), fixing `:cljs/quit`, which left the REPL stuck in ClojureScript mode, and keeping the `cljs-repl` options (e.g. `:warnings`) and the bindings tools like figwheel-main set up around it in effect for every evaluation.
- [#4210](https://github.com/clojure-emacs/cider/pull/4210): Bump the injected `piggieback` to [0.7.1](https://github.com/nrepl/piggieback/blob/0.7.1/CHANGES.md#071-2026-10-07), fixing `cider-load-buffer` and `cider-load-file` in ClojureScript, which failed with "No such namespace" when the code required a foreign lib such as a cljsjs package.
- [#4206](https://github.com/clojure-emacs/cider/pull/4206): Stop the test report from echoing "Mark set" for every expected and actual value it renders.
- [#4205](https://github.com/clojure-emacs/cider/pull/4205): Fix the "not known to be defined" warnings native compilation reported, and the `cider-test-menu` selectors, the `cider-start-menu` edit-command option and the `cider-doctor` version fallback that didn't work in natively compiled builds.
- [#4182](https://github.com/clojure-emacs/cider/issues/4182): Stop the server-output subscription made on connect from overwriting the `cider-eval-register` register (`e` by default) with an empty string.
- [#4154](https://github.com/clojure-emacs/cider/issues/4154): Keep word motion and `isearch-yank-word-or-char` working in REPL output: only the delimiters in output get the sexp-neutralizing punctuation syntax now, not every character, so `M-f`/`M-b` no longer jump over a whole output block.
- [#4188](https://github.com/clojure-emacs/cider/pull/4188): Fix the `cider-connect` port suggestions taken from open REPL buffers coming out with a quoted port (`proj:"1234"`), which was the default answer outside a project and made the connection go to port 0.
- [#4180](https://github.com/clojure-emacs/cider/pull/4180): Accept a `:port` given as a number, not just a string, in `cider-connect` and friends: the two spellings are now stored the same way, so a connection made with one is recognized when looked up with the other.
- [#4172](https://github.com/clojure-emacs/cider/pull/4172): Stop treating the text of a line comment as code: with point in or after a comment, `cider-eval-last-sexp` and friends now target the form preceding the comment (or a commented-out form that ends right before point, as in `;; (+ 1 2)`), and the in-place macroexpansion commands no longer overwrite the comment with an expansion.
- [#4158](https://github.com/clojure-emacs/cider/pull/4158): Detect running `lein trampoline` REPLs in `cider-connect`'s port suggestions (the trampolined JVM has no "leiningen" marker for the process scan to find), and don't miss REPLs running without a controlling terminal.
- [#4158](https://github.com/clojure-emacs/cider/pull/4158): Stop discarding `.nrepl-port` files on systems without `lsof` (absence of the tool is not evidence the port is dead), and only treat listening sockets as proof of a live server.
- [#4157](https://github.com/clojure-emacs/cider/pull/4157): Show the full Clojure version in `cider-doctor` (e.g. `1.13.0-alpha6`), instead of truncating the qualifier.
- [#4155](https://github.com/clojure-emacs/cider/pull/4155): `cider-format-edn-last-sexp` now formats the sexp preceding point, as its name says, instead of the (possibly partial) sexp at point.
- [#4155](https://github.com/clojure-emacs/cider/pull/4155): `cider-sexp-at-point` treats a closing delimiter as part of the form it closes and keeps leading metadata; this fixes `cider-eval-sexp-at-point` and `cider-tap-sexp-at-point` evaluating a lone trailing atom when invoked on a closing paren.
- [#4155](https://github.com/clojure-emacs/cider/pull/4155): The point-based eval commands (`cider-eval-sexp-at-point`, `cider-eval-list-at-point` and friends) signal a proper `user-error` instead of crashing when there's no form at point.
- [#4152](https://github.com/clojure-emacs/cider/pull/4152): Stop the dynamic font-lock locals scanner from treating the default expressions in an `:or` destructuring clause (e.g. `{:keys [x] :or {x (some-default)}}`) as local variables, so references there keep their normal highlighting.
- [#4151](https://github.com/clojure-emacs/cider/pull/4151): Fix the inspector's uninteresting-values regexp (used by `cider-inspector-skip-uninteresting`) treating commas as digits, which was a `[+-.]` character range covering `,`.
- [#4150](https://github.com/clojure-emacs/cider/pull/4150): Stop dropping stray output from long-lived background processes (e.g. a `core.async` go-loop still printing under a finished eval's id): once that id is evicted from the completed-requests cache, its `out`/`err` is now routed to the REPL instead of being discarded with a "No response handler with id N found" warning.
- [#4147](https://github.com/clojure-emacs/cider/pull/4147): Fix macrostep expansion and eval-to-comment signaling `wrong-type-argument integerp` in `clojure-ts-mode` buffers on Emacs 30.1 (marker positions were passed to `indent-region`); the macrostep popup now honors `cider-preferred-clojure-mode` too.
- [#4140](https://github.com/clojure-emacs/cider/pull/4140): Fix `cider-eval-dwim` (and defun evaluation) not descending into a `(comment ...)` form in `clojure-ts-mode` buffers: it now binds `clojure-ts-toplevel-inside-comment-form` alongside the `clojure-mode` variable.
- [#4139](https://github.com/clojure-emacs/cider/pull/4139): Fix source-based find-usages (`M-?`) missing alias- and namespace-qualified references (e.g. `m/foo`), so a var used through its alias from other namespaces is now found, not just the bare occurrences in its defining namespace.
- [#4136](https://github.com/clojure-emacs/cider/pull/4136): Fix a custom ClojureScript REPL init form being sent unwrapped when it starts with a call like `(dorun ...)` or `(doseq ...)`, which the previous `(do` prefix check mistook for an existing `do` block.

## 2.0.1 (2026-07-23)

### Changes

- [#4116](https://github.com/clojure-emacs/cider/pull/4116): Bump the injected `cider-nrepl` to [0.62.2](https://github.com/clojure-emacs/cider-nrepl/blob/v0.62.2/CHANGELOG.md#0622-2026-07-18), so a dead trace/tap subscriber no longer breaks every traced evaluation, and the debugger no longer shadows the enlighten middleware's evaluator.
- [#4037](https://github.com/clojure-emacs/cider/issues/4037): Stop calling the private `sesman--linked-sessions`, using the public `sesman-sessions` API instead, so REPL font-locking doesn't break if that internal changes across `sesman` versions.

### Bugs fixed

- [#4128](https://github.com/clojure-emacs/cider/pull/4128): Fix `cider-load-buffer`/`cider-load-file` potentially freezing Emacs on a huge last-form result, by honoring the print settings (notably `cider-print-quota`) for `load-file` requests, as `eval` requests already do.
- [#4124](https://github.com/clojure-emacs/cider/pull/4124): Fix evaluation failing with "No linked CIDER sessions" after jumping to a dependency's source via `xref-find-references` (`M-?`): out-of-project reference buffers are now pinned to the originating REPL, like `xref-find-definitions` already was.
- [#4126](https://github.com/clojure-emacs/cider/pull/4126): Fix the "No REPLs in current session" errors showing an empty session name when raised in a buffer pinned to a session (e.g. a dependency's source).
- [#4120](https://github.com/clojure-emacs/cider/issues/4120): Fix evaluation, debugging and inspecting in a dependency's source buffer still erroring with "No linked CIDER sessions": `cider-ensure-session` now honors the pinned REPL (and `cider-default-session`) like the rest of the REPL resolution does, instead of only checking sesman's linked sessions.
- [#4118](https://github.com/clojure-emacs/cider/issues/4118): Fix `xref-find-definitions` (`M-.`) onto a dependency's source breaking session linking: the opened buffer is now pinned to the REPL it was navigated from, so evaluation there no longer errors with "No linked CIDER sessions".
- [#4115](https://github.com/clojure-emacs/cider/pull/4115): Fix inline macro stepping (`cider-macrostep`): pressing `e`/`RET` right after `n`/`p` now expands the operator you jumped to, instead of erroring with "No sexp before point to expand".
- [#4114](https://github.com/clojure-emacs/cider/pull/4114): Fix `cider-enlighten-mode` never lighting anything up: the `enlighten` flag was dropped from eval requests built in source buffers (a 1.22 regression), and the value overlays were discarded because enlighten events carry no source text to verify against.
- [#4111](https://github.com/clojure-emacs/cider/issues/4111): Fix the macroexpansion commands refusing to expand `let`, `fn`, `loop` and `letfn` (macros that double as special forms), restore the no-op expansion of non-macro forms (useful for normalizing reader syntax like `::auto/kw` and `#(...)`), and stop gating `cider-macroexpand-all` on the top-level operator (a fully-recursive expansion can reach macros in nested sub-forms).

## 2.0.0 (2026-07-15)

### New features

- Transient menus everywhere:
  - [#4048](https://github.com/clojure-emacs/cider/pull/4048): Each command group now opens a transient menu instead of a bare prefix keymap (`cider-eval-menu` at `C-c C-v`, `cider-doc-menu` at `C-c C-d`, and likewise for test, ns, insert, macroexpand, profile, trace and references), plus a top-level `cider-menu` dispatch; existing keybindings are preserved.
  - [#4061](https://github.com/clojure-emacs/cider/pull/4061): The jack-in/connect keybindings are a transient menu too (`cider-start-menu`, `C-c C-x`), with flags for aliases (`-a`), the ClojureScript REPL type (`-l`) and editing the command before running (`-e`) ([#3317](https://github.com/clojure-emacs/cider/issues/3317)).
  - Add a transient menu to the debugger (`cider-debug-menu`, `?` during a debug session) - its single-key commands are proper named commands now (e.g. `cider-debug-next`), so `M-x` works too - and to the inspector (`cider-inspector-menu`, `m`).
  - Add per-invocation flags to several menus: the printer (`--print-fn=`) in the pretty-print menu ([#4065](https://github.com/clojure-emacs/cider/pull/4065)), test selectors (`--include=`/`--exclude=`) in the test menu ([#4063](https://github.com/clojure-emacs/cider/pull/4063)), refresh modes (`--all`/`--clear`/`--inhibit-fns`) in the ns menu and expansion display (`--ns=`/`--meta`) in the macroexpand menu ([#4062](https://github.com/clojure-emacs/cider/pull/4062)).
- Rich content in evaluation results:
  - [#2476](https://github.com/clojure-emacs/cider/issues/2476): Interactive evaluations now honor content types too: a result carrying rich content (e.g. an image) renders per the new `cider-eval-rich-content-destination` - `inline` (the default, in the result overlay at point), `repl`, `popup` or `nil` (plain values, the previous behavior).
  - Render fetched `text/html` content as formatted text (via `shr`), and make an external-content result's URL a clickable link; remote images inside that HTML are never fetched, so rendering a result never makes a network request on its own.
- New code-exploration commands under `C-c C-w`, presented as expandable trees:
  - [#3995](https://github.com/clojure-emacs/cider/pull/3995): `cider-who-calls` (`c`) and `cider-who-is-called` (`d`), SLIME-style browsers for a function's callers and callees.
  - [#3997](https://github.com/clojure-emacs/cider/pull/3997), [#3998](https://github.com/clojure-emacs/cider/pull/3998), [#4000](https://github.com/clojure-emacs/cider/pull/4000), [#4001](https://github.com/clojure-emacs/cider/pull/4001): `cider-who-implements` (`i`), browsing a protocol's implementing types (inline `defrecord`/`deftype` included) or a multimethod's dispatch values, with jumps to each implementation's source.
  - [#3999](https://github.com/clojure-emacs/cider/pull/3999): `cider-type-protocols` (`t`), listing the protocols a type implements, and `cider-protocols-with-method` (`p`), listing the protocols that declare a given method.
  - [#3996](https://github.com/clojure-emacs/cider/pull/3996): `cider-who-macroexpands` (`m`), finding a macro's use sites by searching the project's source.
- [#3994](https://github.com/clojure-emacs/cider/pull/3994): `xref-find-references` (`M-?`) now finds references by searching the project's source files, covering code that hasn't been loaded into the REPL yet (configurable via `cider-xref-references-mode`).
- Tracing and enlighten:
  - [#3990](https://github.com/clojure-emacs/cider/pull/3990), [#3992](https://github.com/clojure-emacs/cider/pull/3992), [#3993](https://github.com/clojure-emacs/cider/pull/3993): Add `cider-trace`, a dedicated buffer that streams the calls and return values of traced functions live (instead of interleaving them into the REPL), with foldable calls, `n`/`p` navigation and jump-to-definition.
  - [#3989](https://github.com/clojure-emacs/cider/pull/3989): Add `cider-list-traced` to show what's currently traced and `cider-untrace-all` to clear all tracing at once.
  - [#3988](https://github.com/clojure-emacs/cider/pull/3988), [#3991](https://github.com/clojure-emacs/cider/pull/3991): Add `cider-enlighten-defun-at-point` (enlighten a single form without the global mode), `cider-enlighten-clear` and `cider-enlighten-stop` (turn enlightenment off at once).
- Inline macro stepping ([#3970](https://github.com/clojure-emacs/cider/pull/3970), [#3976](https://github.com/clojure-emacs/cider/pull/3976), [#3977](https://github.com/clojure-emacs/cider/pull/3977), [#3978](https://github.com/clojure-emacs/cider/pull/3978), [#3985](https://github.com/clojure-emacs/cider/pull/3985)): add `cider-macrostep-expand` (`cider-macrostep-mode`), expanding macros in place step by step, with the further-expandable sub-forms highlighted, gensyms colorized, full expansion in one step (`a`) and a popup-buffer variant (`cider-macrostep-expand-in-buffer`).
- Eval-to-comment improvements:
  - [#3965](https://github.com/clojure-emacs/cider/pull/3965): Add `cider-send-to-comment` (`C-c C-j c`), copying the form at point into the namespace's rich `comment` block, and `cider-jump-to-comment` (`C-c C-j v`) to visit it.
  - [#3964](https://github.com/clojure-emacs/cider/pull/3964): Add `cider-comment-style` (`line`, `discard` or `comment`) to control how the inserted results are formatted.
  - [#4018](https://github.com/clojure-emacs/cider/pull/4018): Successive eval-to-comment calls now update the inserted result in place instead of stacking stale ones.
- [#4044](https://github.com/clojure-emacs/cider/pull/4044), [#4045](https://github.com/clojure-emacs/cider/pull/4045): Add `cider-tap`, a buffer that streams the values sent to `tap>` and lets you inspect them with `RET` (ClojureScript taps stream too, but aren't inspectable).
- [#4094](https://github.com/clojure-emacs/cider/pull/4094): Add `cider-doctor`, which checks your Emacs setup (and the active nREPL session, if any) for common problems and shows a copy-pasteable report.
- Add an `orchard` value for `cider-print-fn`, selecting cider-nrepl's `orchard.pp`-backed pretty-printer - significantly faster than the default `clojure.pprint` and it doesn't realize lazy seqs while printing.
- [#4108](https://github.com/clojure-emacs/cider/pull/4108): `C-c C-d` at the stdin prompt sends end-of-input, so code reading to EOF can be satisfied interactively instead of only by interrupting the evaluation.
- [#4026](https://github.com/clojure-emacs/cider/pull/4026): Run ClojureScript tests (asynchronous ones included) with the regular test commands when a ClojureScript REPL is active, instead of refusing them.
- [#4025](https://github.com/clojure-emacs/cider/pull/4025): Mark each `deftest` with a green (passed) or red (failed) fringe indicator after a test run; `cider-fringe-indicators` now also accepts a list of kinds (`eval`, `test`) ([#3721](https://github.com/clojure-emacs/cider/issues/3721)).
- [#3973](https://github.com/clojure-emacs/cider/pull/3973), [#3980](https://github.com/clojure-emacs/cider/pull/3980): Indicate namespace load-state: a mode-line (and optional fringe) marker when the buffer's namespace isn't loaded into the REPL or is stale (`cider-ns-load-state-display`), and per-form fringe markers that turn amber when an evaluated form is edited (`cider-mark-stale-after-edit`); the load, reload and refresh commands all keep them in sync.
- [#4023](https://github.com/clojure-emacs/cider/pull/4023): `cider-auto-inspect-after-eval` now accepts `interactive`, `repl` or `all`, so a visible inspector can also be refreshed after REPL evaluations ([#3636](https://github.com/clojure-emacs/cider/issues/3636)).
- [#4057](https://github.com/clojure-emacs/cider/pull/4057): Show an animated spinner overlay at the form being evaluated instead of the mode-line spinner, when result overlays are enabled ([#3516](https://github.com/clojure-emacs/cider/issues/3516)).
- [#4060](https://github.com/clojure-emacs/cider/pull/4060): Hint at jack-in time when no Clojure CLI aliases are set, so newcomers discover aliases like `:dev`/`:test`; set `cider-clojure-cli-aliases` to `:nil-no-warn` to silence it ([#3317](https://github.com/clojure-emacs/cider/issues/3317)).
- [#4055](https://github.com/clojure-emacs/cider/pull/4055): Add `cider-clojure-cli-powershell-options` to pass extra options to the PowerShell executable used for jack-in on Windows ([#2879](https://github.com/clojure-emacs/cider/issues/2879)).
- [#4004](https://github.com/clojure-emacs/cider/pull/4004): Add `cider-browse-spec-tree`, which browses a spec and the specs it references as an expandable tree.
- [#3969](https://github.com/clojure-emacs/cider/pull/3969): Show ClojureDocs examples inline in the `*cider-doc*` buffer (`e` to toggle, `cider-doc-show-clojuredocs-examples` to always show them).
- [#3963](https://github.com/clojure-emacs/cider/pull/3963): Attach `cider-scratch` buffers to a specific session (one scratchpad per session), with a configurable eval destination.
- [#3966](https://github.com/clojure-emacs/cider/pull/3966): Add `cider-set-eval-destination` and `cider-cycle-eval-destination` (`C-c C-M-d`) to override, per buffer, which REPL type evaluations dispatch to.

### Bugs fixed

- [#4107](https://github.com/clojure-emacs/cider/pull/4107): Route stdin input (and a cancel's interrupt) to the exact connection that requested it, so reads no longer misroute when several connections are active.
- [#4106](https://github.com/clojure-emacs/cider/pull/4106): Cancelling a stdin prompt now interrupts the evaluation, instead of sending a value nREPL treated as EOF and letting the evaluation continue.
- [#4093](https://github.com/clojure-emacs/cider/pull/4093): Fix a crash (`wrong-type-argument stringp nil`) when a REPL result is truncated by the print middleware.
- [#4089](https://github.com/clojure-emacs/cider/issues/4089): Fix `cider-macroexpand-undo` failing with a read-only error in the macroexpansion buffer.
- [#4085](https://github.com/clojure-emacs/cider/pull/4085): Resolve unqualified ClojureScript core vars (e.g. their indentation metadata) against `cljs.core` in a cljs REPL, and make a prefix argument to `cider-find-keyword` invert `cider-prompt-for-symbol` like the sibling find commands.
- [#4084](https://github.com/clojure-emacs/cider/pull/4084): A batch of nREPL-layer fixes: `nrepl-dict-merge` no longer mutates a shared literal when its first argument is nil, `nrepl-notify` no longer treats a notification's text as a format string, sync-request callbacks are reaped on `abort-on-input`/timeout exits (fixing a slow memory leak on the eldoc/completion path), `cider-find-keyword` errors cleanly when there is no keyword at point, and a missing server-side log appender is recreated after a REPL restart.
- [#4083](https://github.com/clojure-emacs/cider/pull/4083): Split the classpath on the platform path separator (fixing `cider-classpath` on Windows), stop `cider-format-region`/`cider-format-defun` from corrupting multi-line string and regex literals when the region starts at a non-zero column, make `cider-profile-toggle` honor its prefix argument, and signal a clear error when `cider-apropos` is used in a ClojureScript context.
- [#4082](https://github.com/clojure-emacs/cider/pull/4082): Render a stack frame's `ns/fn` when it carries them (e.g. ClojureScript frames) instead of degrading to `nil/nil` ([#4043](https://github.com/clojure-emacs/cider/issues/4043)).
- [#4081](https://github.com/clojure-emacs/cider/pull/4081): Make `cider-stacktrace-suppressed-errors` customizable again and stop the stacktrace renderer from leaving a stray `fill-prefix` in the `*cider-error*` buffer.
- [#4078](https://github.com/clojure-emacs/cider/issues/4078): Fix the menu-bar showing a duplicated "CIDER" menu when `cider-mode` is active.
- Debugger fixes: the `O` (force step-out) key no longer aborts the session with an error, and the menu-bar menu advertises the right key for "Inject value" plus the missing stepping/stacktrace/trace entries.
- Fix `cider-log-kill-appender`'s confirmation message, which had the appender and framework names swapped.
- [#4066](https://github.com/clojure-emacs/cider/pull/4066): Jump to the actual source when clicking a stack frame for a top-level anonymous function (the `deftest` shape), instead of landing in `clojure.core/fn` ([#3157](https://github.com/clojure-emacs/cider/issues/3157)).
- [#4058](https://github.com/clojure-emacs/cider/pull/4058): Signal a helpful error when `cider-javadoc` gets an unresolvable Javadoc URL from the middleware, instead of silently doing nothing ([#2969](https://github.com/clojure-emacs/cider/issues/2969)).
- [#4054](https://github.com/clojure-emacs/cider/pull/4054): Interrupt every REPL an evaluation was dispatched to - in a `.cljc` buffer `cider-interrupt` previously interrupted only one of the two ([#4036](https://github.com/clojure-emacs/cider/issues/4036)).
- [#4053](https://github.com/clojure-emacs/cider/pull/4053): Restore point to the place a debug session was started from when quitting with `q` ([#1595](https://github.com/clojure-emacs/cider/issues/1595)).
- [#4049](https://github.com/clojure-emacs/cider/pull/4049): Font-lock streamed REPL results as a whole instead of per chunk, so values split across chunks are highlighted correctly ([nREPL #445](https://github.com/nrepl/nrepl/issues/445)).
- [#4038](https://github.com/clojure-emacs/cider/pull/4038): SSH tunneling now forwards a free local port (with readiness detected by probing it, bounded by the new `nrepl-ssh-tunnel-timeout`), so remote REPLs sharing a port no longer collide on localhost ([#3730](https://github.com/clojure-emacs/cider/issues/3730), [#3561](https://github.com/clojure-emacs/cider/issues/3561), [#3085](https://github.com/clojure-emacs/cider/issues/3085)).
- [#4026](https://github.com/clojure-emacs/cider/pull/4026): `cider-macroexpand-1` and friends now work in ClojureScript for user-defined macros ([#2099](https://github.com/clojure-emacs/cider/issues/2099)).
- [#4016](https://github.com/clojure-emacs/cider/pull/4016): Show the REPL prompt right away when a server (e.g. jank) sends `value` and `("done")` in the same response ([#3869](https://github.com/clojure-emacs/cider/issues/3869)).
- [#4019](https://github.com/clojure-emacs/cider/pull/4019): Stop the local-variable font-locking from mistaking a `def`'s value for an arglist (`cider-locals` false positives) ([#3657](https://github.com/clojure-emacs/cider/issues/3657)).
- [#4021](https://github.com/clojure-emacs/cider/pull/4021): Stop unbalanced parentheses in REPL output from breaking sexp navigation and paredit in the REPL buffer ([#3102](https://github.com/clojure-emacs/cider/issues/3102)).
- [#4020](https://github.com/clojure-emacs/cider/pull/4020): Show an error instead of failing silently when an interactive evaluation command is used with no REPL connected ([#3028](https://github.com/clojure-emacs/cider/issues/3028)).
- [#4006](https://github.com/clojure-emacs/cider/pull/4006): Fix a doubled colon in the jack-in command when both `cider-clojure-cli-global-aliases` and `cider-clojure-cli-aliases` are set in the documented `:foo:bar` form.
- [#3971](https://github.com/clojure-emacs/cider/pull/3971): Fix `cider-macroexpand-again` (`g` in the macroexpansion buffer) to actually re-expand the form instead of redisplaying the original input.
- [#3986](https://github.com/clojure-emacs/cider/pull/3986): Signal a `user-error` when a var to trace isn't found or isn't traceable, so the failure no longer triggers a backtrace under `debug-on-error`.
- [#4018](https://github.com/clojure-emacs/cider/pull/4018): Fix interleaving of value and stderr output in `cider-eval-pprint-with-multiline-comment-handler`.

### Changes

- [#4002](https://github.com/clojure-emacs/cider/pull/4002), [#4050](https://github.com/clojure-emacs/cider/pull/4050): Bump the injected `cider-nrepl` from 0.59.0 to [0.62.1](https://github.com/clojure-emacs/cider-nrepl/blob/v0.62.1/CHANGELOG.md#0621-2026-07-15) (and `piggieback` to 0.7.0); besides backing many of the features above, the new middleware honors the project's cljfmt configuration when formatting and carries a batch of debugger fixes.
- Enable rich content in the REPL by default (`cider-repl-use-content-types` is now `t`): image results render inline, and external content (files, URLs) renders a `[show content]` button that fetches only on demand - the automatic fetching that got the feature disabled back in 0.25 ([#2825](https://github.com/clojure-emacs/cider/issues/2825)) is gone, and the server side is hardened in `cider-nrepl` 0.62.
- [#4092](https://github.com/clojure-emacs/cider/pull/4092), [#4093](https://github.com/clojure-emacs/cider/pull/4093): Clean up the REPL's keybindings: the source-buffer eval keys no longer run the source-buffer eval path there (`C-x C-e` is a no-op at the REPL; evaluate at the prompt instead), `C-c M-m` now opens the macroexpand menu (matching `cider-mode`), and `C-c C-r` no longer injects clojure-mode's source-editing refactor map.
- Renames and consolidations (in all cases the old names keep working as obsolete aliases):
  - [#4052](https://github.com/clojure-emacs/cider/pull/4052): The inline evaluation-result options become a consistent `cider-eval-result-*` family: `cider-use-overlays` -> `cider-eval-result-display`, `cider-result-overlay-position` -> `cider-eval-result-position`, `cider-result-use-clojure-font-lock`/`cider-overlays-use-font-lock` -> `cider-eval-result-font-lock`, `cider-interactive-eval-output-destination` -> `cider-eval-output-destination`, and `cider-use-fringe-indicators` -> `cider-fringe-indicators`.
  - Consolidate the per-buffer auto-select options (`cider-auto-select-error-buffer` and friends) into a single `cider-auto-select-buffer`, which can be `t`, `nil` or a list of the popup buffers to select (e.g. `'(error inspector)`).
  - Rename the REPL history browser from `cider-repl-history` to `cider-history` (command, mode and options), so its names no longer clash with the REPL's unrelated input-history settings.
  - Rename `cider-log-buffer-clear-p` to `cider-log-buffer-has-content-p` - the old name read as the opposite of its behavior.
  - [#4035](https://github.com/clojure-emacs/cider/pull/4035): Rename `cider-ensure-connected` to `cider-ensure-session`.
  - [#4033](https://github.com/clojure-emacs/cider/pull/4033): Deprecate the legacy connection-named aliases (`cider-current-connection`, `cider-connections`, `cider-map-connections`, `cider-connection-type-for-buffer`) in favor of their `cider-repl` counterparts.
  - [#4029](https://github.com/clojure-emacs/cider/pull/4029): Deprecate the positional request APIs in favor of their keyword-argument counterparts (`cider-nrepl-send-sync-request` -> `cider-nrepl-sync-request`, `cider-nrepl-request:eval` -> `cider-nrepl-send-eval-request`, and the `nrepl-` equivalents).
  - [#4028](https://github.com/clojure-emacs/cider/pull/4028): Deprecate `cider-ensure-op-supported`; op support is now enforced automatically by the nREPL senders.
- [#4081](https://github.com/clojure-emacs/cider/pull/4081): Remove the long-obsolete (no-op since 1.18) `cider-stacktrace-analyze-at-point` and `cider-stacktrace-analyze-in-region` commands.
- Quieter REPL startup ([#3983](https://github.com/clojure-emacs/cider/pull/3983), [#3984](https://github.com/clojure-emacs/cider/pull/3984)): the long welcome banner and the echoed jack-in command/ClojureScript init form are gone, replaced by a one-line hint; the details are available on demand via `cider-repl-help` (`C-c C-h`, or the `,refcard` REPL shortcut) and `cider-repl-describe-startup` (`,startup`).
- [#3982](https://github.com/clojure-emacs/cider/pull/3982): Warn (once per session) when a deprecated CIDER keybinding is used, starting with the REPL-only jack-in/connect keys superseded back in 0.18; see `cider-warn-on-deprecated-keybindings` and `M-x cider-list-deprecated-keybindings`.
- Bump the default `cider-repl-history-size` from 500 to 5000.
- Color the nREPL messages buffer with customizable faces (`nrepl-message-faces`, with light- and dark-background variants) instead of a hardcoded color list; `nrepl-message-colors` is now obsolete, but still takes precedence when customized.
- [#4059](https://github.com/clojure-emacs/cider/pull/4059): Use the public `sesman-sessions` (via `cider-sessions`) instead of a private sesman function in `cider-debug-sesman-friendly-session-p` ([#4037](https://github.com/clojure-emacs/cider/issues/4037)).
- [#4056](https://github.com/clojure-emacs/cider/pull/4056): Show the interactive-evaluation spinner in the buffer you evaluated from, instead of always in the REPL buffer ([#3516](https://github.com/clojure-emacs/cider/issues/3516)).
- [#4047](https://github.com/clojure-emacs/cider/pull/4047): Render the doc buffer's "See also" section as a bulleted list, matching the ClojureDocs buffer.
- [#4046](https://github.com/clojure-emacs/cider/pull/4046): Make eldoc asynchronous - the arglist/var lookup no longer blocks Emacs as you move the cursor - and decline the eldoc slot when CIDER has nothing, so other sources (e.g. clojure-lsp) compose cleanly.
- [#4026](https://github.com/clojure-emacs/cider/pull/4026): Show a clear message when a Clojure-only operation (apropos, xref, trace, profile, refresh, reload, undef, spec) is invoked under a ClojureScript REPL, instead of failing confusingly ([#2198](https://github.com/clojure-emacs/cider/issues/2198)).
- [#4022](https://github.com/clojure-emacs/cider/pull/4022): `cider-inspect-last-sexp` now inspects the tagged class when point is on a type tag (e.g. `^String`) ([#3679](https://github.com/clojure-emacs/cider/issues/3679)).
- [#4024](https://github.com/clojure-emacs/cider/pull/4024): The `*cider-ns-refresh-log*` buffer now supports `r`/`g`/`C-c M-n r` to re-run the refresh from within it ([#2798](https://github.com/clojure-emacs/cider/issues/2798)).
- [#4005](https://github.com/clojure-emacs/cider/pull/4005): Render the namespace browser (`cider-browse-ns`) on the `cider-tree-view` widget: groups are foldable with `TAB`, and `n`/`p` move between entries.
- [#4003](https://github.com/clojure-emacs/cider/pull/4003): Turn `C-c M-m` into a prefix map (`cider-macroexpand-map`) grouping all the macro-expanding commands; `cider-macroexpand-all` thus moves from `C-c M-m` to `C-c M-m a`, while `C-c C-m` still runs `macroexpand-1` directly.
- Macroexpansion buffer polish ([#3971](https://github.com/clojure-emacs/cider/pull/3971), [#3972](https://github.com/clojure-emacs/cider/pull/3972)): `n`/`t` cycle namespace display and toggle metadata in place, a header line shows the active expander and options, expansions briefly pulse, and expanding a special form, non-macro or unresolved symbol reports a helpful message instead of silently doing nothing.
- [#3979](https://github.com/clojure-emacs/cider/pull/3979): Give `cider-find-var`, `cider-doc`, the ClojureDocs commands and the xref/browse-ns commands actionable resolution hints, telling an unloaded namespace (evaluate the buffer first) apart from a genuinely unresolved symbol.
- Cheatsheet refresh ([#3967](https://github.com/clojure-emacs/cider/pull/3967), [#3968](https://github.com/clojure-emacs/cider/pull/3968)): add the functions introduced since Clojure 1.11, a dedicated `cider-cheatsheet-mode` with fontified section headers and `TAB`/`S-TAB` navigation, and a menu plus per-var keys for docs and ClojureDocs.

## 1.22.2 (2026-06-17)

### Bugs fixed

- [#3958](https://github.com/clojure-emacs/cider/pull/3958): Fix `cider-stacktrace` crashing on ClojureScript errors whose cause has no exception class.
- [#3959](https://github.com/clojure-emacs/cider/pull/3959): Emit stdout (e.g. the `time` macro's "Elapsed time" line) when pretty-printing an eval result to a comment.
- [#3960](https://github.com/clojure-emacs/cider/pull/3960): Browse single-segment namespaces (e.g. `user`) from `cider-browse-ns-all` instead of opening their docs.
- [#3961](https://github.com/clojure-emacs/cider/pull/3961): Recognize `?` and `!` in symbols for `cider-find-dwim` (e.g. `teardown!`).

### Changes

- [#3919](https://github.com/clojure-emacs/cider/issues/3919): Rename the `cider-jack-in-tools` registry key `:universal-prefix-arg` to `:dispatch-prefix-arg`, to avoid clashing with the Emacs universal-argument (`C-u`) terminology.

## 1.22.1 (2026-06-16)

No user-visible changes. This release was done solely to fix a problem with the docs site.

## 1.22.0 (2026-06-16)

### New features

- [#3645](https://github.com/clojure-emacs/cider/issues/3645): Show a spinner in the mode line while tests are running.
- [#3865](https://github.com/clojure-emacs/cider/pull/3865): Add default session feature to bypass sesman's project-based dispatch (`cider-set-default-session`, `cider-clear-default-session`).
- [#3930](https://github.com/clojure-emacs/cider/pull/3930): Inspector: add help message with keybindings.
- [#3884](https://github.com/clojure-emacs/cider/pull/3884): Introduce `cider-jack-in-tools` and `cider-register-jack-in-tool` so third-party packages can register new project tools for `cider-jack-in` and `cider-jack-in-universal`.
- [#3888](https://github.com/clojure-emacs/cider/pull/3888): Cache the result of `cider--running-nrepl-paths` (used by `cider-locate-running-nrepl-ports`) for `cider-running-nrepl-paths-cache-ttl` seconds (default 5). Repeated `cider-connect` completions no longer re-spawn a fresh round of `ps`/`lsof` subprocesses each time. `cider-clear-running-nrepl-paths-cache` discards the cache on demand.
- [#3890](https://github.com/clojure-emacs/cider/pull/3890): New `nrepl-make-eval-handler` with a keyword-arg API:
  - Keyword slots: `:on-value`, `:on-stdout`, `:on-stderr`, `:on-done`, `:on-eval-error`, `:on-content-type`, `:on-truncated`.
  - Sub-handlers no longer take a buffer argument; they close over whatever they need.
  - `nrepl-make-response-handler`, the legacy 7-positional-arg form, is preserved as an obsolete shim that adapts the old `(buffer x)` lambdas to the new `(x)` lambdas, so existing extensions keep working.
- [#3929](https://github.com/clojure-emacs/cider/pull/3929): Keyword-argument forms for several low-level request APIs, so callers no longer pad arguments with `nil` to reach a later one.  In every case the legacy positional function is kept as a thin shim that delegates to the new one, so existing callers (including third-party packages) keep working unchanged:
  - Eval requests: `nrepl-send-eval-request` (shim: `nrepl-request:eval`) and `cider-nrepl-send-eval-request` (shim: `cider-nrepl-request:eval`), with `:ns`, `:line`, `:column`, `:additional-params`, plus `:tooling` at the nREPL level and `:connection` at the CIDER level.
  - Sync requests: `nrepl-sync-request` (shim: `nrepl-send-sync-request`) and `cider-nrepl-sync-request` (shim: `cider-nrepl-send-sync-request`), with `:abort-on-input`, `:tooling`/`:connection`, and `:callback`.
  - Op helpers: `cider-info-request` (shim: `cider-sync-request:info`), `cider-eldoc-request` (shim: `cider-sync-request:eldoc`), `cider-apropos-request` (shim: `cider-sync-request:apropos`), and `cider-load-file-request` (shim: `cider-request:load-file`).
- [#3921](https://github.com/clojure-emacs/cider/pull/3921): New `cider-repl-history-doctor` command: walks `cider-repl-input-history` looking for entries whose parens don't balance under Clojure syntax, shows each in a side buffer, and asks whether to delete it.  When done, rewrites `cider-repl-history-file` if one is configured.  Useful for cleaning up history after a typo got committed that breaks `cider-repl-history` rendering (see [#3915](https://github.com/clojure-emacs/cider/issues/3915)).
- [#3926](https://github.com/clojure-emacs/cider/pull/3926): Recognize [let-go](https://github.com/nooga/let-go) (a Clojure dialect implemented in Go) as a known nREPL runtime.  `cider-runtime` returns `let-go` for these connections and the connection info line shows the runtime version, e.g. `CLJ project@localhost:2137 (let-go 1.0)`.
- [#3892](https://github.com/clojure-emacs/cider/pull/3892): Decouple the nREPL transport layer from CIDER's UI layer (closes [#1099](https://github.com/clojure-emacs/cider/issues/1099)):
  - `nrepl-make-eval-handler` is now CIDER-agnostic. It no longer references `nrepl-namespace-handler-function`, `nrepl-err-handler-function`, `nrepl-need-input-handler-function`, or any hardcoded UI strings.
  - New `:on-ns` and `:on-status` keyword slots let any consumer wire up their own namespace tracking and status handling.
  - The editor-level `cider-make-eval-handler` wraps it with CIDER's UI behavior (ns tracking, default error handler, need-input prompt, "Evaluation interrupted." / "Namespace not found." messages). In-tree callers all use it.
- [#3927](https://github.com/clojure-emacs/cider/pull/3927): New nREPL message log commands: `nrepl-show-messages` pops up the messages buffer (prompting when there are multiple connections), and `c` in `nrepl-messages-mode` runs the new `nrepl-clear-messages` to wipe the buffer. Auto-follow on new entries now leaves windows alone if you've scrolled back to read history; only windows already at end-of-buffer get scrolled to the latest message.

### New features

- `cider-eval-commands-map` (`C-c C-v` prefix) now binds five eval commands that previously had no entry under the prefix:
  - `cider-eval-last-sexp-to-repl` (`j`/`C-j`)
  - `cider-eval-print-last-sexp` (`p`/`C-p`)
  - `cider-read-and-eval` (`:`)
  - `cider-eval-defun-to-comment` (`;`)
  - `cider-pprint-eval-last-sexp-to-repl` (`f j e`)

### Bugs fixed

- [#3937](https://github.com/clojure-emacs/cider/pull/3937): `cider-find-keyword` no longer opens the result in another window on a single prefix argument; only `-` or a double prefix does, matching the other `cider-find-*` commands.
- [#3938](https://github.com/clojure-emacs/cider/pull/3938): Disabling `cider-mode` now removes its reader-conditional font-lock keywords instead of re-adding them, so fontification no longer lingers and repeated toggling no longer stacks duplicate keywords.
- [#3939](https://github.com/clojure-emacs/cider/pull/3939): Fix the malformed Clojure Interaction mode menu, where "Eval and print last sexp" rendered as an empty submenu instead of a working command.
- [#3941](https://github.com/clojure-emacs/cider/pull/3941): REPL history insertion with the mouse no longer risks inserting the wrong entry; the overlay lookup now honors the clicked position instead of point.
- [#3942](https://github.com/clojure-emacs/cider/pull/3942): `cider-log`: apply the consumer's own filters when initializing a session, fix the broken `cider-log-info` autoload, and honor a caller-supplied logger prompt.
- [#3953](https://github.com/clojure-emacs/cider/pull/3953): Fix the cider-debug "Forced move out of sexp" menu entry erroring with a void variable, and an off-by-one in the cider-xref no-backing-file references fallback.
- [#3933](https://github.com/clojure-emacs/cider/issues/3933): Fix severe editor lag in Clojure buffers when no REPL is linked.  Friendly-session matching no longer scans the project classpath (or the buffer's namespace) on every redisplay; it now just checks whether the buffer's file is under a session's project directory.  Dependency sources jumped to via `cider-find-var` are pinned to their originating session instead.
- `cider-browse-spec-mode`, `cider-browse-spec-view-mode`, and `cider-browse-spec-example-mode` each have an `easy-menu` now, exposing the drill/browse-all/generate-example commands that previously had no menu affordance.
- `cider-repl-history-mode` now has an `easy-menu` ("REPL History") covering insert, navigation, search/filter, refresh/delete/undo, and quit.
- `cider-log-mode` now has an `easy-menu` ("CIDER Log") covering event inspect/print, navigation, and the framework/appender/consumer/event management commands previously only reachable via the `C-c M-l` prefix.
- `cider-macroexpansion-mode`, `cider-repl-history-mode`, and `cider--debug-mode` docstrings now include `\\{...-map}`, so `C-h m` (`describe-mode`) lists the active key bindings instead of just a one-line description.
- `cider-repl-mode-menu` now lists `cider-repl-history` ("Browse REPL input history", `C-c M-p`) alongside the other Browse entries.
- `cider-test-menu` now lists `cider-test-rerun-test` ("Rerun the last test", `a`/`C-a` in `cider-test-commands-map`) and `cider-test-toggle-fail-fast` (rendered as a `:style toggle` reflecting `cider-test-fail-fast`).
- `cider-browse-ns-mode-menu` now lists "Operate at point" (`RET`) and dedicated "Filter" and "Group by" submenus that expose the `h p/t/m/f/v` and `g t/v` chords.  Previously the menu showed only 3 of the 11+ bound commands.
- `cider-inspector-mode-menu` now exposes the inspector's full command surface: sibling navigation, max-nested-depth, the three view toggles (pretty-print / sort-maps / only-diff, rendered as `:style toggle`), the object/normal view toggle, tap/print/analytics, and `cider-inspect-expr-from-inspector`.  Previously ~13 bound commands were menu-invisible.
- `cider-mode-eval-menu` now lists `cider-pprint-eval-defun-at-point` ("Eval top-level sexp in popup buffer", `C-c C-f`), `cider-read-and-eval` (`C-c M-:`), `cider-undef` (`C-c C-u`), and `cider-undef-all` (`C-c C-M-u`).  All were bound but menu-invisible.
- `cider-sesman-browser-map` no longer binds `C-c C-i` to `cider-describe-connection`.  `C-i` is `TAB` on terminals, so the binding shadowed `TAB` while point was on a REPL entry in the sesman browser.  `C-c C-d` and `C-c M-d` still invoke the command, alongside the `j d` / `j i` chords.
- Fix `cider-macroexpansion-mode` menu's "Go to Javadoc" entry calling `cider-docview-javadoc` (the doc-buffer-only helper) instead of the general `cider-javadoc` command bound to `j` in the same map.
- Fix two "ClojureScript" submenu entries in `cider-mode-menu` that pointed at long-renamed commands: "Connect to a ClojureScript REPL" called `cider-connect-clojurescript` (gone, now `cider-connect-cljs`) and "Create a ClojureScript REPL from a Clojure REPL" called `cider-jack-in-sibling-clojurescript` (never existed; the right command is `cider-connect-sibling-cljs`).
- Fix Xref menu entries "Find fn dependencies" / "Find fn dependencies and select" in `cider-mode-menu` that called the non-existent `cider-xref-fn-defs` / `cider-xref-fn-defs-select`.  They now correctly call `cider-xref-fn-deps` / `cider-xref-fn-deps-select`, matching the `C-c C-? d` / `C-c C-? C-d` bindings.
- [#3209](https://github.com/clojure-emacs/cider/issues/3209): Fix `cider-format` dropping non-map cljfmt options (e.g. `remove-consecutive-blank-lines?`).
- [#3883](https://github.com/clojure-emacs/cider/pull/3883): `cider-jack-in-clj` now restores the originating buffer when running its connect callback, matching the behavior of `cider-jack-in-cljs` and `cider-jack-in-clj&cljs`.
- [#3885](https://github.com/clojure-emacs/cider/pull/3885): `cider-locate-running-nrepl-ports` now runs its `ps`/`lsof` probes via `process-file`, so endpoint completion for `cider-connect` works correctly from a TRAMP buffer (it inspects the remote host instead of the local one). Same for the `lsof` health check on `.nrepl-port` files.
- [#3885](https://github.com/clojure-emacs/cider/pull/3885): `cider-clojure-cli-command` and `cider-jack-in-default` no longer freeze their auto-detection result at package load time. With the new `nil` default, CIDER picks the right command/tool at jack-in time, so installing Clojure (or moving it on PATH) no longer requires restarting Emacs.
- [#3885](https://github.com/clojure-emacs/cider/pull/3885): `cider--update-project-dir` no longer reuses a single `*cider-context-buffer*` across calls. Each invocation gets a unique hidden buffer, so concurrent or interrupted jack-ins don't stomp each other.
- [#3885](https://github.com/clojure-emacs/cider/pull/3885): `nrepl-server-filter` now treats wildcard/loopback printed bind addresses (`localhost`, `127.0.0.1`, `0.0.0.0`, `::1`, `::`) as "use the calling context", so jacking in over TRAMP to a server that prints `localhost` connects to the TRAMP host instead of the local machine.
- [#3886](https://github.com/clojure-emacs/cider/pull/3886): `cider--resolve-command` now actually verifies command presence on remote hosts via `executable-find`'s remote search, instead of unconditionally trusting the user-supplied command. A missing tool on the remote side now surfaces immediately during jack-in instead of as a server-startup failure later.
- [#3887](https://github.com/clojure-emacs/cider/pull/3887): `nrepl--ssh-tunnel-connect` no longer routes its `ssh` invocation through a shell. The tunnel command is now spawned via `start-process` with an explicit arg list, eliminating shell-quoting hazards in user/host components.
- [#3894](https://github.com/clojure-emacs/cider/pull/3894): Plug five request-id leaks in raw nREPL response handlers (`cider/test-stacktrace`, `cider/test-var-query`, `cider/analyze-last-stacktrace`, `cider/ns-reload`, `cider/get-state`). They never called `nrepl--mark-id-completed`, so their ids accumulated in the connection's `nrepl-pending-requests` for the lifetime of the session.
- [#3896](https://github.com/clojure-emacs/cider/pull/3896): A response-handler error or an unrecognized response id no longer aborts the nREPL response queue. `nrepl-client-filter` wraps the dispatch call in `with-demoted-errors`, and the no-callback case in `nrepl--dispatch-response` is now a `message` instead of a hard error -- so a single misbehaving callback can no longer drop later responses on the floor.
- [#3897](https://github.com/clojure-emacs/cider/pull/3897): `nrepl-client-sentinel` now tears down the SSH tunnel buffer/process when the client connection closes. Previously only the orderly `cider-quit` path killed the tunnel, so an abnormal disconnect (server crash, network drop) left the `ssh` subprocess as a zombie until Emacs exited.
- [#3898](https://github.com/clojure-emacs/cider/pull/3898): Bound `nrepl-completed-requests` with a FIFO cap (`nrepl-completed-requests-max-size`, default 1000). The completed-request handler table previously grew unbounded for the lifetime of a connection; long-running sessions accumulated thousands of stale handler closures.
- [#3916](https://github.com/clojure-emacs/cider/pull/3916): `nrepl-bencode` no longer crashes when handed a non-string scalar (symbol, float, etc.). The documented fallback ("everything else is encoded as string") used `string-bytes` directly, which errors on non-string input; values are now coerced via `format` before measuring byte length.
- [#3915](https://github.com/clojure-emacs/cider/issues/3915): Fix `cider-repl-history` failing with "Unmatched bracket or quote" on its second invocation in a session when the user's history contained an entry with unbalanced parens. `cider-repl-history-setup` now erases the reused `*cider-repl-history*` buffer before re-entering `cider-repl-history-mode`, so any user-configured `clojure-mode-hook` (e.g. one that runs `check-parens`) runs on an empty buffer instead of stale content from the previous render.
- [#3918](https://github.com/clojure-emacs/cider/pull/3918): `cider--completing-read-port` now defaults to `7888` when no running nREPL port can be inferred.

### Changes

- [#3922](https://github.com/clojure-emacs/cider/pull/3922): Project root detection no longer goes through `clojure-mode`/`clojure-ts-mode`.  The new `cider-project-dir` walks up looking for any file in `cider-build-tool-files`; if none is found it falls back to `project-current`.  Works in any buffer, including non-Clojure ones (e.g. `M-x cider-connect` from Dired).
- [#3924](https://github.com/clojure-emacs/cider/pull/3924): The path-based fallback in `cider-expected-ns` no longer delegates to `clojure-expected-ns`.  Inline the same algorithm using `cider-project-dir` and a new `cider-directory-prefixes` defcustom (mirroring `clojure-directory-prefixes` but owned by cider).  No behavior change for files on the classpath (still preferred) or in a recognized project layout; removes the runtime dependency on `clojure-mode` for ns derivation.
- [#710](https://github.com/clojure-emacs/cider-nrepl/issues/710): Use namespaced nREPL ops (e.g. `cider/info` instead of `info`) to match cider-nrepl 0.59+.
- Bump the injected `nrepl` to [1.7.0](https://github.com/nrepl/nrepl/blob/master/CHANGELOG.md#170-2026-04-14).
- Bump the injected `cider-nrepl` to [0.59.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0590-2026-04-14).
- [#3788](https://github.com/clojure-emacs/cider/issues/3788): Remove the `cider-info-form` eval fallback for `cider-var-info`. The `info` and `lookup` nREPL ops are now required.
- Bump the injected nREPL version to 1.6.
- [#3868](https://github.com/clojure-emacs/cider/pull/3868): Convert modern tuple-format indent specs (e.g. `[[:block 1] [:inner 0]]`) to legacy format for compatibility with older clojure-mode versions.
- [#3867](https://github.com/clojure-emacs/cider/pull/3867): Rename `cider-eval-spinner-type`, `cider-show-eval-spinner`, and `cider-eval-spinner-delay` to `cider-spinner-type`, `cider-show-spinner`, and `cider-spinner-delay`.  The old names are kept as obsolete aliases.
- [#3884](https://github.com/clojure-emacs/cider/pull/3884): Replace `cider-jack-in-universal-options` with the more general `cider-jack-in-tools` registry; the old variable is removed. Anyone who customized it should migrate by calling `cider-register-jack-in-tool` instead.
- [#3928](https://github.com/clojure-emacs/cider/pull/3928): Performance and correctness pass on the nREPL message logger:
  - `nrepl-log-message` no longer mutates the live response dict to attach its display timestamp. Response callbacks used to see a stray `"time-stamp"` key on freshly-arrived messages.
  - `nrepl-log--pp-listlike` now walks the plist in a single pass instead of copy-sequencing it through a sort/filter/concat pipeline. Specials (`id`, `op`, `session`, `time-stamp`) still print first but in canonical order, and the remaining keys now print in insertion order rather than alphabetically.
  - `pp` was swapped for `prin1` in the non-dict leaf paths of `nrepl-log-pp-object`.
  - `nrepl-message-buffer-max-size` and `nrepl-message-buffer-reduce-denominator` are now `defcustom` to match their docstring intent.

## 1.21.0 (2026-02-07)

### Changes

- [#3854](https://github.com/clojure-emacs/cider/pull/3854): Use buttons for items in `cider-ns-browser` to allow clicking and evil's `RET` to navigate.
- Drop support for Emacs 27.
  - This was prompted by upstream deps dropping support for it.
- Remove deprecated `cider-*-global-opts`.
- Move Emacs Lisp code under `lisp/` folder to improve the structure of the repo.
  - That's not a user-visible change, but might affect the packaging depending on how you're installing CIDER.

### Bugs fixed

- [#3853](https://github.com/clojure-emacs/cider/issues/3853): Fix mangling of printed representations.
  - This was caused by a bug in nREPL, that was addressed in nREPL 1.5.2

## 1.20.0 (2025-11-05)

### New features

- [#3847](https://github.com/clojure-emacs/cider/issues/3847): Inspector: tidy up namespaced-qualified keywords.

### Changes

- Bump the injected `nrepl` to [1.5.1](https://github.com/nrepl/nrepl/blob/master/CHANGELOG.md#151-2025-10-18).
  - [nrepl#385](https://github.com/nrepl/nrepl/pull/385): Preserve filename in functions compiled during regular eval.
- Bump the injected `piggieback` to [0.6.1](https://github.com/nrepl/piggieback/blob/master/CHANGES.md#061-2025-12-31).
- Bump the injected `cider-nrepl` to [0.58.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0580-2025-10-16).
  - [cider-nrepl#951](https://github.com/clojure-emacs/cider-nrepl/pull/951): Debug: correctly process `#dbg` tag during `load-file`.
- [#3834](https://github.com/clojure-emacs/cider/issues/3834): Change `cider-ns-refresh` to always use Clojure REPL.

### Bugs fixed

- [#3832](https://github.com/clojure-emacs/cider/issues/3832): Fix `nrepl--eval-request` sending duplicate info.
- [#3837](https://github.com/clojure-emacs/cider/issues/3837): Fix broken stacktrace response when `C-c C-p` throws an exception.
- [orchard#353](https://github.com/clojure-emacs/orchard/pull/353): Stacktrace: flag Clojure functions as duplicate.
- [orchard#355](https://github.com/clojure-emacs/orchard/pull/355): Java: resolve source files for non-base JDK classes.
- [#3834](https://github.com/clojure-emacs/cider/issues/3834): Fix `cider-ns-refresh` throwing an error when a Clojure REPL exists, but `cider-current-repl` does not support the required operations.
- [#3848](https://github.com/clojure-emacs/cider/issues/3848): Format: fix `cider-format` crashing when format options are set.

## 1.19.0 (2025-07-10)

### New features

- [#3359](https://github.com/clojure-emacs/cider/pull/3359): Add customizable default connection params (see `cider-connect-default-params` and `cider-connect-default-cljs-params`).
- [#3828](https://github.com/clojure-emacs/cider/issues/3828): Inspector: diff mode.
- [#3828](https://github.com/clojure-emacs/cider/issues/3828): Inspector: sorting maps by keys.

### Changes

- Bump the injected `cider-nrepl` to [0.57.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0570-2025-06-29).
  - [cider-nrepl#941](https://github.com/clojure-emacs/cider-nrepl/pull/941): Stop vendoring Fipp dependency.
  - [cider-nrepl#943](https://github.com/clojure-emacs/cider-nrepl/pull/943): Reduce debugger instrumentation bytecode footprint.
  - [orchard#342](https://github.com/clojure-emacs/orchard/pull/342): Inspector: add hexdump view mode.
  - [orchard#349](https://github.com/clojure-emacs/orchard/pull/349): Inspector: add ability to sort maps by key.
  - [orchard#350](https://github.com/clojure-emacs/orchard/pull/350): Inspector: add diff mode and `orchard.inspect/diff`.
- [#3816](https://github.com/clojure-emacs/cider/issues/3816): **(Breaking)** Remove enrich-classpath support from cider-jack-in.
- [#3817](https://github.com/clojure-emacs/cider/issues/3817): Enable `cider-download-java-sources` by default.

## 1.18.0 (2025-04-30)

### New features

- [#3802](https://github.com/clojure-emacs/cider/issues/3802): Inspector analytics.
- [#3802](https://github.com/clojure-emacs/cider/issues/3802): Inspector table view-mode.
- [#3813](https://github.com/clojure-emacs/cider/issues/3813): Inspector pretty-printing mode.
- [#3810](https://github.com/clojure-emacs/cider/pull/3810): Inspector: `C-c C-p` to pretty-print the currently inspected value.
- [orchard#320](https://github.com/clojure-emacs/orchard/pull/320): Info: recognize printed Java classes/methods and munged Clojure functions in stacktrace outputs.

### Changes

- [#3782](https://github.com/clojure-emacs/cider/issues/3782): Drop official support for Emacs 26.
- [#3812](https://github.com/clojure-emacs/cider/issues/3812): **(Breaking)** Remove support for Boot.
- [#3793](https://github.com/clojure-emacs/cider/issues/3793): **(Breaking)** Remove features that relied on printed exception parsing:
  - `cider-stacktrace-analyze-string` and `cider-stacktrace-analyze-at-point` functions.
  - Automatic stacktrace parsing in log viewer.
- Bump the injected `cider-nrepl` to [0.55.7](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0557-2025-04-29).
  - [compliment#122](https://github.com/alexander-yakushev/compliment/pull/122): Completion: sort candidates by priority.
  - Inspector: add dedicated view for Exceptions.
  - Stop vendoring Haystack dependency.
  - Stop vendoring Puget dependency. You can still use `puget` pretty-printer in CIDER, but you need to depend on Puget explicitly. If Puget is not found on the classpath, CIDER will revert to `clojure.pprint/pprint` for pretty-printing.
- [#3777](https://github.com/clojure-emacs/cider/issues/3777): Inspector no longer displays parsed Javadoc for Java classes and members.
- [#3790](https://github.com/clojure-emacs/cider/issues/3790): Stacktrace: show messages and data for all exception causes by default.
- [#3807](https://github.com/clojure-emacs/cider/issues/3807): Stacktrace: make exception data individually inspectable.
- [#3789](https://github.com/clojure-emacs/cider/issues/3789): Refactor and simplify exception handling.
- [#3789](https://github.com/clojure-emacs/cider/issues/3796): Completion: disable client-side sorting (defer to backend-provided candidate order).
- [#3797](https://github.com/clojure-emacs/cider/issues/3797): Completion: enable `cider-completion-style` by default (this enables richer completion suggestions where candidates don't have to strictly match the prefix).
- [#3803](https://github.com/clojure-emacs/cider/pull/3803): Enable dynamic indentation for `clojure-ts-mode`.
- [#3805](https://github.com/clojure-emacs/cider/pull/3805): Profiler: update to latest profiling middleware.
- [#3806](https://github.com/clojure-emacs/cider/pull/3806): Add client info to `clone` op request.

### Bugs fixed

- [#3784](https://github.com/clojure-emacs/cider/issues/3784): Inspector: make point less erratic when navigating between inspector screens.
- [#3786](https://github.com/clojure-emacs/cider/issues/3786): Sort dictionaries by key in nrepl-bencode
- [#3779](https://github.com/clojure-emacs/cider/pull/3779): `cider-find-keyword` doesn't work with `clojure-ts-mode`.
- [#3791](https://github.com/clojure-emacs/cider/issues/3791): Missing font-lock when `cider-font-lock-dynamically` is enabled for `clojure-ts-mode`.

## 1.17.1 (2025-02-25)

### Changes

- Bump the injected `cider-nrepl` to [0.52.1](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0521-2025-02-24).

### Bugs fixed

- [#3775](https://github.com/clojure-emacs/cider/issues/3775): Code completion throws `MalformedURLException` on Windows.

## 1.17.0 (2025-02-17)

### New features

- Automatic downloading of third-party Java sources for better Java documentation and jump-to-definition functionality. See [Obtaining source JARs](https://docs.cider.mx/cider/usage/working_with_documentation.html#obtaining-source-jars).
- CIDER [History](https://docs.cider.mx/cider/repl/history.html): Add a command to delete history item at point.

### Changes

- Bump the injected nREPL version to [1.3.1](https://github.com/nrepl/nrepl/blob/master/CHANGELOG.md#131-2025-01-01).
- Bump the injected `cider-nrepl` to [0.52.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0520-2025-01-10).
- [#3574](https://github.com/clojure-emacs/cider/issues/3574): New value `per-project` for `cider-repl-history-file` to save the history on a per-project basis.

### Bugs fixed

- [#3763](https://github.com/clojure-emacs/cider/issues/3763): Fix `cider-docview-render` completion popup error when symbol being completed does not have a docstring.
- [#3774](https://github.com/clojure-emacs/cider/issues/3774): Fix overlay hangup when evaluating huge values.

## 1.16.1 (2024-12-03)

### Changes

- Bump the injected `cider-nrepl` to [0.50.3](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0503-2024-12-02).
- [#3753](https://github.com/clojure-emacs/cider/pull/3753): Add `cider-log-show-frameworks` command to show available log frameworks in a buffer.
- [#3746](https://github.com/clojure-emacs/cider/issues/3746): Bring back `cider` completion style for activating backend-driven completion.

### Bugs fixed

- [#3742](https://github.com/clojure-emacs/cider/issues/3742): Restore syntax highlighting of result in the minibuffer.
- [#3747](https://github.com/clojure-emacs/cider/issues/3747): Fix errors when docstring is `nil`.
- [#3757](https://github.com/clojure-emacs/cider/issues/3757): Fix inspector's `def-current-value` selecting wrong REPL when multiple are connected.
- [#3754](https://github.com/clojure-emacs/cider/issues/3754): Fix regex in `cider-ns-from-p`.

## 1.16.0 (2024-09-24)

### Changes

- Bump the injected nREPL version to [1.3](https://github.com/nrepl/nrepl/releases/tag/v1.3.0).
- [#3733](https://github.com/clojure-emacs/cider/issues/3733): Remove support for sideloading. (this experimental feature was removed from nREPL 1.3)
- Bump the injected `cider-nrepl` to [0.50.2](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0502-2024-09-03).
  - Introduce new backend for CIDER tracing functionality (replacing `tools.trace`).
  - Remove special handling of Boot classpath.

### Bugs fixed

- [#3722](https://github.com/clojure-emacs/cider/pull/3722): Call `cider-docstring--format` after checking argument is not `nil`.
- [#3739](https://github.com/clojure-emacs/cider/pull/3739): Leiningen jack-in fails when `cider-enable-nrepl-jvmti-agent` is enabled.

## 1.15.1 (2024-07-01)

### Changes

- [#3714](https://github.com/clojure-emacs/cider/pull/3714): Show progress when evaluating files using `cider-load-all-files`.
- [#3713](https://github.com/clojure-emacs/cider/pull/3713): Optimize `nrepl-dict-get` and deprecate its 3-argument arity.
- [#3719](https://github.com/clojure-emacs/cider/pull/3719): Remove duplicated keybinding.
- Bump the injected `cider-nrepl` to [0.49.1](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0491-2024-06-30).
  - Reduces the minimal supported Clojure version to 1.10.0 (from 1.10.3).

## 1.15.0 (2024-06-10)

### New features

- [#3692](https://github.com/clojure-emacs/cider/pull/3692): Add ability to switch view modes in the inspector (bound to `v`).
- [#3693](https://github.com/clojure-emacs/cider/pull/3693): Add `cider-enable-nrepl-jvmti-agent` defcustom to enable loading native nREPL JVMTI agent which restores thread stop ability on Java 21+.

### Changes

- [#3691](https://github.com/clojure-emacs/cider/pull/3691): Deprecate `cider-sync-request:inspect-set-*` functions in favor of generic `inspect-refresh` op.
- Bump the injected `cider-nrepl` to [0.49.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0490-2024-06-02).
- Bump the injected nREPL version to 1.2.0.

### Bugs fixed

- [#3696](https://github.com/clojure-emacs/cider/pull/3696): Don't eagerly complete a candidate if there are other candidates matching `flex` style.
- [#3698](https://github.com/clojure-emacs/cider/pull/3698): Fix error messages in non-JVM runtimes being suppressed when `cider-show-error-buffer` is set to `nil`.

## 1.14.0 (2024-05-30)

### New features

- [#3681](https://github.com/clojure-emacs/cider/pull/3681): Add an alternative way to display cheatsheet in a buffer and make it the default.
  - Current `cider-cheatsheet` command is renamed to `cider-cheatsheet-select`.
  - New way to display cheatsheet in a buffer is available with `cider-cheatsheet` command.
- [#3686](https://github.com/clojure-emacs/cider/pull/3686): Add an alternative way to display `cider-cheatsheet-select` when called with a prefix argument.
- [#3632](https://github.com/clojure-emacs/cider/pull/3623): Add new configuration variable `cider-clojure-cli-global-aliases`.
- [#3366](https://github.com/clojure-emacs/cider/pull/3366): Support display of error overlays with `#dbg!` and `#break!` reader macros.
- [#3622](https://github.com/clojure-emacs/cider/pull/3461): Basic support for using CIDER from [clojure-ts-mode](https://github.com/clojure-emacs/clojure-ts-mode).
  - The `clojure-mode` dependency is still required for CIDER to function.
  - Some features like `cider-dynamic-indentation` and `cider-font-lock-dynamically` do not work with `clojure-ts-mode` (yet).
- [#3624](https://github.com/clojure-emacs/cider/pull/3624): Support new `cider.clj-reload/reload` cider-nrepl middleware.
  - adds `cider-ns-code-reload-tool` defcustom, defaulting to `'tools.namespace`.
  - you can change it to `'clj-reload` to use [clj-reload](https://github.com/tonsky/clj-reload) instead of [tools.namespace](https://github.com/clojure/tools.namespace).
- [#3682](https://github.com/clojure-emacs/cider/issues/3682): Add `cider-jack-in` support for [Basilisp](https://github.com/basilisp-lang/basilisp) (Python).
- [#3664](https://github.com/clojure-emacs/cider/issues/3664): Add customization inspector op to change max nested collection depth.

### Changes

- [#3626](https://github.com/clojure-emacs/cider/issues/3626): `cider-ns-refresh`: jump to the relevant file/line on errors.
- [#3628](https://github.com/clojure-emacs/cider/issues/3628): `cider-ns-refresh`: summarize errors as an overlay.
- [#3660](https://github.com/clojure-emacs/cider/issues/3660): Fix `cider-inspector-def-current-val` always defining in `user` namespace.
- [#3661](https://github.com/clojure-emacs/cider/issues/3661): Truncate echo area output ahead of time.
- Bump the injected `enrich-classpath` to [1.19.3](https://github.com/clojure-emacs/enrich-classpath/compare/v1.19.0...v1.19.3).
- Bump the injected nREPL to [1.1.2](https://github.com/nrepl/nrepl/releases/tag/v1.1.2).
- Bump the injected `cider-nrepl` to [0.48.0](https://github.com/clojure-emacs/cider-nrepl/blob/master/CHANGELOG.md#0480-2024-05-13).
  - Updates [clj-reload](https://github.com/tonsky/clj-reload/blob/0.6.0/CHANGELOG.md#060---may-3-2024).
  - Updates [tools.reader](https://github.com/clojure/tools.reader/blob/master/CHANGELOG.md).
  - Updates [nREPL](https://github.com/nrepl/nrepl/blob/master/CHANGELOG.md#111-2024-02-20).
  - Updates [Orchard](https://github.com/clojure-emacs/orchard/blob/master/CHANGELOG.md#0250-2024-05-03).
  - Updates [Logjam](https://github.com/clojure-emacs/logjam/blob/v0.3.0/CHANGELOG.md#030-2024-03-03).
  - Updates [Compliment](https://github.com/alexander-yakushev/compliment/blob/master/CHANGELOG.md#055-2024-05-06).
- [orchard#245](https://github.com/clojure-emacs/orchard/pull/245), [cider-nrepl#868](https://github.com/clojure-emacs/cider-nrepl/pull/868): Drop support for Clojure 1.9.

### Bugs fixed

- [#3689](https://github.com/clojure-emacs/cider/pull/3689): Fix `cider-clojuredocs-lookup` to show friendly error message if symbol is not found on ClojureDocs.
- [#3673](https://github.com/clojure-emacs/cider/pull/3673): Fix buggy `special-display-buffer-names` check.
- [#3659](https://github.com/clojure-emacs/cider/pull/3659): Fixes completions when using `flex`-like completion styles.
- [#3600](https://github.com/clojure-emacs/cider/pull/3600): Fix scittle jack-in when using `cider-jack-in-clj`.
- [#3663](https://github.com/clojure-emacs/cider/issues/3663): Fix `cider-interactive-eval-override` invocation.

## 1.13.1 (2024-02-01)

### Bugs fixed

- [#3605](https://github.com/clojure-emacs/cider/issues/3605): Avoid `cider--error-phase-of-last-exception` recursive loop.
- [#3613](https://github.com/clojure-emacs/cider/issues/3613): Adapt `cider-completion-context.el` to upstream changes in Compliment.
- [#3587](https://github.com/clojure-emacs/cider/issues/3587): Avoid overlays and `message`s on stderr that is unrelated to exception handling.

## 1.13.0 (2024-01-14)

### Changes

- [#3588](https://github.com/clojure-emacs/cider/issues/3588): Compatibility with pwsh 7.3 quoting rules.
- Introduce the `cider-log-show` function.
  - Please refer to the (slightly revamped) [CIDER Log Mode guide](https://docs.cider.mx/cider/debugging/logging.html).
- Bump the injected `enrich-classpath` to [1.19.0](https://github.com/clojure-emacs/enrich-classpath/compare/v1.18.6...v1.19.0).
- Bump the `parseedn` required version to 1.2.1.
- Bump the injected `cider-nrepl` to [0.45.0](https://github.com/clojure-emacs/cider-nrepl/blob/v0.45.0/CHANGELOG.md#0450-2024-01-14).
  - Introduces Timbre compatibility for [CIDER Log Mode](https://docs.cider.mx/cider/debugging/logging.html).
  - Fixes JS completions for nested objects.
  - Bundles other fixes and reliability improvements.
- [cider-nrepl#840](https://github.com/clojure-emacs/cider-nrepl/pull/840): Drop support for Clojure 1.8.

## 1.12.0 (2023-11-24)

### Changes

- [#3576](https://github.com/clojure-emacs/cider/issues/3576): CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html): display Java class/method/field block tags (Returns/Throws/Params info) when available.
- CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html#usage): introduce `1` keybinding which performs `cider-inspector-tap-at-point`.
- CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html#usage): introduce `o` keybinding which performs `cider-inspector-open-thing-at-point`.
- CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html#usage): introduce `:` keybinding which performs `cider-inspect-expr-from-inspector`.
- CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html): retain [`truncate-lines`](https://www.gnu.org/software/emacs/manual/html_node/emacs/Line-Truncation.html) values across screens.
- [#3580](https://github.com/clojure-emacs/cider/issues/3580): `cider-test`: make test vars in [test results reports](https://docs.cider.mx/cider/testing/test_reports.html) clickable.
  - As defined in the newly introduced `cider-test-var-keymap` var.
- [#3582](https://github.com/clojure-emacs/cider/issues/3582): Handle `cider-clojure-compilation-error-phases` values that have been customized to `t`.
- [#3581](https://github.com/clojure-emacs/cider/issues/3581): Bump the injected `enrich-classpath` to [1.18.6](https://github.com/clojure-emacs/enrich-classpath/compare/v1.18.4...v1.18.6).
  - Handles Clojure CLI `:paths` directly defined as `:aliases`.
- Bump the `clojure-mode` required version to [5.18.1](https://github.com/clojure-emacs/clojure-mode/blob/v5.18.1/CHANGELOG.md#5181-2023-11-24).
- Bump the injected `cider-nrepl` to [0.44.0](https://github.com/clojure-emacs/cider-nrepl/blob/44da162f51765464192ba04102398c5982f01638/CHANGELOG.md#0440-2023-11-24).

## 1.11.1 (2023-11-11)

### Changes

- Bump the injected `cider-nrepl` to [0.43.3](https://github.com/clojure-emacs/cider-nrepl/blob/v0.43.3/CHANGELOG.md#0433-2023-11-11).
  - Improves performance for error-handling functionality.
- Bump the injected `enrich-classpath` to [1.18.4](https://github.com/clojure-emacs/enrich-classpath/compare/v1.18.2...v1.18.4).
  - Handles a Clojure CLI edge case.

## 1.11.0 (2023-11-07)

### New features

- [#3565](https://github.com/clojure-emacs/cider/issues/3565): [`*cider-error*`](https://docs.cider.mx/cider/usage/dealing_with_errors.html#inspector-integration): open a given Exception in the [Inspector](https://docs.cider.mx/cider/debugging/inspector.html) by clicking it, or hitting <kbd>p</kbd>.

### Changes

- CIDER [Inspector](https://docs.cider.mx/cider/debugging/inspector.html): display Java class/method/field info when available.
  - This info is available when [enrich-classpath](https://docs.cider.mx/cider/config/basic_config.html#use-enrich-classpath) is active.
- [#3495](https://github.com/clojure-emacs/cider/issues/3495): possibly display error overlays on [`cider-load-buffer`](https://docs.cider.mx/cider/usage/code_evaluation.html#basic-evaluation).
- `cider-popup-buffer-display`: honor `special-display-buffer-names` if customized for a given CIDER buffer name (e.g. `*cider-inspect*`), avoiding the double-rendering of the given buffer.
- [#3572](https://github.com/clojure-emacs/cider/issues/3572): `lein.sh`: honor `XDG_CACHE_HOME`.
- Bump the injected `cider-nrepl` to [0.43.1](https://github.com/clojure-emacs/cider-nrepl/blob/v0.43.1/CHANGELOG.md#0431-2023-11-07).
  - Improves performance for exception handling and other use cases.
  - Fixes [`cider-inspector-refresh`](https://docs.cider.mx/cider/debugging/inspector.html#usage)
  - Offers better completions related to `:as-alias` under ClojureScript.

## 1.10.0 (2023-10-31)

### New features

- [#3555](https://github.com/clojure-emacs/cider/pull/3555): Introduce [`cider-start-nrepl-server`](https://docs.cider.mx/cider/basics/up_and_running.html#starting-nrepl-server-without-trying-to-connect-to-it) function which does the same as `cider-jack-in`
but without connecting to the started nREPL server.
  - This can help setting up more complex workflows.

### Changes

- Bump the injected `cider-nrepl` to [0.42.1](https://github.com/clojure-emacs/cider-nrepl/blob/v0.42.1/CHANGELOG.md#0421-2023-10-31).
  - Improves performance for completions- and info-related functionality.
  - Updates [Orchard](https://github.com/clojure-emacs/orchard/blob/v0.18.0/CHANGELOG.md#0180-2023-10-30)
    - Improves various Inspector presentational aspects.
  - Updates [Suitable](https://github.com/clojure-emacs/clj-suitable/blob/v0.5.1/CHANGELOG.md#051-2023-10-31)
    - Improves keyword completion for ClojureScript.
- [#3553](https://github.com/clojure-emacs/cider/issues/3553): `cider-pprint-eval-last-sexp`, `cider-eval-last-sexp-to-repl`, `cider-pprint-eval-last-sexp-to-repl`: use error overlays to indicate failure.
  - this also avoids showing an empty `*cider-result*` buffer.
- [#3554](https://github.com/clojure-emacs/cider/issues/3554): CIDER macroexpand: handle errors more gracefully.

### Bugs fixed

- [#3541](https://github.com/clojure-emacs/cider/issues/3541): Fix `cider-jack-in` failing with SSH remotes.
- [#3559](https://github.com/clojure-emacs/cider/issues/3559): Don't apply [dynamic syntax highlighting](https://docs.cider.mx/cider/config/syntax_highlighting.html) over buffers belonging to unrelated Sesman sessions.

## 1.9.0 (2023-10-24)

### New features

- [#3529](https://github.com/clojure-emacs/cider/issues/3529): CIDER inspector: introduce `cider-inspector-previous-sibling`, `cider-inspector-next-sibling` commands ([doc](https://docs.cider.mx/cider/debugging/inspector.html#usage)).
- [#3548](https://github.com/clojure-emacs/cider/issues/3548): CIDER inspector: introduce `cider-inspector-tap-current-val` command ([doc](https://docs.cider.mx/cider/debugging/inspector.html#usage)).

### Changes

- [#3546](https://github.com/clojure-emacs/cider/issues/3546): Inspector: render Java items using `java-mode` syntax coloring.
- [#3521](https://github.com/clojure-emacs/cider/issues/3521): Expand `cider-clojure-compilation-regexp` to also match e.g. `Unexpected error (ExceptionInfo) macroexpanding defmulti at (src/ns.clj:1:1).`.
- Remove module info from the [CIDER error overlay](https://docs.cider.mx/cider/usage/dealing_with_errors.html#configuration).
  - Example string that is now trimmed away: `(java.lang.Long is in module java.base of loader 'bootstrap'; clojure.lang.IObj is in unnamed module of loader 'app')`
- [#3522](https://github.com/clojure-emacs/cider/issues/3522): Introduce a new possible value for [`cider-use-overlays`](https://docs.cider.mx/cider/usage/code_evaluation.html#overlays): `errors-only`.
  - If specified, only errors will result in an overlay being shown.
- [#3527](https://github.com/clojure-emacs/cider/issues/3527): Preserve the font size as one navigates through the CIDER inspector.
- [#3525](https://github.com/clojure-emacs/cider/issues/3525): Introduce [`cider-inline-error-message-function`](https://docs.cider.mx/cider/usage/code_evaluation.html#overlays) customization option.
- [#3528](https://github.com/clojure-emacs/cider/issues/3528): Bump the injected `cider-nrepl` to [0.41.0](https://github.com/clojure-emacs/cider-nrepl/blob/v0.41.0/CHANGELOG.md#0410-2023-10-24).
  - Updates [Orchard](https://github.com/clojure-emacs/orchard/blob/v0.17.0/CHANGELOG.md#0170-2023-10-24), providing misc presentational improvements for the CIDER Inspector.

### Bugs fixed

- Inspector: avoid `Symbol's value as variable is void: text-scale-mode-amount` under certain Emacs clients.

## 1.8.3 (2023-10-18)

### Changes

- [#2903](https://github.com/clojure-emacs/cider/issues/2903): Avoid `No comment syntax is defined` prompts.
- Bump the `clojure-mode` required version to [5.18.0](https://github.com/clojure-emacs/clojure-mode/blob/v5.18.0/CHANGELOG.md#5180-2023-10-18).

### Bugs fixed

- [#3533](https://github.com/clojure-emacs/cider/issues/3533): Refine Sesman session linking to accurately work on `*cider-test-report*` buffers.
- [#3539](https://github.com/clojure-emacs/cider/issues/3539): `cider-jump-to-locref-at-point`: don't jump to non-existing files.

## 1.8.2 (2023-10-15)

### Changes

- Bump the injected `cider-nrepl` to [0.40.0](https://github.com/clojure-emacs/cider-nrepl/blob/v0.40.0/CHANGELOG.md#0400-2023-10-15).
  - Improves the `:style/indent` `:arglist` and other key metadata propagation for ClojureScript macros.

## 1.8.0 (2023-10-13)

### New features

- [#3364](https://github.com/clojure-emacs/cider/pull/3364): Update [enrich-classpath](https://docs.cider.mx/cider/config/basic_config.html#use-enrich-classpath), adding Clojure CLI compatibility, and reworking its integration into CIDER.
- [#3472](https://github.com/clojure-emacs/cider/pull/3472): render Java doc comments and arglists with an improved format, and improve Java interop type inference.
  - Requires enrich-classpath to be enabled (see previous bullet point).
  - A related option has been introduced: [`cider-docstring-max-lines`](https://docs.cider.mx/cider/usage/code_completion.html#configuration).
- [#3352](https://github.com/clojure-emacs/cider/pull/3352): Add [CIDER Log Mode](https://docs.cider.mx/cider/debugging/logging.html), a major mode that allows you to capture, debug, inspect and view log events emitted by Java logging frameworks.
- [#3418](https://github.com/clojure-emacs/cider/issues/3418): Introduce `cider-clojure-compilation-error-phases` ([doc](https://docs.cider.mx/cider/usage/dealing_with_errors.html#configuration)).
  - This prevents stacktraces from showing up whenever the [:clojure.error/phase](https://clojure.org/reference/repl_and_main#_at_repl) indicates that it's a compilation error.
- Infer indentation specs when possible ([doc](https://docs.cider.mx/cider/indent_spec.html#indentation-inference)).
- [#2958](https://github.com/clojure-emacs/cider/issues/2958), [#3279](https://github.com/clojure-emacs/cider/issues/3279): `cider-test-run-test`: support arbitrary deftest-like forms, defns with :test metadata, and search for a `-test` counterpart for a given defn (following `cider-test-infer-test-ns` logic).
  - This also makes obsolete the `cider-test-defining-forms` customization variable.
- `cider-test`: add timing information.
- `cider-test`: fail-fast by default, as controlled by the new [`cider-test-fail-fast`](https://docs.cider.mx/cider/testing/running_tests.html#fail-fast) defcustom and `cider-test-toggle-fail-fast` keybinding.
- [#3352](https://github.com/clojure-emacs/cider/pull/3496): Introduce [`cider-eval-dwim`](https://docs.cider.mx/cider/usage/cider_mode.html#key-reference).
- Add new customization variable [`cider-clojurec-eval-destination`](https://docs.cider.mx/cider/cljs/up_and_running.html#working-with-cljc-files) to allow specifying which REPL .cljc evals are sent to.
- [#3354](https://github.com/clojure-emacs/cider/issues/3354): Add new customization variable [`cider-reuse-dead-repls`](https://docs.cider.mx/cider/usage/managing_connections.html#reusing-dead-repls) to control how dead REPL buffers are reused on new connections.

### Bugs fixed

- [#3341](https://github.com/clojure-emacs/cider/issues/3341): Escape clojure-cli args on MS-Windows on non powershell invocations.
- [#3353](https://github.com/clojure-emacs/cider/issues/3353): Fix regression which caused new connections to prompt for reusing dead REPLs.
- [#3355](https://github.com/clojure-emacs/cider/pull/3355): Fix `cider-mode` disabling itself after a disconnect when `cider-auto-mode` is set to nil.
- [#3362](https://github.com/clojure-emacs/cider/issues/3362): Fix `sesman-restart` regression issue.
- [#3236](https://github.com/clojure-emacs/cider/issues/3236): `cider-repl-set-ns` no longer changes the repl session type from `cljs:shadow` to `clj`.
- [#3383](https://github.com/clojure-emacs/cider/issues/3383): `cider-connect-clj&cljs`: don't render `"ClojureScript REPL type:"` for JVM repls.
- [#3331](https://github.com/clojure-emacs/cider/issues/3331): `cider-eval`: never jump to spurious locations, as sometimes conveyed by nREPL.
- [#3112](https://github.com/clojure-emacs/cider/issues/3112): Fix the CIDER `xref-find-references` backend to return correct filenames.
- [#3402](https://github.com/clojure-emacs/cider/issues/3402): Fix `cider-format-connection-params` edge case for Emacs 29.
- [#3393](https://github.com/clojure-emacs/cider/issues/3393): Recompute namespace info on each shadow-cljs recompilation or evaluation.
- Recompute namespace info on each fighweel-main recompilation.
- [#3250](https://github.com/clojure-emacs/cider/issues/3250): Don't lose the CIDER session over TRAMP files.
- [#3413](https://github.com/clojure-emacs/cider/issues/3413): Make jump-to-definition work in projects needing `cider-path-translations` (i.e. Dockerized projects).
- [#2436](https://github.com/clojure-emacs/cider/issues/2436): Prevent malformed `cider-repl-history-file`s from failing `cider-jack-in`.
- [#3456](https://github.com/clojure-emacs/cider/issues/3456): Restore xref-based jump-to-definition in Babashka (and any nREPL clients not having cider-nrepl).
- [#3466](https://github.com/clojure-emacs/cider/issues/3466): Restore the usual `cider--connected-handler` performance for JVM Clojure repls.
- [#3503](https://github.com/clojure-emacs/cider/issues/3503): Make `cider-repl-set-ns` more reliable on Piggieback connections.
- Fix the `xref-find-definitions` CIDER backend to return correct filenames.
- Fix the `cider-xref-fn-deps` buttons to direct to the right file.
- Fix the `cider-find-keyword` overall reliability and correctness, particularly for ClojureScript.
- Make TRAMP functionality work when using non-standard ports.
- Fix the `cider-insert-commands-map` variable initialization.

### Changes

- Ensure that `cider` completion isn't used with completion styles that are currently unsupported (`initials`, `partial-completion`, `orderless`, etc).
  - This restores completions for users that favor those styles - otherwise the would see bad or no completions.
  - Relatedly, `cider-company-enable-fuzzy-completion` is now deprecated in favor of `cider-enable-flex-completion`.
- Improve support for multiple forms in the same line by replacing `beginning-of-defun` fn.
- [#3390](https://github.com/clojure-emacs/cider/issues/3390): Enhance `cider-connect` to show all nREPLs available ports, instead of only Leiningen ones.
- [#3408](https://github.com/clojure-emacs/cider/issues/3408): `cider-connect`: check `.nrepl-port`-like files for liveness, hiding them if they don't reflect an active port.
- Introduce [`cider-stacktrace-navigate-to-other-window`](https://docs.cider.mx/cider/usage/dealing_with_errors.html#configuration) defcustom.
- Preserve the `:cljs-repl-type` more reliably.
- Improve the presentation of `xref` data.
- [#3419](https://github.com/clojure-emacs/cider/issues/3419): Also match friendly sessions based on the buffer's ns form.
- Always match friendly sessions for `cider-ancillary-buffers` (like `*cider-error*`, `*cider-result*`, etc).
- `cider-test`: only show diffs for collections.
- `cider-inspector-def-current-val` now can suggest a var name (default none), which can be customized via [`cider-inspector-preferred-var-names`](https://docs.cider.mx/cider/debugging/inspector.html#configuration).
- The `"Member in class: "` prompt can now be optionally skipped in ido-mode by pressing `<up>` or `<down>` ([doc](https://docs.cider.mx/cider/usage/code_completion.html)).
- [#3375](https://github.com/clojure-emacs/cider/pull/3375): `cider-test`: don't render a newline between expected and actual, most times.
- Interactive evaluation: show a shorter overlay when rendering compilation errors.
  - e.g., the `Syntax error compiling clojure.core/let at (foo/bar.clj:10:1)` prefix is now removed.
- Ensure there's a leading `:` when using `cider-clojure-cli-aliases`.
- Improve `nrepl-dict` error reporting.
- Bump the injected `piggieback` to [0.5.3](https://github.com/nrepl/piggieback/blob/0.5.3/CHANGES.md#053-2021-10-26).
- Bump the `clojure-mode` required version to [5.17.1](https://github.com/clojure-emacs/clojure-mode/blob/v5.17.1/CHANGELOG.md#5171-2023-09-12), and use `clojure-find-ns` more safely, which fixes issues such as #[2849](https://github.com/clojure-emacs/cider/issues/2849).
- Bump the `parseedn` required version, and wrap its usage with a more informative `user-error`.
- Bump the injected `cider-nrepl` to [0.39.1](https://github.com/clojure-emacs/cider-nrepl/blob/v0.39.1/CHANGELOG.md#0391-2023-10-12).
  - Improves indentation, font-locking and other metadata support for ClojureScript.
  - Updates [Orchard](https://github.com/clojure-emacs/orchard/blob/v0.16.1/CHANGELOG.md#0161-2023-10-05)
    - introduces support for displaying the docstring and arglists of 'indirect' vars (e.g. `(def foo bar)`) for Clojure/Script.
    - fixes xref support across deftest vars.
  - Updates [Compliment](https://github.com/alexander-yakushev/compliment/blob/0.4.4/CHANGELOG.md#044-2023-10-10)
    - Improves type hint propagation.
    - Supports better completions for `doto`, `->`, `->>`, `some->`, and `some->>`.
    - Supports better completions for var-quote (`#'some/var`).
    - Supports better completions for deftype field names.
  - Updates [Haystack](https://github.com/clojure-emacs/haystack/blob/v0.3.1/CHANGELOG.md#031-2023-09-29).
    - Now, in `*cider-error*`, more internal stackframes will be hidden under the `tooling` category.
  - Updates [Suitable](https://github.com/clojure-emacs/clj-suitable/blob/v0.5.0/CHANGELOG.md#050-2023-07-28)
    - avoiding side-effecting `->` evaluation for pure-ClojureScript chains.

## 1.7.0 (2023-03-23)

### New features

- [#3314](https://github.com/clojure-emacs/cider/issues/3314): Detect `nrepl+unix` sockets (say via `lein nrepl :headless :socket nrepl.sock`).
- [#3262](https://github.com/clojure-emacs/cider/issues/3262): Add navigation functionality to `n/p/f/b` keys inside the data inspector's buffer.
- [#3310](https://github.com/clojure-emacs/cider/issues/3310): Add ability to use custom coordinates in `cider-jack-in-dependencies`.
- [cider-nrepl#766](https://github.com/clojure-emacs/cider-nrepl/issues/766): Complete local bindings for ClojureScript files.
- [#3179](https://github.com/clojure-emacs/cider/issues/3179): Introduce `cider-jack-in-universal` to support jacking-in without a project from a set of pre-configured Clojure project tools.

### Changes

- Allow using `npx nbb` as `cider-nbb-command`.
- [#3281](https://github.com/clojure-emacs/cider/pull/3281): Replace newline chars with actual newlines in `*cider-test-report*` buffer, for prettier error messages.
- Bump the injected `cider-nrepl` to 0.30.
- [#3219](https://github.com/clojure-emacs/cider/issues/3219): Disable by default forcing the display of output when the REPL prompt is at the first line of the of the REPL window. This behavior is desirable, but very slow and rarely needed. It can be re-enabled by setting `cider-repl-display-output-before-window-boundaries` to `t`.
- [#3335](https://github.com/clojure-emacs/cider/issues/3335): Disable the Paredit binding of RET in cider-repl-mode buffers, which can cause unexpected behaviour by appearing to hang instead of evaluating forms.
- [#3307](https://github.com/clojure-emacs/cider/issues/3307): Make eldoc highlighting on emacs special forms better match the location of the point when latest `cider-nrepl` is used.

## 1.6.0 (2022-12-21)

### New features

- [#3278](https://github.com/clojure-emacs/cider/pull/3278): Introduce integration tests, which also fix a long standing issue with orphaned process on MS-Windows by contracting `taskkill`, if available, to properly kill the nREPL server process tree.
- [#3061](https://github.com/clojure-emacs/cider/issues/3061): Add support for `nbb`.
- [#3249](https://github.com/clojure-emacs/cider/pull/3249): Add support for Clojure Spec 2.
- [#3247](https://github.com/clojure-emacs/cider/pull/3247): Add the `cider-stacktrace-analyze-at-point` and `cider-stacktrace-analyze-in-region` commands to view printed exceptions in the stacktrace inspector.

### Changes

- Bump the injected nREPL version to 1.0.
- [#3061](https://github.com/clojure-emacs/cider/issues/3061): Allow to use `cider-connect-clj` for self-hosted cljs repls (e.g. `nbb`).
- [#3291](https://github.com/clojure-emacs/cider/pull/3291): **Remove** the `'cljs-pending` `repl-type`. It is replaced by `cider-repl-cljs-upgrade-pending`.
- [#3261](https://github.com/clojure-emacs/cider/issues/3261): If user is connecting to nREPL from a TRAMP buffer, use its connection parameters (port, username) for establishing SSH tunnel.

### Bugs fixed

- Remove needless quotes from the choices of `cider-jack-in-auto-inject-clojure`.
- [#2561](https://github.com/clojure-emacs/cider/issues/2561): Disable undo in `*cider-test-report*` buffers.
- [#3251](https://github.com/clojure-emacs/cider/pull/3251): Disable undo in `*cider-stacktrace*` buffers.
- Consecutive overlays will not be spuriously deleted.
- [#3260](https://github.com/clojure-emacs/cider/pull/3260): Scroll REPL buffer in other frame.
- [#3293](https://github.com/clojure-emacs/cider/issues/3293): Can't jack in to more than one `bb` projects.

## 1.5.0 (2022-08-24)

### New features

- [#3226](https://github.com/clojure-emacs/cider/pull/3226): Populate completions metadata, making it possible to change the style of completion via `completion-category-override` or `completion-category-defaults`.
- [#2946](https://github.com/clojure-emacs/cider/issues/2946): Add custom var `cider-merge-sessions` to allow combining sessions in two different ways: Setting `cider-merge-sessions` to `'host` will merge all sessions associated with the same host within a project. Setting it to `'project` will combine all sessions of a project irrespective of their host.
- Support Gradle jack-in via the Gradle wrapper (`gradlew`), instead of just a globally installed `gradle` on the `PATH`.
- Gradle projects can now inject dependencies and middleware as with other build tools (dependency injection requires [Clojurephant](https://github.com/clojurephant/clojurephant) 0.7.0 or higher).
- [#3239](https://github.com/clojure-emacs/cider/issues/3239): Added commands to evaluate and tap last sexp (`cider-tap-last-sexp`) and sexp at point (`cider-tap-sexp-at-point`).

## Changes

- Upgrade clojure-mode to [5.15.1](https://github.com/clojure-emacs/clojure-mode/blob/v5.15.1/CHANGELOG.md).
- Upgrade injected `cider-nrepl` to [0.28.5](https://github.com/clojure-emacs/cider-nrepl/releases/tag/v0.28.5).
- [#3200](https://github.com/clojure-emacs/cider/issues/3200): Improve cider-browse-ns interface to allow selective hiding of var types as well as grouping options.  Include private vars in result list.
- Changed default `cider-gradle-command` to `./gradlew` to use the Gradle wrapper.
- Changed default `cider-gradle-global-options` to `""` (empty, formerly `--no-daemon`).
- [#3234](https://github.com/clojure-emacs/cider/pull/3234): Autocomplete multiple available ports on nREPL connect.

### Bugs fixed

- [#3235](https://github.com/clojure-emacs/cider/issues/3235): Check `name` is a TRAMP file in `cider--client-tramp-filename` via `tramp-tramp-file-p`.

## 1.4.1 (2022-05-25)

## Changes

- Upgrade cider-nrepl to [0.28.4](https://github.com/clojure-emacs/cider-nrepl/releases/tag/v0.28.4).

### Bugs fixed

- [#3195](https://github.com/clojure-emacs/cider/issues/3195): Revert the change that resulted in `(error "Cyclic keymap inheritance")` on `cider-test-run-test`.
- [#3182](https://github.com/clojure-emacs/cider/issues/3182): Don't try to invoke
JVM-specific code outside of JVM Clojure.
- [#3202](https://github.com/clojure-emacs/cider/pull/3202): Fix `cider-eval-ns-form`
  - Do not always perform `undef-all`. Undef only with `C-u` prefix.
  - Fix extraction of namespace name.

## 1.4.0 (2022-05-02)

## New features

- [#3188](https://github.com/clojure-emacs/cider/pull/3188): Add support for `undef-all` op, for removing stale vars and conflicting aliases.
  - Add new command `cider-undef-all`.
  - Existing commands `cider-load-buffer`, `cider-load-file`, and `cider-eval-ns-form` can be called with `C-u` prefix to execute `undef-all` before reloading the ns.
- [#3185](https://github.com/clojure-emacs/cider/pull/3185): Add feature to `cider-eval-in-context` for automatically extracting parent let bindings when called with `C-u` prefix argument.
- Add new interactive command `cider-inspire-me`. It does what you'd expect.
- [#3162](https://github.com/clojure-emacs/cider/pull/3162): Save eval results into kill ring and registers.
  - Add new customization variable `cider-eval-register` to automatically store the last interactive eval result into the specified register.
  - Add interactive command `cider-kill-last-result` to manually save the last eval result into kill ring.

### Changes

- [#3177](https://github.com/clojure-emacs/cider/pull/3177): Apply ANSI colorization to test assertion output.
- Use clojure-mode [5.14.0](https://github.com/clojure-emacs/clojure-mode/blob/v5.14.0/CHANGELOG.md#5140-2022-03-07).

### Bugs fixed

- [#3170](https://github.com/clojure-emacs/cider/issues/3170): Skip ensure repl available checks on xref functions. (this improves the interop with `clojure-lsp`)
- [#3173](https://github.com/clojure-emacs/cider/issues/3173): Locally remove `cider-complete-at-point` from `completion-at-point-functions` instead of killing it as a local variable.
- [#3172](https://github.com/clojure-emacs/cider/issues/3172): Restore the long-lost (but critical) inspirational message on connect.
- [#3186](https://github.com/clojure-emacs/cider/pull/3186): An assortment of small fixes.

## 1.3.0 (2022-03-07)

### New features

- [#3148](https://github.com/clojure-emacs/cider/pull/3148): Display error messages in multiline comment eval results, and in result overlays when `cider-show-error-buffer` is set to `nil`.
- [#3149](https://github.com/clojure-emacs/cider/pull/3149): Add option `'change` to `cider-eval-result-duration`, allowing multiple eval result overlays to persist until the next change to the buffer.

### Changes

- [#3127](https://github.com/clojure-emacs/cider/pull/3040): Strip all exec-opts flags (`-A` `-M` `-T` `-X`) if they exist in `cider-clojure-cli-aliases`. Also addresses a duplicate `:` in the generated `clj` command.
- `cider-jack-in-lein-plugins` no longer affects non-Leiningen projects.
  - Third-party packages should rely on `cider-jack-in-dependencies` instead.
- Upgrade cider-nrepl to [0.28.3](https://github.com/clojure-emacs/cider-nrepl/blob/v0.28.3/CHANGELOG.md#0283-2022-02-22).
- Remove `cider-jdk-src-paths` defcustom since enrich-classpath makes it redundant.
- Remove `cider-resolve-java-class` function since enrich-classpath makes it redundant.

### Bugs fixed

- Upgrade [enrich-classpath](https://github.com/clojure-emacs/enrich-classpath), which fixes various edge cases.
  - Remember: at the moment the enrich-classpath is disabled by default. If you wish to try it out, you can customize `cider-enrich-classpath` to `t`.
  - Also remember: for it to work, on Linux, you'll also have to do something like `sudo apt install openjdk-11-source` (depending on your package manager and JDK of choice).
- [#3145](https://github.com/clojure-emacs/cider/pull/3145): Allow fallback to other `xref` backends if cider-nrepl is not loaded.
- [#3148](https://github.com/clojure-emacs/cider/pull/3148): Fix eval result overlays at point inheriting the faces of following text.
- [#3133](https://github.com/clojure-emacs/cider/issues/3133): Respect `cider-injected-middleware-version`.
- [#3163](https://github.com/clojure-emacs/cider/pull/3163): `cider-clojuredocs`: prevent redundant prompt for a symbol.

## 1.2.0 (2021-12-22)

### New features

- Integrate [enrich-classpath](https://github.com/clojure-emacs/enrich-classpath) by default for Leiningen projects.
  - This enables functionality related to Java sources, javadocs or parsing thereof.
  - This can slightly slow down jack-in for the _first_ time for a given project; later on the related work will be cached.
  - The feature is experimental at this point and needs to be enabled with `(setq cider-enrich-classpath t)`.
- [#2831](https://github.com/clojure-emacs/cider/issues/2831): Add `xref` integration, configured with customizable variables `cider-use-xref` and `cider-xref-fn-depth`.
- [#3017](https://github.com/clojure-emacs/cider/issues/3017): Annotate company completion kinds.
- [#3040](https://github.com/clojure-emacs/cider/pull/3040): Support invoking `cider-clojuredocs` within the `*clojuredocs*` buffer.
- Make it possible to specify the version of `cider-nrepl` to use with `cider-jack-in`. See `cider-injected-middleware-version`.
- Make it possible to specify the version of nREPL to use with `cider-jack-in`. See `cider-injected-nrepl-version`.
- Upgrade `cider-nrepl`, `Orchard` and `clj-suitable` for pulling their latest bugfixes.
- Add support for babashka projects to `cider-jack-in`.
- Introduce `cider-jack-in-lein-middlewares` defcustom.
- [#3093](https://github.com/clojure-emacs/cider/pull/3093): Make `see-also`s clickable in ClojureDocs buffers.
- [#3044](https://github.com/clojure-emacs/cider/pull/3044): Dynamically upgrade nREPL connection. See `cider-upgrade-nrepl-connection`.

### Bugs fixed

- [#3022](https://github.com/clojure-emacs/cider/issues/3022): Handle empty stacktraces, pointing users to docs about the `OmitStackTraceInFastThrow` JVM optimization.
- [#3020](https://github.com/clojure-emacs/cider/issues/3020): Fix session linking on Windows, e.g. when jumping into a library on the classpath.
- [#3031](https://github.com/clojure-emacs/cider/pull/3031): Fix `cider-eval-defun-up-to-point` failing to match delimiters correctly in some cases, resulting in reader exceptions.
- [#3039](https://github.com/clojure-emacs/cider/pull/3039): Allow starting the sideloader for the tooling session.
- [#3041](https://github.com/clojure-emacs/cider/pull/3041): Sideloader: handle binary files, support multiple directories.
- [#3047](https://github.com/clojure-emacs/cider/pull/3047): Fix info/lookup fallback: response has an extra level.
- [#2746](https://github.com/clojure-emacs/cider/issues/2746): Handle gracefully Clojure versions with non-standard qualifiers (e.g. `1.11.0-master-SNAPSHOT`).
- [#3069](https://github.com/clojure-emacs/cider/pull/3069): Fix cursor color changing when it shouldn't in `evil-mode`.
- [#3071](https://github.com/clojure-emacs/cider/issues/3071): Use `xref` instead of `etags` to push point to marker stack.
- [#3074](https://github.com/clojure-emacs/cider/issues/3074): Recognize `pwsh` as a `powershell` executable.

### Changes

- Drop support for Emacs 25 (this tracks upstream deps like `parseedn` that no longer support Emacs 25 and is line with our compatibility policy for RHEL and Debian).

## 1.1.1 (2021-05-24)

### Bugs fixed

- [#3014](https://github.com/clojure-emacs/cider/pull/3014): Update Krell repl initialization code to follow latest guidelines as found in Krell wiki.
- [#3012](https://github.com/clojure-emacs/cider/issues/3012): Allow connecting sibling repls from any buffer.
- [#3010](https://github.com/clojure-emacs/cider/issues/3010): Remove `::` auto-resolved keyword expansion logic from `cider-symbol-at-point`, moving it to `cider-browse-spec`.

## 1.1.0 (2021-04-22)

### New features

- [#2930](https://github.com/clojure-emacs/cider/issues/2930): Add new customization variable `cider-test-default-include-selectors` and `cider-test-default-exclude-selectors` for specifying default test selectors when running commands such as `cider-test-run-ns-tests`.
- [#2907](https://github.com/clojure-emacs/cider/issues/2907): Add new customization variable `cider-format-code-options` to specify options used by `cljfmt` to format code when running commands `cider-format-buffer`, `cider-format-region`  and `cider-format-defun`.
- [#3002](https://github.com/clojure-emacs/cider/pull/3002): [Inspector] Make collection member truncation limits configurable.

### Bugs fixed

- [#2871](https://github.com/clojure-emacs/cider/issues/2871): Restore the dynamic code completion (the actual fixes are in `clj-suitable` and `cider-nrepl`).
- [#2993](https://github.com/clojure-emacs/cider/issues/2993): Fix bug where calling `cider-repl-set-ns` for a cljs ns when `cider-repl-require-ns-on-set` is `t` would fail.
- [#2983](https://github.com/clojure-emacs/cider/issues/2983): Update signal description in nrepl server sentinel as a workaround for Emacs bug #46284 affecting v27.1 on Windows.
- [#2941](https://github.com/clojure-emacs/cider/issues/2941): Use main args in alias for clojure cli.
- [#2953](https://github.com/clojure-emacs/cider/issues/2953): Don't font-lock function/macro vars as generic vars.
- [#2964](https://github.com/clojure-emacs/cider/issues/2964): Fix issue with `cider-company-enable-fuzzy-completion` and Helm.
- [#2937](https://github.com/clojure-emacs/cider/issues/2937): Green fringe produced for extra line in rich comment block.
- [#2996](https://github.com/clojure-emacs/cider/issues/2937): Fix debugger incorrectly locating `#_` ignored forms.
- Fix a compatibility issue with Java 15 and fetching fresh ClojureDocs data. (fixed in `cider-nrepl` 0.25.6)
- [#3004](https://github.com/clojure-emacs/cider/pull/3004): Use appropriate coding system when unzipping jars.
- [#2934](https://github.com/clojure-emacs/cider/issues/2934): Enable `eldoc-mode` in existing clojure buffers.

### Changes

- Removed `cider-clojure-cli-parameters` due to clojure-cli jack-in changes.
- Changed the behaviour of `cider-last-sexp` so it returns only the sexp, excluding all whitespace and/or the first newline after.

## 1.0.0 (2020-28-12)

### New features

- [#2909](https://github.com/clojure-emacs/cider/issues/2909): Add new customization variable `cider-inspector-auto-select-buffer` to control the auto selection of the inspector buffer.
- [#2940](https://github.com/clojure-emacs/cider/pull/2940): Add a new customization variable cider-shadow-watched-builds to allow watching several shadow-cljs builds at the same time.

### Bugs fixed

- Fix broken links to the docs in REPL warnings (the REPL links included the full CIDER version, but the docs URLs are without the patch version).
- [#2916](https://github.com/clojure-emacs/cider/issues/2916): Fix ordering of dependencies, global-opts and params for Clojure CLI projects when calling `cider-jack-in`.
- [#2929](https://github.com/clojure-emacs/cider/issues/2929): Fix handling of reader tags or metadata when calling `cider-eval-last-sexp-and-replace`.

### Changes

- Bump the injected nREPL version to 0.8.3.
- Bump the injected `cider-nrepl` version to 0.25.5.
- Bump the injected Piggieback version to 0.5.2. See [this issue](https://github.com/nrepl/piggieback/issues/118) for details.
- [#2897](https://github.com/clojure-emacs/cider/pull/2897): Translate paths from CIDER to nREPL and vice-versa.
- Set `cider-prompt-for-symbol` to `nil` by default.

## 0.26.1 (2020-08-14)

### Bugs fixed

- [#2886](https://github.com/clojure-emacs/cider/pull/2886): Don't check for `node`'s presence before starting a browser REPL.
- [#2889](https://github.com/clojure-emacs/cider/pull/2889): Fix a typo in `cider-info-form`.

### Changes

- Bump the injected piggieback version to 0.5.1.

## 0.26.0 (2020-08-03)

### New features

- Add first class support for Babashka (more warnings when you connect to `babashka.nrepl`).
- Add support for nREPL 0.8's `lookup` op.
- Add support for nREPL 0.7's sideloading functionality (experimental).
- Add support for nREPL 0.8's `ls-middleware` op.
- [#2861](https://github.com/clojure-emacs/cider/pull/2861): Add support for the Krell REPL.
- [#2881](https://github.com/clojure-emacs/cider/pull/2881): Add command to evaluate list around point (`cider-eval-list-at-point`).

### Changes

- [#2527](https://github.com/clojure-emacs/cider/issues/2527): Enable auto-clear of REPL buffer by setting a limit to the max buffer size.
- [#2852](https://github.com/clojure-emacs/cider/issues/2852): Convert 1-based column numbers in response map to Emacs' 0-based system.
- Differentiate between more types in `cider-eldoc`. They used to be just `var` and `fn` and now we have additional handling for
macros, special forms and methods.
- No longer fetches ClojureDocs data on first run (it's now bundled with `cider-nrepl`).
- No longer updates the ClojureDocs data automatically on startup (it has to be updated explicitly using `M-x cider-clojuredocs-refresh-cache`).
- Use nREPL 0.8 by default (when doing `cider-jack-in`).

### Bugs fixed

- Handle properly missing file metadata in `cider-doc` buffers, when you eval fallback to obtain var metadata.
- Show eldoc for `.` and `..`.
- [#2860](https://github.com/clojure-emacs/cider/issues/2860): Don't send blank strings in `eldoc` requests.
- [#2718](https://github.com/clojure-emacs/cider/issues/2718): When calling `cider-pprint-eval-last-sexp-to-comment`, avoid printing empty comment if eval throws error.
- [#2796](https://github.com/clojure-emacs/cider/issues/2796): Closing CIDER connection will disable the debug minor mode on clojure buffers.

## 0.25.0 (2020-06-04)

### New features

- [#2482](https://github.com/clojure-emacs/cider/pull/2842): Improvements to CIDER Inspector.
  - New defcustom `cider-inspector-skip-uninteresting` to control whether to skip over nils, numbers and keywords when navigating between values in the inspector buffer.
  - New defcustom `cider-auto-inspect-after-eval` to control whether a visible inspector buffer is updated with the last evaluated result.
- [#2833](https://github.com/clojure-emacs/cider/pull/2833): Save command history for jack-in with universal arg.
- [#2828](https://github.com/clojure-emacs/cider/pull/2828): Bind "L" to toggle display of locals during a debug session.
- [#2800](https://github.com/clojure-emacs/cider/pull/2800): Add support for force-out debugger command.
- Add support for nREPL 0.8 `completions` op. It's used if `cider-nrepl` is not available.
- Add `browser` to the list of supported ClojureScript REPL types.
- Add an interactive command to toggle Clojure font-locking in the REPL (`cider-repl-toggle-clojure-font-lock`).
- Add a defcustom controlling nREPL's print buffer size (`cider-print-buffer-size`). It's set to 4K by default, nREPL own default is 1k.

### Changes

- [#2826](https://github.com/clojure-emacs/cider/pull/2826): Add support for symbols with quotes and resolving of ns-aliased keywords in `cider-symbol-at-point`.
- [#2617](https://github.com/clojure-emacs/cider/pull/2617): Add menu bar entry for `Insert last sexp in REPL`.
- Removed support for the Nashorn ClojureScript REPL. (it was removed upstream in ClojureScript)
- [#2825](https://github.com/clojure-emacs/cider/issues/2825): Disable support for displaying images in the REPL. (set `cider-repl-use-content-types` to re-enable it)
- [#2850](https://github.com/clojure-emacs/cider/issues/2850): Ensure you're in the middle of a window after commands like `cider-find-var`.

### Bugs fixed

- [#2839](https://github.com/clojure-emacs/cider/pull/2839): Fix symbol-at-point on var-quoted symbols.
- [#2807](https://github.com/clojure-emacs/cider/pull/2807): Fix require-repl-utils for shadow-cljs repls.
- [#1971](https://github.com/clojure-emacs/cider/issues/1971), [#2628](https://github.com/clojure-emacs/cider/issues/2628): Don't try to font-lock multi-chunk results in the REPL.
- [#2816](https://github.com/clojure-emacs/cider/issues/2816): Update eldoc to work with Emacs 28.1.

## 0.24.0 (2020-02-15)

### New features

- [#2744](https://github.com/clojure-emacs/cider/pull/2744): Add startup commands to REPL banner.
- [#2499](https://github.com/clojure-emacs/cider/issues/2499): Add `cider-jump-to-pop-to-buffer-actions`.
- [#2738](https://github.com/clojure-emacs/cider/pull/2738): Add ability to lookup a function symbol when cursor is at the opening paren.
- [#2735](https://github.com/clojure-emacs/cider/pull/2735): New debugger command `P` to inspect an arbitrary expression, it was previously bound to `p` which now inspects the current value.
- [#2729](https://github.com/clojure-emacs/cider/pull/2729): New cider inspector command `cider-inspector-def-current-val` lets you define a var with the current inspector value.

### Changes

- [#2781](https://github.com/clojure-emacs/cider/pull/2781): Extend `cider-doc-xref-regexp` to recognize `[[var]]` syntax  and fully qualified symbols as xref links in cider-doc buffers.
- [#2731](https://github.com/clojure-emacs/cider/pull/2731): Make the in-buffer debugging menu customizable via `cider-debug-prompt-commands`.

### Bugs fixed

- [#2787](https://github.com/clojure-emacs/cider/issues/2787): Fix nrepl process naming collision when using `nrepl-hide-special-buffers`.
- [#2739](https://github.com/clojure-emacs/cider/pull/2739): Start built-in shadow-cljs build profiles correctly (node-repl, browser-repl).
- [#2730](https://github.com/clojure-emacs/cider/pull/2730): Require REPL utilities into current namespace not just `user` ns.
- [#2614](https://github.com/clojure-emacs/cider/issues/2614): Fix error highlighting in source buffers for Clojure 1.10.
- [#2733](https://github.com/clojure-emacs/cider/issues/2733): Restore compatibility with Emacs 25.3.

## 0.23.0 (2019-10-08)

### New features

- New configuration variable `cider-result-overlay-position` determining where debugger and inline eval result overlays should be displayed. Current options are 'at-eol and 'at-point.
- [#2606](https://github.com/clojure-emacs/cider/pull/2606): Defcustom `cider-path-translations` for translating paths from nREPL messages (useful where a file appears to be somewhere, but it's actually somewhere else).
- [#2698](https://github.com/clojure-emacs/cider/pull/2689): Infer figwheel builds automatically.
- New command `cider-clojuredocs-refresh-cache`.

### Changes

- [#2711](https://github.com/clojure-emacs/cider/pull/2711): `cider-selector` has more robust handling for edge cases.
- [#2572](https://github.com/clojure-emacs/cider/issues/2572): Make it possible to a start a one off ClojureScript REPL without defining a new REPL type.
- Dynamic cljs completions (via suitable) can be disable by setting `cider-enhanced-cljs-completion-p` to nil.

### Bugs fixed

- [#2715](https://github.com/clojure-emacs/cider/issues/2715): Fix the `shadow-cljs` presence check.
- [#2705](https://github.com/clojure-emacs/cider/issues/2705): Middleware version check looks at only at the minor version for comparison (when the major version is 0) and ensures a matching major and a minor >= required otherwise.
- Fixed some bugs related to the new suitable-powered ClojureScript code completion (this was fixed by upgrading the `suitable` used by `cider-nrepl`).
- Remove a misplaced error message when doing `clojuredocs-lookup`.
- [#2721](https://github.com/clojure-emacs/cider/issues/2721): Handle properly symbols ending in `.` (e.g. `SomeRecord.`).

## 0.22.0 (2019-09-01)

### New features

- [#2656](https://github.com/clojure-emacs/cider/issues/2656): Base64 encode clojure command and arguments on jack-in when `cider-clojure-cli-command` is `"powershell"` to avoid escaping issues. If no `clojure` command is found on Windows `cider-clojure-cli-command` defaults to `"powershell"`.
- Allow editing of jack in command with prefix or when `cider-edit-jack-in-command` is truthy.
- New defcustom `cider-repl-require-ns-on-set`: Set it to make cider require the namespace before setting it, when calling `cider-repl-set-ns`.
- [#2611](https://github.com/clojure-emacs/cider/issues/2611): Add `eval`-based classpath lookup fallback. It's used when cider-nrepl is not present.
- [#2611](https://github.com/clojure-emacs/cider/issues/2611): Add `eval`-based var info lookup fallback. It's used when cider-nrepl is not present.
- [#1840](https://github.com/clojure-emacs/cider/issues/1840): Add a command to find runtime function references (`cider-xref-fn-refs`).
- Add a command to find runtime function dependencies (`cider-xref-fn-deps`).
- Add a menu to the inspector.
- Add completion of shadow-cljs build names in the minibuffer when connecting or jacking in.

### Changes

- `cider-use-tooltips` now also controls whether `help-echo` is used.
- `cider-print-options` is now supported by the `pr` option for `cider-print-fn`. The options will now be also used by interactive eval commands that do not use pretty-printing.
- `spec-list` and `spec-form` requests send the current namespace for alias resolution.
- `C-c , C-g` and `C-c C-t C-g` cancel the key chord instead of rerunning the last test. The respective command has been moved to `C-c , C-a`, `C-c , a`, `C-c C-t C-a` and `C-c C-t a`.
- [#2643](https://github.com/clojure-emacs/cider/issues/2643): **(Breaking)** Stop using the `cider.tasks/nrepl-server` custom task for `cider-jack-in` with Boot.
- [#2647](https://github.com/clojure-emacs/cider/issues/2647): `cider-repl-require-repl-utils` now loads cljs specific REPL utils in cljs buffers.
- [#2689](https://github.com/clojure-emacs/cider/issues/2689): `cider-load-buffer` now takes an optional `callback` that will override the default `cider-load-file-handler`.
- [#2689](https://github.com/clojure-emacs/cider/issues/2689): `cider-load-file-handler` now takes an optional `done-handler` lambda that is run once load is complete.

### Bug fixes

- [#2685](https://github.com/clojure-emacs/cider/pull/2658): Send `exclude-regexps` in apropos under correct key
- Stop cursor moving when initialising the CIDER REPL, when `cider-repl-pop-to-buffer-on-connect` is nil. This fixes a bug introduced by [commit e0aca78b](https://github.com/clojure-emacs/cider/commit/e0aca78ba56425e50ea895c5adc7c0331cee0b19).
- [#2577](https://github.com/clojure-emacs/cider/issues/2577): Ensure user friendly error messages if a REPL connection is expected but none was found in certain situations.
- [#2593](https://github.com/clojure-emacs/cider/issues/2593): The REPL's initial namespace is now set correctly if configured in another tool (e.g. Leiningen's `:init-ns`).
- [#2607](https://github.com/clojure-emacs/cider/pull/2607): Use markers for specifying insertion point for `cider-eval-*-to-comment`commands. This fixes a bug where editing the buffer during a pending evaluation resulted in comments appearing in unintended locations.
- [#2308](https://github.com/clojure-emacs/cider/issues/2308): Don't rely on the classpath in `cider-library-present-p`. Now it does a `require` instead to check if some library is present or not.
- [#2541](https://github.com/clojure-emacs/cider/issues/2541): Hook properly CIDER's code completion machinery.
- [#2659](https://github.com/clojure-emacs/cider/issues/2659): Handle `#shadow/env` reader tags in `cider--shadow-get-builds`.
- [#2676](https://github.com/clojure-emacs/cider/issues/2676): Widen before `cider--file-string`, to allow `cider-load-buffer` to work on narrowed buffers.
- Don't disable `cider-mode` until all CIDER sessions have been closed.

## 0.21.0 (2019-02-19)

### New features

- The `cider-test-run-*` and `cider-ns-refresh-*` commands are now interruptible by the `cider-interrupt` command.
- Many commands now stream printed results back to the client incrementally – meaning it's now possible to, for example, interrupt evaluations while their result is being rendered.
- New option: `cider-repl-init-code`. This is a list of strings containing Clojure code to evaluate when the REPL starts (with bindings for any `set!`-able vars in place). Replaces `cider-print-length` and `cider-print-level`, which are now obsolete.
- New option: `cider-print-quota`. This is a hard limit on the number of bytes that will be returned by any printing operation. This defaults to one megabyte and can be set to `nil` if no limit is desired.

### Changes

- Add new defcustom `cider-switch-to-repl-on-insert`: Set to prevent cursor from going to the REPL when inserting a form in the REPL with the insert-to-repl commands. Replaces obsoleted `cider-switch-to-repl-after-insert-p`
- **(Breaking)** Upgrade to nREPL 0.6.0. This is now the minimum required version.
- **(Breaking)** Upgrade to piggieback 0.4.0. This is now the minimum required version.
- **(Breaking)** Remove `cider.nrepl.middleware.pprint`. All functionality has been replaced by the built-in printing support in nREPL 0.6.
- Option `cider-repl-scroll-on-output` is now obsolete, and the default REPL behavior has changed to _not_ recenter the window. The built-in variable `scroll-conservatively` can be set to 101 (either globally or locally in the REPL buffer) to restore the old behavior. This change has a dramatic positive effect on REPL performance.
- `cider-pprint-fn` and `cider-pprint-options` are now obsolete, replaced by `cider-print-fn` and `cider-print-options`.
- `cider-debug-print-options`, `cider-stacktrace-print-options`, and `cider-repl-pretty-print-width` are now all obsolete, replaced by `cider-print-options`.
- [#2546](https://github.com/clojure-emacs/cider/pull/2546): New defcustom `cider-ns-save-files-on-refresh-modes` to control for which buffers `cider-ns-refresh` should save before refreshing.

### Bug fixes

- Fix values for `cider-preferred-build-tool` variable.
- Fix value and safe property for `cider-allow-jack-in-without-project` variable.
- `cider-ns-save-files-on-refresh` will now save any modified buffers visiting files on the classpath, rather than just in the current project.
- `cider-expected-ns` no longer requires an absolute path as its argument, and now internally handles paths canonically and consistently.
- Fixed a bug causing REPL output to be inserted after the prompt.
- Fixed a bug causing `cider-pprint-eval-last-sexp-to-comment` and `cider-pprint-eval-defun-to-comment` to not insert anything.
- `cider-find-var` now correctly uses a new window when passed a prefix of `-` or a double prefix argument.

## 0.20.0 (2019-01-14)

### New features

- Make it possible to pass an options map to the currently selected pprint function via `cider-pprint-options`.
- Add support for zprint.
- Make it possible to eval and pprint in the scratch buffer using `C-u C-j`.
- [#2532](https://github.com/clojure-emacs/cider/pull/2532): Add support for `CompilationException` dynamic source location discovery.

### Changes

- [#2496](https://github.com/clojure-emacs/cider/issues/2496): Replace CIDER's pprint implementation with nREPL 0.5's built-in pprint support.
- [#2558](https://github.com/clojure-emacs/cider/pull/2558): Load clj, cljc, & cljs (if cljs REPL available) files on `cider-load-all-files` (`C-c C-M-l`). Previously, this only loaded clj files.
- Enable pretty-printing in the REPL by default.

### Bug fixes

- [#2532](https://github.com/clojure-emacs/cider/pull/2532): Fix re-display hangs while dynamically recovering source locations under mouse pointer.
- [#2560](https://github.com/clojure-emacs/cider/pull/2560): Detect REPL type for completion, eldoc and info ops.

## 0.19.0 (2019-01-01)

### New features

- [#2430](https://github.com/clojure-emacs/cider/issues/2375): `cider-find-var` opens archive files inside [AVFS](http://avf.sourceforge.net) folders if AVFS is detected.
- [#2446](https://github.com/clojure-emacs/cider/issues/2446): Implement Sesman friendly sessions to allow for on-the-fly association with sessions from dependency projects and jars.
- [#2253](https://github.com/clojure-emacs/cider/issues/2253): Split `continue` debug command into "continue till next breakpoint" (`c`) and "continue non stop" (`C`) commands.

### Bug fixes

- [#2474](https://github.com/clojure-emacs/cider/issues/2474): Fix incorrect detection of output and out-of-order printing.
- [#2514](https://github.com/clojure-emacs/cider/issues/2514): Don't auto-jump to warnings when `cider-auto-jump-to-error` is set to 'errors-only.
- [#2453](https://github.com/clojure-emacs/cider/issues/2453): Make it possible to debug deftype methods by direct insertion of #dbg and #break readers into the deftype methods.
- [#1869](https://github.com/clojure-emacs/cider/issues/1869),[cider-nrepl#460](https://github.com/clojure-emacs/cider-nrepl/issues/460): Fix `continue` debugger command which was stopping entering debugger on repeated invocations.
- [#2444](https://github.com/clojure-emacs/cider/issues/2444): Reuse dead REPL buffers on new connections.
- [#2441](https://github.com/clojure-emacs/cider/issues/2441): Make it possible to use `C-c C-x` keys without loading cider first (autoload `cider-start-map`).
- [#2440](https://github.com/clojure-emacs/cider/issues/2440): Make `cider-check-cljs-repl-requirements` take effect again.
- [#2439](https://github.com/clojure-emacs/cider/issues/2439): Remove mentions of `cider-toggle-connection-buffer` from the docs.
- [#2435](https://github.com/clojure-emacs/cider/issues/2435): Remove killed REPLs from sessions in client sentinel.
- Fix jack-in from inside of remote buffers.
- [#2454](https://github.com/clojure-emacs/cider/pull/2454): Fix erratic inspector behavior when multiple REPLs are connected
- [#2467](https://github.com/clojure-emacs/cider/pull/2467): Make generic CIDER ops use any available nREPL connection.
- [#2105](https://github.com/clojure-emacs/cider/issues/2105): Fix no comment syntax defined message when loading buffer after running a failing test.
- [#2115](https://github.com/clojure-emacs/cider/issues/2515): Reset the current buffer after `display-buffer`.

### Changes

- [#2482](https://github.com/clojure-emacs/cider/issues/2482): Don't bind nREPL server started by `cider-jack-in` to `::` (use `localhost` instead).
- [#2484](https://github.com/clojure-emacs/cider/pull/2484): Fix issues where some functionality in REPL buffers (like eldoc) was broken.
- [#2484](https://github.com/clojure-emacs/cider/pull/2484): REPL types are now symbols instead of strings.
- [#1544](https://github.com/clojure-emacs/cider/issues/1544): Add a new defcustom `cider-infer-remote-nrepl-ports` to control whether we use tramp/ssh to infer remote ports.  Now defaulting to `nil` (previously it always tried to infer).

## 0.18.0 (2018-09-02)

### New features

- [#2375](https://github.com/clojure-emacs/cider/issues/2375): Move `cider-eval-toplevel-inside-comment-form` into clojure-mode as `clojure-toplevel-inside-comment-form` so `beginning-of-defun` is aware of comment forms.
- Add new `cider-session-name-template` variable for flexible customization of cider session and REPL buffer names.
- Bind `C-c M-r` to `cider-restart`.
- Add new `cider-start-map` keymap (`C-c C-x`) for jack-in and connection commands.
- Add new `cider-ns-map` keymap (`C-c M-n`) for namespace related functionality.
- Allow evaling top level forms in a comment form rather than the entire comment form with `cider-eval-toplevel-inside-comment-form`.
- Create keymap for inserting forms into the REPL at `C-c C-j`.
- Add new defcustom `cider-invert-insert-eval-p`: Set to cause insert-to-repl commands to eval the forms by default when inserted.
- Add new defcustom `cider-switch-to-repl-after-insert-p`: Set to prevent cursor from going to the REPL when inserting a form in the REPL with the insert-to-repl commands.
- Inject piggieback automatically on `cider-jack-in-clojurescript`.
- Introduce a new command named `cider` (`C-c M-x`) that acts as a simple wrapper around all commands for starting/connecting to REPLs.
- [#2305](https://github.com/clojure-emacs/cider/issues/2305): Make it possible to disable the REPL type auto-detection by customizing `cider-repl-auto-detect-type`.
- [#2373](https://github.com/clojure-emacs/cider/issues/2373): Make it possible to configure the welcome message displayed in scratch buffers via `cider-scratch-initial-message`.
- Add the ability to jump to the profiler buffer using `cider-selector`.
- [#1980](https://github.com/clojure-emacs/cider/issues/1980): Echo back missing namespace name on interactive eval (requires nREPL 0.4.3+).
- [#2397](https://github.com/clojure-emacs/cider/pull/2397): Add shadow-select ClojureScript REPL type.
- [#2314](https://github.com/clojure-emacs/cider/pull/2314): Add `cider-ns-reload` and `cider-ns-reload-all` interactive commands.

### Bugs fixed

- [#2317](https://github.com/clojure-emacs/cider/issues/2317): The stdin prompt can now be cancelled.
- [#2328](https://github.com/clojure-emacs/cider/issues/2328): Added `cider-eval-sexp-to-point`.
- [#2310](https://github.com/clojure-emacs/cider/issues/2310): `cider-format-edn-last-sexp` will format the last sexp.
- [#2294](https://github.com/clojure-emacs/cider/issues/2294): Fix setting default stacktrace filters.
- [#2286](https://github.com/clojure-emacs/cider/issues/2286): Fix eldoc issue with images in the REPL.
- [#2307](https://github.com/clojure-emacs/cider/pull/2307): Use a better error when a cljs REPL form cannot be found.
- Fix the broken test selector functionality.
- [#2291](https://github.com/clojure-emacs/cider/issues/2291): `cider-use-tooltips` custom variable works as expected.
- [#2424](https://github.com/clojure-emacs/cider/issues/2424): Fallback to `lein` as the default jack-in command when `clojure` is not present.

### Changes

- **(Breaking)** Move `cider-repl-set-ns`, previously on `C-c M-n`, on `C-c M-n (M-)n` in the `cider-ns-map`.
- **(Breaking)** Move `cider-ns-refresh`, previously on `C-c C-x`, on `C-c M-n (M-)r` in the `cider-ns-map`.
- **(Breaking)** Bump the minimum required Emacs version to 25.1.
- **(Breaking)** Drop support for Java 7 and Clojure(Script) 1.7.
- **(Breaking)** Use session name as part of CIDER buffers names (REPL, server, messages), and obsolete `nrepl-buffer-name-separator` and `nrepl-buffer-name-show-port`. See `cider-session-name-template` and `cider-format-connection-params` for how to customize CIDER buffer names.
- **(Breaking)** Use a custom task (`cider.tasks/nrepl-server`) for `cider-jack-in` with Boot (that's done to provide access to newer nREPL features to users of older versions of Boot).
- Rename `cider-eval-defun-to-point` to `cider-eval-defun-up-to-point`.
- Add support for printing to the current buffer to `cider-eval-defun-up-to-point`.
- Remove `cider-ping` command.
- Remove `cider-visit-error-buffer` in favour of using `cider-selector`.
- Rename `cider-refresh` to `cider-ns-refresh` (and all the related defcustoms).
- **(Breaking)** Rewrote connection management (see <https://docs.cider.mx/cider/usage/managing_connections.html> for details).
- **(Breaking)** `cider-jack-in-clojurescript` now creates only a ClojureScript REPL (use `cider-jack-in-clj&cljs` to create both REPLs).
- [#2357](https://github.com/clojure-emacs/cider/issues/2357): Support both keywords and strings as test selectors (previously it was only strings).
- [#2378](https://github.com/clojure-emacs/cider/pull/2378): Add autoloads target to Makefile.
- Map `cider-pprint-eval-last-sexp` to `C-c C-v (C-)f (C-)e` in the `cider-eval-commands-map`.
- Map `cider-pprint-eval-defun-at-point` to `C-c C-v (C-)f (C-)d` in the `cider-eval-commands-map`.
- Accept bare figwheel-main build names (e.g., `dev`). Previously, a keyword (e.g., `:dev`) was required.
- Stop releasing CIDER and cider-nrepl together. cider-nrepl now has its own release cycle and CIDER introduces `cider-required-middleware-version` to track it.

## 0.17.0 (2018-05-07)

### New features

- [#2248](https://github.com/clojure-emacs/cider/pull/2248): `cider-repl` can now display recognized images in the REPL buffer.
- [#2172](https://github.com/clojure-emacs/cider/pull/2172): Render diffs for expected / actual test results.
- [#2167](https://github.com/clojure-emacs/cider/pull/2167): Add new defcustom `cider-jdk-src-paths`. Configure it to connect stack trace links to Java source code.
- [#2161](https://github.com/clojure-emacs/cider/issues/2161): Add new interactive command `cider-eval-defun-to-point` which is bound to `C-c C-v (C-)z`. It evaluates the current top-level form up to the point.
- [#2113](https://github.com/clojure-emacs/cider/issues/2113): Add new interactive commands `cider-eval-last-sexp-in-context` (bound to `C-c C-v (C-)c`) and `cider-eval-sexp-at-point-in-context` (bound to `C-c C-v (C-)b`).
- Add new interactive command `cider-repl-set-type`.
- [#1976](https://github.com/clojure-emacs/cider/issues/1976): Add new interactive command `cider-connect-clojurescript`.
- Add a menu for `cider-browse-ns-mode`.
- [#2160](https://github.com/clojure-emacs/cider/issues/2160): Make it possible to configure the default `*print-level*` and `*print-length*` via defcustoms (`cider-repl-print-level` and `cider-repl-print-length`).
- New interactive command `cider-cheatsheet` allows you to browse the Clojure Cheatsheet with an Emacs interface.
- [#2191](https://github.com/clojure-emacs/cider/issues/2191): Add support for jacking-in just with the `clojure` command-line tool and `tools.deps`.
- Make it possible to start a Nashorn ClojureScript REPL.
- [#2235](https://github.com/clojure-emacs/cider/pull/2235): Make the REPL ignore blank input rather than evaluating.
- [#2241](https://github.com/clojure-emacs/cider/pull/2241): Make `cider-test-ediff` diff eval'ed values.
- Add support for shadow-cljs to `cider-jack-in`.
- [#2244](https://github.com/clojure-emacs/cider/issues/2244): Display the REPL type in the modeline.
- [#2238](https://github.com/clojure-emacs/cider/pull/2238): Allow specifying predicates for entries in `cider-jack-in-lein-plugins` and `cider-jack-in-nrepl-middlewares`.
- Add support for test selectors. If test all or all loaded is called with a prefix ask for filter test selectors in the minibuffer and only run those tests in the project which match the filters. Add variation of test namespace which asks for filter selectors the same way and only runs a subset of the namespace tests.
- Add a configuration variable allowing to control whether server output should be redirected to the REPL (`cider-redirect-server-output-to-repl`).

### Bugs Fixed

- [#1913](https://github.com/clojure-emacs/cider/issues/1913): Fix `cider-toggle-buffer-connection` to allow cycling of connection and restoring all connections in cljc buffers.
- [#2148](https://github.com/clojure-emacs/cider/issues/2148): Fix `jump to definition` working properly when remote `cider-jack-in` and `cider-connect`.
- Font-lock failed assertions even in tests that were evaluated interactively.
- [#2102](https://github.com/clojure-emacs/cider/issues/2102): Make `cider-format-buffer` handle mismatched parens gracefully.

### Changes

- [#2163](https://github.com/clojure-emacs/cider/issues/2163): Add `cider-browse-spec-regex`, and changed `cider-browse-spec-all` to use it.
- [#2029](https://github.com/clojure-emacs/cider/pull/2154): Make cider-doc use cider-browse-spec functionality to print the spec part of the doc buffer
- [#2151](https://github.com/clojure-emacs/cider/pull/2151): Improve formatting of spec in `cider-doc` buffer.
- Remove support for CLJX.
- Fix `cider-eval-region` masking `clojure-refactor-map` in `cider-repl-mode`.
- [#2171](https://github.com/clojure-emacs/cider/issues/2171): Update `See Also` mappings for Clojure 1.9.
- [#2202](https://github.com/clojure-emacs/cider/issues/2202): Make `cider-jack-in-clojurescript` prompt from the ClojureScript REPL type to use.
- [#2202](https://github.com/clojure-emacs/cider/issues/2202): Don't try to start a ClojureScript REPL before checking whether that's possible or not.
- [orchard#24](https://github.com/clojure-emacs/orchard/pull/24): Inspector now separately renders clickable keys and values when inspecting maps.
- [orchard#24](https://github.com/clojure-emacs/orchard/pull/24): Inspector now remembers the current page of each level of nesting when navigating big and nested collection.
- Require piggieback 0.3 or newer.
- Drops support for Rhino in favour of the modern Nashorn.

## 0.16.0 (2017-12-28)

### New Features

- [#2082](https://github.com/clojure-emacs/cider/pull/2082), [cider-nrepl#440](https://github.com/clojure-emacs/cider-nrepl/pull/440): Add specialized stacktraces for clojure.spec assertions.
- [#2111](https://github.com/clojure-emacs/cider/pull/2111): Add `cider-pprint-eval-last-sexp-to-comment` and `cider-pprint-eval-defun-to-comment`.
- Add a REPL shortcut for `cider-repl-require-repl-utils` (this makes it easy to require common functions like `doc`, `source`, etc. in REPL buffers).
- [#2112](https://github.com/clojure-emacs/cider/issues/2112): Add a new interactive command `cider-find-keyword` (bound to `C-c C-:`).
- [#2144](https://github.com/clojure-emacs/cider/issues/2144): Create a Docker image to mimic the Travis CI environment.

### Changes

- `cider-switch-to-last-clojure-buffer` switches to most recent relevant Clojure(Script) buffer instead of the last "remembered" buffer.
- [cider-nrepl#438](https://github.com/clojure-emacs/cider-nrepl/pull/438): Improve startup time by deferring loading CIDER's middleware until the first usage.
- [#2078](https://github.com/clojure-emacs/cider/pull/2078): Improve startup time by bundling together sync requests during startup.
- `cider-rotate-default-connection` will warn if you use it with only a single active connection.
- `cider-format-buffer` tries to preserve the point position.

### Bugs Fixed

- [#2084](https://github.com/clojure-emacs/cider/issues/2084): Select correct REPL type (clj or cljs) in `cider-switch-to-repl-buffer` conditional on the current buffer.
- [#2088](https://github.com/clojure-emacs/cider/issues/2088): Fix functions defined with `def` being font-locked as vars instead of functions.
- [#1651](https://github.com/clojure-emacs/cider/issues/1651), [cider-nrepl#445](https://github.com/clojure-emacs/cider-nrepl/pull/455): Fix `cider-expected-ns` returns `nil` on boot projects.
- [#2120](https://github.com/clojure-emacs/cider/issues/2120): Fix Travis CI build errors for Emacs versions >25.2.
- [#2117](https://github.com/clojure-emacs/cider/pull/2117): Ensure `cider-repl-result-prefix` is only inserted before the first result chunk.
- [#2123](https://github.com/clojure-emacs/cider/issues/2123): Process properly the Java version in Java 9.

## 0.15.1 (2017-09-13)

### New Features

- [#2083](https://github.com/clojure-emacs/cider/pull/2083): New utility function `cider-add-face`.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): New utility function `cider-run-chained-hook`.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): New `cider-repl-preoutput-hook` that allows custom output processing.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): Highlight clojure.spec keywords in REPL (`cider-repl-highlight-spec-keywords` pre-output processor).

### Changes

- [#2045](https://github.com/clojure-emacs/cider/issues/2045) `*cider-scratch*` buffers are no longer automatically killed on connection quit.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): Jump to other window when clicking on location references in REPL.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): Improve project namespace highlighting in REPLs.
- [#2083](https://github.com/clojure-emacs/cider/pull/2083): Find locations in more cases when clicking on references in REPL.

### Bugs Fixed

- [#2004](https://github.com/clojure-emacs/cider/issues/2004), [#2039](https://github.com/clojure-emacs/cider/issues/2039), [cider-nrepl#420](https://github.com/clojure-emacs/cider-nrepl/issues/420): Fix namespace issues in instrumentation and debugging commands.
- Project-Only stacktrace filter: hide all other tags when viewing project-only stacktrace.
- Fix interactive evaluation in cljc buffers with only one connection.
- [#2058](https://github.com/clojure-emacs/cider/pull/2058): Don't cache ns-forms in buffers with no such forms.
- [#2057](https://github.com/clojure-emacs/cider/pull/2057): Use `cider--font-lock-ensure` for compatibility with Emacs 24.5.
- [cider-nrepl#436](https://github.com/clojure-emacs/cider-nrepl/pull/436): Ensure that `*print-right-margin*` is not ignored by cider-nrepl middleware.
- [cider-nrepl#435](https://github.com/clojure-emacs/cider-nrepl/pull/435): Allow debugging of forms with `#?(:cljs ... :clj ..)` conditionals.
- [cider-nrepl#432](https://github.com/clojure-emacs/cider-nrepl/pull/432): Ensure `pprint` is after `load-file`.

## 0.15.0 (2017-07-20)

### New Features

- [#2050](https://github.com/clojure-emacs/cider/pull/2050): Use `view-mode` for `cider-grimoire` buffers
- Make stacktraces and other location references in REPL clickable.
- Highlight root namespace in REPL stacktraces.
- Filter stacktrace to just frames from your project.
- [#1918](https://github.com/clojure-emacs/cider/issues/1918): Add new commands `cider-browse-spec` and `cider-browse-spec-all` which start a spec browser.
- [#2015](https://github.com/clojure-emacs/cider/pull/2015): Show symbols as special forms _and_ macros in `cider-doc`
- [#2012](https://github.com/clojure-emacs/cider/pull/2012): Support special forms in `cider-apropos` and `cider-grimoire-lookup`.
- [#2007](https://github.com/clojure-emacs/cider/pull/2007): Fontify code blocks from `cider-grimoire` if possible.
- Add support for notifications from the NREPL server.
- [#1990](https://github.com/clojure-emacs/cider/issues/1990): Add new customation variable `cider-save-files-on-cider-refresh` to allow auto-saving buffers when `cider-refresh` is called.
- Add new function `cider-load-all-files`, along with menu bar update.
- Add new customization variable `cider-special-mode-truncate-lines`.
- Add an option `cider-inspector-fill-frame` to control whether the cider inspector window fills its frame.
- [#1893](https://github.com/clojure-emacs/cider/issues/1893): Add negative prefix argument to `cider-refresh` to inhibit invoking of cider-refresh-functions
- [#1776](https://github.com/clojure-emacs/cider/issues/1776): Add new customization variable `cider-test-defining-forms` allowing new test defining forms to be recognized.
- [#1860](https://github.com/clojure-emacs/cider/issues/1860): Add `cider-repl-history` to browse the REPL input history and insert elements from it into the REPL buffer.
- Add new customization variable `cider-font-lock-reader-conditionals` which toggles syntax highlighting of reader conditional expressions based on the buffer connection.
- Add new face `cider-reader-conditional-face` which is used to mark unused reader conditional expressions.
- [#1544](https://github.com/clojure-emacs/cider/issues/1544): Add a new defcustom `nrepl-use-ssh-fallback-for-remote-hosts` to control the behavior of `nrepl-connect` (and in turn that of `cider-connect`) for remote hosts.
- [#1910](https://github.com/clojure-emacs/cider/issues/1910): Add custom company-mode completion style to show fuzzy completions from Compliment.
- Introduce `cider-*-global-options` for customizing options that are not related to tasks.
- [#1731](https://github.com/clojure-emacs/cider/issues/1731): Change code in order to use the new `cider.tasks/add-middleware` boot tasks.
- [#1943](https://github.com/clojure-emacs/cider/pull/1943): Add interactive function to flush Compliment caches.
- [#1726](https://github.com/clojure-emacs/cider/issues/1726): Order keys in printed nrepl message objects.
- [#1832](https://github.com/clojure-emacs/cider/issues/1832): Add new customization variable `cider-eldoc-display-context-dependent-info` to control showing eldoc info for datomic query input parameters.
- Make it possible to disable auto-evaluation of changed ns forms via the defcustom `cider-auto-track-ns-form-changes`.
- [#1991](https://github.com/clojure-emacs/cider/issues/1832): Make it possible to disable the prompt to open a ClojureScript in a browser on connect via `cider-offer-to-open-cljs-app-in-browser`.
- [#1995](https://github.com/clojure-emacs/cider/pull/1995): Add new customization variable `cider-doc-auto-select-buffer` to control cider-doc popup buffer auto selection.
- Ensure that `cider-current-connection` picks the most recently used connection in ambiguous cases.
- Ensure that `cider-switch-to-repl-buffer` picks the most recent REPL buffer if multiple connections are available.
- Add new function `cider-project-connections-types`.

### Changes

- Handle ANSI REPL evaluation created by Puget.
- Drop support for Emacs 24.3.
- Don't try to use ssh automatically when connecting to remote hosts and a direct connection fails. See `nrepl-use-ssh-fallback-for-remote-hosts`.
- [#1945](https://github.com/clojure-emacs/cider/pull/1945): Start nREPL servers bound to `::` by default using `cider-jack-in`.
- Renamed `cider-prompt-save-file-on-load` to `cider-save-file-on-load` and adjust its supported values accordingly (the default now is `'prompt` and `'always-save` is now simply `t`).
- [#2014](https://github.com/clojure-emacs/cider/pull/2014): Unify the format for `forms-str` and `arglists-str`.
- [#2027](https://github.com/clojure-emacs/cider/pull/2027): Mark many custom variables relating to `cider-jack-in` as safe.
- [#2023](https://github.com/clojure-emacs/cider/issues/2023): Make popup-buffer sexp indentation optional.

### Bugs Fixed

- [#2040](https://github.com/clojure-emacs/cider/issues/2040): Fix fontification of conditional expressions in cljc files.
- [#2018](https://github.com/clojure-emacs/cider/issues/2018): Don't delete wrong overlays during code evaluation.
- [#1699](https://github.com/clojure-emacs/cider/issues/1699): Fix "Method code too large!" error that occurred during instrumentation for debugging.
- [#1987](https://github.com/clojure-emacs/cider/issues/1987): Fix: Update faces when disabling a theme
- [#1962](https://github.com/clojure-emacs/cider/issues/1962): Fix performance in fringe overlay placement.
- [#1947](https://github.com/clojure-emacs/cider/issues/1947): Fix error on `cider-jack-in` when `enlighten-mode` is enabled.
- [#1588](https://github.com/clojure-emacs/cider/issues/1588): Redirect `*err*`, `java.lang.System/out`, and `java.lang.System/err` to REPL buffer on all attached sessions.
- [#1707](https://github.com/clojure-emacs/cider/issues/1707): Allow to customize line truncating in CIDER's special buffers.
- [#1876](https://github.com/clojure-emacs/cider/issues/1876): Set pretty-printing width with `cider-repl-pretty-print-width`. If this variable is not set, fall back to `fill-column`.
- [#1875](https://github.com/clojure-emacs/cider/issues/1875): Ensure that loading and evaluation in cljc buffers is performed in both clj and cljs repls.
- [#1897](https://github.com/clojure-emacs/cider/issues/1897): Bind TAB in stacktrace buffers in the terminal.
- [#1895](https://github.com/clojure-emacs/cider/issues/1895): Connect to the same host:port after `cider-restart` if the connection was established with `cider-connect`.
- [#1881](https://github.com/clojure-emacs/cider/issues/1881): Add `cider-cljs-boot-repl` and `cider-cljs-gradle-repl` defcustom and hook `boot-cljs-repl`.
- [#1997](https://github.com/clojure-emacs/cider/pull/1997): Fix a nil error when loading a code buffer and the error buffer is visible.
- [#390](https://github.com/clojure-emacs/cider/issues/390): Workaround for orphaned java process on windows machine after quitting the REPL.

## 0.14.0 (2016-10-13)

### New Features

- [#1825](https://github.com/clojure-emacs/cider/issues/1825): Display test input generated by `test.check`.
- [#1769](https://github.com/clojure-emacs/cider/issues/1769): Display function spec in the doc buffers.
- Add a new interactive command `cider-toggle-request-dispatch`. It allows you to quickly toggle between dynamic and static
request dispatch.
- Add a new interactive command `nrepl-toggle-message-logging`. It allows you to quickly toggle nREPL message logging on and off
within the scope of your current Emacs session.
- [#1851](https://github.com/clojure-emacs/cider/issues/1851): Add a command to rerun the last test ran via `cider-test-run-test`. The new command is named `cider-test-rerun-test` and is about to `C-c C-t (C-)g`.
- [#1748](https://github.com/clojure-emacs/cider/issues/1748): Add new interactive command `cider-pprint-eval-last-sexp-to-repl`.
- [#1789](https://github.com/clojure-emacs/cider/issues/1789): Make it easy to change the connection of the cider-scratch buffer from the mode's menu.
- New interactive command `cider-toggle-buffer-connection`.
- [#1861](https://github.com/clojure-emacs/cider/issues/1861): New interactive commands in message log buffer `nrepl-log-expand-button` and `nrepl-log-expand-all-buttons`.
- [#1872](https://github.com/clojure-emacs/cider/issues/1872): Add new value `display-only` for option `cider-repl-pop-to-buffer-on-connect` that allows for showing the REPL buffer without focusing it.

### Changes

- [#1758](https://github.com/clojure-emacs/cider/issues/1758): Disable nREPL message logging by default due to its negative impact on performance.
- Warn when running `cider-jack-in` without a Clojure project. This behavior is controllable via `cider-allow-jack-in-without-project`.

### Bugs Fixed

- [#1677](https://github.com/clojure-emacs/cider/issues/1677): Interpret `\r` as a newline.
- [#1819](https://github.com/clojure-emacs/cider/issues/1819): Handle properly missing commands on `cider-jack-in`.
- Add option to define exclusions for injected dependencies. Fixes [#1824](https://github.com/clojure-emacs/cider/issues/1824): Can no longer jack-in to an inherited clojure version.
- [#1820](https://github.com/clojure-emacs/cider/issues/1820): Don't try to display eldoc in EDN buffers.
- [#1823](https://github.com/clojure-emacs/cider/issues/1823): Fix column location metadata set by interactive evaluation.
- [#1859](https://github.com/clojure-emacs/cider/issues/1859): Make nREPL message log much faster. `nrepl-dict-max-message-size` custom variable was removed.
- [#1613](https://github.com/clojure-emacs/cider/issues/1859): Check whether a before/after refresh function is resolvable.

## 0.13.0 (2016-07-25)

### New Features

- Add an option `nrepl-prompt-to-kill-server-buffer-on-quit` to control whether killing nREPL server buffer and process requires a confirmation prompt.
- [#1672](https://github.com/clojure-emacs/cider/issues/1672): Allow setting a preferred build tool when multiple are found via `cider-preferred-build-tool`.
- Ensure Clojure version meets minimum supported by CIDER (1.7.0).
- Fringe indicators highlight which sexps have been loaded. Disable it with `cider-use-fringe-indicators`.
- New command: `cider-inspect-last-result`.
- `cider-cljs-lein-repl` now also supports figwheel.
- Option `cider-jack-in-auto-inject-clojure` enables the user to specify a
  version of Clojure for CIDER. This allows the user to override the version
  used in a project, particular if it is lower than minimum required for CIDER.
- Allow the ns displayed by eldoc to be tailored via `cider-eldoc-ns-function`.
- After connecting a ClojureScript REPL, CIDER will try to figure out if it's being served on a port and will offer to open it in a browser.
- [#1720](https://github.com/clojure-emacs/cider/issues/1720): Add a command `cider-eval-sexp-at-point` to evaluate the form around point (bound to `C-c C-v v`).
- [#1564](https://github.com/clojure-emacs/cider/issues/1564): CIDER's internal namespaces and vars are filtered from the ns-browser and apropos functions.
- [#1725](https://github.com/clojure-emacs/cider/issues/1725): Display class names in eldoc for interop forms.
- [#1572](https://github.com/clojure-emacs/cider/issues/1572): Add support for variables in eldoc.
- [#1736](https://github.com/clojure-emacs/cider/issues/1736): Show "See Also" links for functions/variables in documentation buffers.
- [#1767](https://github.com/clojure-emacs/cider/issues/1767): Add a command `cider-read-and-eval-defun-at-point` to insert the defun at point into the minibuffer for evaluation (bound to `C-c C-v .`).
- [#1646](https://github.com/clojure-emacs/cider/issues/1646): Add an option `cider-apropos-actions` to control the list of actions to be applied on the symbol found by an apropos search.
- [#1783](https://github.com/clojure-emacs/cider/issues/1783): Put eval commands onto single map bound to `C-c C-v`.
- [#1804](https://github.com/clojure-emacs/cider/issues/1804): Remember cursor position between `cider-inspector-*` operations.

### Changes

- Simpler keybindings in macroexpand buffer. Expand one step with `m` and all expansions with `a`. Previously was `C-c C-m` and `C-c M-m`.
- Signal an error sooner if the user misconfigured `cider-known-endpoints`.
- `cider-inspect-read-and-inspect` is obsolete. Use `cider-inspect-expression` instead.
- Extremely long overlays are truncated and `cider-inspect-last-result` is recommended.
- Signal `user-error` instead of `error` on jack-in if a project type is not supported.
- Users with `boot.sh` instead of `boot` should customize `cider-boot-command` instead of relying on automatic detection.
- [#1737](https://github.com/clojure-emacs/cider/issues/1737): Show value of locals in debugger tooltip.
- Rebind `cider-eval-last-sexp-and-replace` to `C-c C-v w`.
- Rebind `cider-eval-region` to `C-c C-v r`.
- Rebind `cider-eval-ns-form` to `C-c C-v n`.
- [#1577](https://github.com/clojure-emacs/cider/issues/1577): Show first line of docstring in ns browser.
- `cider-repl-closing-return` (`C-<Return>`) now also completes brackets (`[]`) and curly braces (`{}`) in an expression.

### Bugs fixed

- [#1755](https://github.com/clojure-emacs/cider/issues/1755): Impossible completion for multiple zombie REPL buffers.
- [#1712](https://github.com/clojure-emacs/cider/issues/1712): Bad compilation issue caused when installed along with `nim-mode`.
- Fix arglist display for `def` in the doc buffer.
- Use `cider-apropos-select` instead of `cider-apropos` in `cider-apropos-documentation-select`.
- [#1561](https://github.com/clojure-emacs/cider/issues/1561): Use an appropriate font-lock-face for variables, macros and functions in
the ns-browser.
- [#1708](https://github.com/clojure-emacs/cider/issues/1708): Fix `cider-popup-buffer-display` when another frame is used for the error buffer.
- [#1733](https://github.com/clojure-emacs/cider/pull/1733): Better error handling when no boot command is found in `exec-path`.
- Fix orphaned nrepl-messages buffer after `cider-quit`.
- [#1782](https://github.com/clojure-emacs/cider/issues/1782): Disable mouse-over tooltips when `help-at-pt-display-when-idle` is non-nil.
- [#1811](https://github.com/clojure-emacs/cider/issues/1811): Handle properly jack-in commands with spaces in them.

## 0.12.0 (2016-04-16)

### New Features

- Option `cider-use-tooltips` controls the display of mouse-over tooltips.
- `f` key reruns failed tests on the test-report buffer.
- `g` key reruns test at point on the test-report buffer.
- Debugger now supports step-in.
- Improve CIDER's menu-bar menu:
  - Thoroughly reorganize it and split it into 3 separate menus;
  - Add custom-written `:help` strings to some items, and automatically add help strings to the rest;
  - Add a few commands;
  - Grey-out commands that rely on connections while there is no connection.
- Var docstrings are automatically displayed in mouse-over tooltips.
- [#1636](https://github.com/clojure-emacs/cider/pull/1636): New minor-mode `cider-auto-test-mode` for test-driven-development. When activated, tests are rerun after every load-file.
- Javadoc commands take into account the variable `clojure.java.javadoc/*remote-javadocs*`.
- Javadoc also works on classes of the AmazonAWS Java SDK.
- Apropos commands now accept lists of space-separated words as arguments, in addition to regular expressions (similar to Emacs's own apropos commands).
- [#1541](https://github.com/clojure-emacs/cider/issues/1541): New commands `cider-apropos-select` (bound to `C-c C-d C-s`) and `cider-apropos-documentation-select` (bound to `C-c C-d c-e`).
- New function `cider-expected-ns` is like `clojure-expected-ns`, but uses classpath for better results.  See [clojure-mode#372](https://github.com/clojure-emacs/clojure-mode/issues/372).
- A double prefix argument (`C-u C-u`) for `cider-eval-defun-at-point` debugs the sexp at point instead of the entire defun, and offers to create a conditional breakpoint.
- New command `cider-load-all-project-ns` allows you to load all project namespaces.
- Display eldoc for keywords used to get map keys.
- Display eldoc for `Classname.`.
- Display namespace in eldoc.
- [cider-nrepl#313](https://github.com/clojure-emacs/cider-nrepl/issues/313): Selectively suppress user-specified categories of middleware errors from foregrounding stacktrace buffers via the `cider-stacktrace-suppressed-errors` variable.

### Changes

- Doc buffer splits arglists into several lines.
- Changed the face of the words “Macro” and “Special form” in the doc buffer to be easier to see.
- Display multi-line eval overlays at the start of the following line. It looked weird that these overlays started on the middle of a line, but then folded onto the start of following lines.
- [#1627](https://github.com/clojure-emacs/cider/issues/1627): Align the terminology used by `cider-test` with the one used by lein and boot (use the terms `assertion` and `test`).
- Remove the warning about missing nREPl ops.
- [#1420](https://github.com/clojure-emacs/cider/issues/1420): Show stacktrace buffers for sync requests errors.

### Bugs fixed

- [cider-nrepl#329](https://github.com/clojure-emacs/cider-nrepl/pull/329): Fix error instrumenting functions that call clojure.tools.logging.
- [#1643](https://github.cim/clojure-emacs/cider/issues/1643): Running tests no longer deletes unrelated overlays.
- [#1632](https://github.com/clojure-emacs/cider/pull/1632): Redefining a function correctly updates eldoc.
- [#1630](https://github.com/clojure-emacs/cider/pull/1630): The debugger no longer gets confused inside `@` redefs.
- [#1599](https://github.com/clojure-emacs/cider/pull/1599): Don't error when test makes 0 assertions.
- [#1563](https://github.com/clojure-emacs/cider/issues/1563): Handle invalid regular expressions in apropos.
- [#1625](https://github.com/clojure-emacs/cider/issues/1625): Display a more meaningful message when running
an individual test using `C-c C-t t`.
- Fix buffer closing in `cider-close-ancillary-buffers`.
- Dynamic font-locking is also refreshed when a file's namespace depends on a namespace that was changed, so the traced-face should be immediately updated even on functions from another namespace.
- [#1656](https://github.com/clojure-emacs/cider/issues/1656): Apply ansi colors to output when doing eval and print.

## 0.11.0 (2016-03-03)

### New features

- [#1545](https://github.com/clojure-emacs/cider/pull/1545): New feature: Enlighten. See the new Readme section for more information.
- [#1169](https://github.com/clojure-emacs/cider/pull/1169): New command `cider-eval-defun-to-comment`.
- Change default value of `cider-overlays-use-font-lock` to `t`. Unlike before, a value of `t`, causes `cider-result-overlay-face` is to be prepended to the font-lock faces (instead of just not being used).
- `cider-result-overlay-face` default value changed to a background and a box, so it can be prepended to other faces without overriding the foreground.
- [#1518](https://github.com/clojure-emacs/cider/pull/1518): Add `cider-dynamic-indentation` defcustom, to disable dynamic indent functionality.
- Font-lock traced vars.
- New defcustom, `cider-pprint-fn`, allows you to set the function to use when pretty-printing evaluation results.
- [#1432](https://github.com/clojure-emacs/cider/issues/1432): Show explicit error messages when invoking commands with no ClojureScript support.
- [#1463](https://github.com/clojure-emacs/cider/issues/1463): Assume that `cider-connect` is invoked from within a project,
and try to associate the created connection with this project automatically.
- Typing `s` in a debug session shows the current stack.
- Typing `h` (as in *h*ere) skips all sexps until the current point position.
- [#1507](https://github.com/clojure-emacs/cider/issues/1507): Add the ability to control the REPL's scroll on output functionality via `cider-repl-scroll-on-output`.
- [#1543](https://github.com/clojure-emacs/cider/issues/1543): Add some getting started instructions to the welcome banner.
- New command `cider-drink-a-sip`. Use in case you're thirsty for knowledge.
- Make the connection message configurable via `cider-connection-message-fn`. This means now you can have any function (e.g. `cider-random-tip`) provide the second part of the message.
- New command `cider-repl-clear-banners`.
- New command `cider-repl-clear-help-banner`.

### Changes

- [#1531](https://github.com/clojure-emacs/cider/issues/1531) `cider-jack-in` now injects its own dependencies using CLI. Both leiningen and boot are supported. Set `cider-inject-dependencies-at-jack-in` to nil to opt out. Extension point for other tools to inject their own dependencies is `cider-add-repl-dependencies`.
- `cider-inspect` now operates by default on the last sexp. Its behavior can be altered via prefix arguments.
- Requires Clojure(Script) 1.7 or newer.
- Requires Java 7 or newer.
- Improve stacktrace presentation of compiler errors (readability, DWIM point positioning).
- [#1458](https://github.com/clojure-emacs/cider/issues/1458): Separate nREPL messages by connections instead of by sessions.
- [#1226](https://github.com/clojure-emacs/cider/issues/1226): Enable running of all loaded and all project tests.
- Give test commands their own keybinding prefix (`C-c C-t`). Use both single-key and
  `Control` + letter mnemonics for these commands (as for the documentation
  commands).
- `cider-test` commands now have keybindings in `cider-repl-mode`. The keybindings are exactly the same as those in `cider-mode`.
- Changed the binding of `cider-apropos-documentation` to `C-c C-d f` and `C-c C-d C-f` (it was `C-c C-d A`).
- [#1584](https://github.com/clojure-emacs/cider/issues/1584): Don't enable `eldoc-mode` automatically in `cider-repl-mode`.
- [#1585](https://github.com/clojure-emacs/cider/issues/1585): Show the eval command in the debugger's prompt.

### Bugs fixed

- [#1578](https://github.com/clojure-emacs/cider/issues/1578): nrepl-server-filter called with dead process buffer in Windows.
- [#1441](https://github.com/clojure-emacs/cider/issues/1441): Don't popup a buffer that's already displayed.
- [#1557](https://github.com/clojure-emacs/cider/issues/1557): When a sibling REPL is started by hasn't yet turned into a cljs REPL, it won't hijack clj requests.
- [#1562](https://github.com/clojure-emacs/cider/issues/1562): Actually disable cider-mode when it gets disabled.
- [#1540](https://github.com/clojure-emacs/cider/issues/1540): Fix cider-complete-at-point.
- [cider-nrepl#294](https://github.com/clojure-emacs/cider-nrepl/issues/294): Handle errors in the `complete-doc` nREPL op.
- [#1493](https://github.com/clojure-emacs/cider/issues/1493): Support special forms in eldoc.
- [#1529](https://github.com/clojure-emacs/cider/issues/1529): Close nREPL message buffer when you quit its matching connection.
- [#707](https://github.com/clojure-emacs/cider/issues/707): Better support clojure.test/with-test.
- Fix namespace navigation in the namespace browser.
- [#1565](https://github.com/clojure-emacs/cider/issues/1565): Fix font-locking in apropos buffers.
- [#1570](https://github.com/clojure-emacs/cider/issues/1570): Handle properly rest params in eldoc.

## 0.10.2 (2016-01-27)

### Changes

- `cider-current-connection` actually, really considers major mode before `cider-repl-type`.

### Bugs fixed

- [#1521](https://github.com/clojure-emacs/cider/pull/1521): Don't assume the REPL buffer is in the current frame in `cider-repl--show-maximum-output`.

## 0.10.1 (2016-01-05)

### Changes

- Suppress eldoc when the current sexp seems to be too large.
- [#1500](https://github.com/clojure-emacs/cider/pull/1500): Improve the performance of REPL buffers by using text properties instead of overlays for ANSI coloring.
- `cider-current-connection` considers major mode before `cider-repl-type`.

### Bugs fixed

- [#1450](https://github.com/clojure-emacs/cider/pull/1450): Fix an error in `cider-restart` caused by a reference to a killed buffer.
- [#1456](https://github.com/clojure-emacs/cider/issues/1456): Don't font-lock buffer if font-lock-mode is OFF.
- [#1459](https://github.com/clojure-emacs/cider/issues/1459): Add support for dynamic dispatch in scratch buffers.
- [#1466](https://github.com/clojure-emacs/cider/issues/1466): Correctly font-lock pretty-printed results in the REPL.
- [#1475](https://github.com/clojure-emacs/cider/pull/1475): Fix `args-out-of-range` error in `cider--get-symbol-indent`.
- [#1479](https://github.com/clojure-emacs/cider/pull/1479): Make paredit and `cider-repl-mode` play nice.
- [#1452](https://github.com/clojure-emacs/cider/issues/1452): Fix wrong ANSI coloring in the REPL buffer.
- [#1486](https://github.com/clojure-emacs/cider/issues/1486): Complete a partial fix in stacktrace font-locking.
- [#1482](https://github.com/clojure-emacs/cider/issues/1482): Clear nREPL sessions when a connection is closed.
- [#1435](https://github.com/clojure-emacs/cider/issues/1435): Improve error display in cider-test.
- [#1379](https://github.com/clojure-emacs/cider/issues/1379): Fix test highlighting at start of line.
- [#1490](https://github.com/clojure-emacs/cider/issues/1490): Don't display the inspector buffer when evaluation fails.

## 0.10.0 (2015-12-03)

### New features

- [#1406](https://github.com/clojure-emacs/cider/issues/1406): When running tests, report test ns in minibuffer messages.
- [#1402](https://github.com/clojure-emacs/cider/pull/1402): When tests pass after previously failing, update the test-report buffer to show success.
- [#1373](https://github.com/clojure-emacs/cider/issues/1373): Add gradle support for `cider-jack-in`.
- Indentation of macros (and functions) [can be specified](https://docs.cider.mx/cider/config/indentation.html#_dynamic_indentation) in the var's metadata, via [indent specs](https://docs.cider.mx/cider/indent_spec.html).
- [Abbreviated printing](https://github.com/clojure-emacs/cider-nrepl/pull/268) for functions multimethods. Instead of seeing `#object[clojure.core$_PLUS_ 0x4e648e99 "clojure.core$_PLUS_@4e648e99"]` you'll see `#function[clojure.core/+]`.
- [#1376](https://github.com/clojure-emacs/cider/pull/1376): Anything printed to `*out*` outside an eval scope is also forwarded to all nREPL sessions connected from CIDER. Normally it would only be sent to the server's `out`.
- [#1371](https://github.com/clojure-emacs/cider/issues/1371): Font-lock deprecated vars with a background color.
- [#1232](https://github.com/clojure-emacs/cider/pull/1232): Add `cider-load-buffer-and-switch-to-repl-buffer`.
- [#1325](https://github.com/clojure-emacs/cider/issues/1325): Jump to error location when clicking on the error message in the stack-trace pop-up.
- [#1301](https://github.com/clojure-emacs/cider/issues/1301): CIDER can do dynamic font-locking of defined variables, functions, and macros. This is controlled by the `cider-font-lock-dynamically` custom option.
- [#1271](https://github.com/clojure-emacs/cider/issues/1271): New possible value (`always-save`) for `cider-prompt-save-file-on-load`.
- [#1197](https://github.com/clojure-emacs/cider/issues/1197): Display some indication that we're waiting for a result for long-running evaluations.
- [#1127](https://github.com/clojure-emacs/cider/issues/1127): Make it possible to associate a buffer with a connection (via `cider-assoc-buffer-with-connection`).
- [#1217](https://github.com/clojure-emacs/cider/issues/1217): Add new command `cider-assoc-project-with-connection` to associate a project directory with a connection.
- [#1248](https://github.com/clojure-emacs/cider/pull/1248): Add <kbd>TAB</kbd> and <kbd>RET</kbd> keys to the test-report buffer.
- [#1245](https://github.com/clojure-emacs/cider/pull/1245): New variable, `cider-overlays-use-font-lock` controls whether results overlay should be font-locked or just use a single face.
- [#1235](https://github.com/clojure-emacs/cider/pull/1235): Add support for syntax-quoted forms to the debugger.
- [#1212](https://github.com/clojure-emacs/cider/pull/1212): Add pagination of long collections to inspector.
- [#1237](https://github.com/clojure-emacs/cider/pull/1237): Add two functions for use with `cider-repl-prompt-function`, `cider-repl-prompt-lastname` and `repl-prompt-abbreviated`.
- [#1201](https://github.com/clojure-emacs/cider/pull/1201): Integrate overlays with interactive evaluation. `cider-use-overlays` can be used to turn this on or off.
- [#1195](https://github.com/clojure-emacs/cider/pull/1195): CIDER can [create cljs REPLs](https://github.com/clojure-emacs/cider#clojurescript-usage).
- [#1191](https://github.com/clojure-emacs/cider/pull/1191): New custom variables `cider-debug-print-level` and `cider-debug-print-length`.
- [#1188](https://github.com/clojure-emacs/cider/pull/1188): New debugging tool-bar.
- [#1187](https://github.com/clojure-emacs/cider/pull/1187): The list of keys displayed by the debugger can be configured with `cider-debug-prompt`.
- [#1187](https://github.com/clojure-emacs/cider/pull/1187): While debugging, there is a menu on the menu-bar listing available commands.
- [#1184](https://github.com/clojure-emacs/cider/pull/1184): When the user kills the REPL buffer, CIDER will offer to kill the nrepl buffer and process too. Also, when the client (repl) process dies, the server (nrepl) process is killed too.
- [#1182](https://github.com/clojure-emacs/cider/pull/1182): New command `cider-browse-instrumented-defs`, displays a buffer listing all definitions currently instrumented by the debugger.
- [#1182](https://github.com/clojure-emacs/cider/pull/1182): Definitions currently instrumented by the debugger are marked with a red box in the source buffer.
- [#1174](https://github.com/clojure-emacs/cider/pull/1174): New command `cider-run`, runs the project's `-main` function.
- [#1176](https://github.com/clojure-emacs/cider/pull/1176): While debugging, cider's usual eval commands will evaluate code in the current lexical context. Additionally, the <kbd>l</kbd> key now inspects local variables.
- [#1149](https://github.com/clojure-emacs/cider/pull/1149): [Two new ways](https://github.com/clojure-emacs/cider#debugging) to debug code, the `#break` and `#dbg` reader macros.
- [#1219](https://github.com/clojure-emacs/cider/pull/1219): The output of `cider-refresh` is now sent to a dedicated `*cider-refresh-log*` buffer.
- [#1219](https://github.com/clojure-emacs/cider/pull/1219): New custom variables `cider-refresh-before-fn` and `cider-refresh-after-fn`.
- [#1220](https://github.com/clojure-emacs/cider/issues/1220): Treat keywords as symbols in lookup commands like `cider-find-var`.
- [#1241](https://github.com/clojure-emacs/cider/pull/1241): Passing a double prefix argument to `cider-refresh` will now clear the state of the namespace tracker used by the refresh middleware. This is useful for recovering from errors that a normal reload would not otherwise recover from, but may cause stale code in any deleted files to not be completely unloaded.
- New defcustom `cider-result-use-clojure-font-lock` allows you disable the use of Clojure font-locking for interactive results.
- [#1239](https://github.com/clojure-emacs/cider/issues/1239): New defcustom `cider-refresh-show-log-buffer`, controls the behavior of the `*cider-refresh-log*` buffer when calling `cider-refresh`. When set to nil (the default), the log buffer will still be written to, but not displayed automatically. Instead, the most relevant information will be displayed in the echo area. When set to non-nil, the log buffer will be displayed every time `cider-refresh` is called.
- [#1328](https://github.com/clojure-emacs/cider/issues/1328): Auto-scroll the `*nrepl-server*` buffer on new output.
- [#1300](https://github.com/clojure-emacs/cider/issues/1300): Add the ability to replicate an existing connection with `cider-replicate-connection`.
- [#1330](https://github.com/clojure-emacs/cider/issues/1330): Leverage nREPL 0.2.11's source-tracking feature.
- [#1392](https://github.com/clojure-emacs/cider/issues/1392): Track definitions made in the REPL.
- [#1337](https://github.com/clojure-emacs/cider/issues/1337): Added a command to switch between the Clojure and ClojureScript REPLs in the same project (bound to <kbd>C-c M-o</kbd> in `cider-repl-mode`).

### Changes

- [#1299](https://github.com/clojure-emacs/cider/issues/1299) <kbd>C-c C-k</kbd> and <kbd> C-c C-l</kbd> now dispatch to both the Clojure and ClojureScript REPL (in the same project) when called from a `.cljc` or `.cljx` file.
- [#1397](https://github.com/clojure-emacs/cider/issues/1297) <kbd>C-c M-n</kbd> now changes the ns of both the Clojure and ClojureScript REPL (in the same project) when called from a cljc or cljx file.
- [#1348](https://github.com/clojure-emacs/cider/issues/1348): Drop the dash dependency.
- The usage of the default connection has been reduced significantly. Now evaluations & related commands will be routed via the connection matching the current project automatically unless there's some ambiguity when determining the connection (like multiple or no matching connections). Simply put you'll no longer have to mess around much with connecting-setting commands (e.g. `nrepl-connection-browser`, `cider-rotate-default-connection`).
- [#732](https://github.com/clojure-emacs/cider/issues/732): `cider-quit` and `cider-restart` now operate on the current connection only. With a prefix argument they operate on all connections.
- `nrepl-log-messages` is now set to `t` by default.
- Renamed `cider-repl-output-face` to `cider-repl-stdout-face` and `cider-repl-err-output-face` to `cider-repl-stderr-face`.
- Clearing the REPL buffer is now bound to `C-u C-C C-o`.
- [#1422](https://github.com/clojure-emacs/cider/issues/1422): Don't display mismatching parens error on incomplete expressions in REPL buffers.
- [#1412](https://github.com/clojure-emacs/cider/issues/1412): nREPL messages for separate sessions are tracked in separate buffers.
- Removed `cider-switch-to-repl-command`.
- Renamed `cider-default-repl-command` to `cider-jack-in-default`.

### Bugs fixed

- [#1384](https://github.com/clojure-emacs/cider/pull/1384): Match windows file names in `cider-compilation-regexp`.
- [#1252](https://github.com/clojure-emacs/cider/issues/1252) `cider-repl-clear-buffer` stops working in certain circumstances.
- [#1164](https://github.com/clojure-emacs/cider/pull/1164): Fix an error in `cider-browse-ns--doc-at-point`.
- [#1189](https://github.com/clojure-emacs/cider/issues/1189): Don't show result from automatic ns form evaluation.
- [#1079](https://github.com/clojure-emacs/cider/issues/1079): Don't try to font-lock very long results. The maximum font-lockable result length is controlled by `cider-font-lock-max-length`.

## 0.9.1 (2015-06-24)

### New features

- [#1155](https://github.com/clojure-emacs/cider/pull/1155): The debugger displays overlays highlighting the current sexp and its return value.

### Bugs fixed

- [#1142](https://github.com/clojure-emacs/cider/issues/1142): Don't retrieve nrepl ports when `cider-known-endpoints` entry already contains the port.
- [#1153](https://github.com/clojure-emacs/cider/pull/1153): Fix behavior of `cider-switch-to-current-repl-buffer`.
- [#1139](https://github.com/clojure-emacs/cider/issues/1139): Fix evaluation of ns forms and of forms with unevaluated namespaces.
- Replace `assert` with `cl-assert` (we don't use anything from `cl` now).
- [#1135](https://github.com/clojure-emacs/cider/pull/1135): Fix a corner case with locals display in the debugger.
- [#1129](https://github.com/clojure-emacs/cider/issues/1129): Fix occasional `(wrong-type-argument stringp nil)` on clojure-android.
- [#1122](https://github.com/clojure-emacs/cider/issues/1122): Run client initialization in new client buffer.
- [#1143](https://github.com/clojure-emacs/cider/issues/1143): Handle tests without location metadata.

## 0.9.0 (2015-06-16)

### New features

- [#1109](https://github.com/clojure-emacs/cider/issues/1109): New defcustom `cider-auto-mode`.
On by default, when `nil` don't automatically enable `cider-mode` in all Clojure buffers.
- [#1061](https://github.com/clojure-emacs/cider/issues/1061): New command `cider-find-ns`, bound to <kbd>C-c C-.</kbd>, which prompts for an ns and jumps to the corresponding source file.
- [#1019](https://github.com/clojure-emacs/cider/pull/1019): New file, cider-debug.el.
  Provides a new command, `cider-debug-defun-at-point`, bound to <kbd>C-u C-M-x</kbd>.
  Interactively debug top-level clojure forms.
- New defcustom, `cider-auto-select-test-report-buffer` (boolean).
  Controls whether the test report buffer is selected after running a test. Defaults to true.
- Trigger Grimoire doc lookup from doc buffers by pressing <kbd>g</kbd> (in Emacs) and <kbd>G</kbd> (in browser).
- [#903](https://github.com/clojure-emacs/cider/pull/903): Isolate
  `nrepl-client` connection logic from CIDER. New hooks `cider-connected-hook`
  and `cider-disconnected-hook`.
- [#920](https://github.com/clojure-emacs/cider/issues/920): Support `cider-jack-in` for boot-based projects.
- [#949](https://github.com/clojure-emacs/cider/issues/949): New custom var: `cider-default-repl-command`.
- New code formatting commands - `cider-format-buffer`, `cider-format-region` and `cider-format-defun`.
- New data formatting commands - `cider-format-edn-buffer` and `cider-format-edn-region`.
- New insert region in REPL command - `cider-insert-region-in-repl`.
- Pretty printing functionality moved to middleware, adding support for ClojureScript.
  - New command to eval and pprint result: `cider-interactive-pprint-eval`.
  - `cider-format-pprint-eval` has been removed.
- Warn when used with incompatible nREPL server.
- Allow the prompt to be tailored by adding `cider-repl-prompt-function` and `cider-repl-default-prompt`.
- Support for middleware-annotated completion candidates.
  - `cider-annotate-completion-function` controls how the annotations are formatted.
  - `cider-completion-annotations-alist` controls the abbreviations used in annotations.
  - `cider-completion-annotations-include-ns` controls when to include the candidate namespace in annotations.
- Inspector middleware now relies on `eval` middleware, adding support for ClojureScript.
- Better printing of large amounts of exception cause data in the error buffer.
  - New defcustom, `cider-stacktrace-print-length` (boolean).
- [#958](https://github.com/clojure-emacs/cider/pull/958): Reuse existing repl
  buffers with dead processes. Users are now informed about existing zombie repl
  buffers and are offered the choice to reuse those for new connections.
- New defcustom, `cider-prompt-for-symbol`. Controls whether to prompt for
  symbol when interactive commands require one. Defaults to t, which always
  prompts. Currently applies to all documentation and source lookup commands.
- [#1032](https://github.com/clojure-emacs/cider/issues/1032): New functions, `cider-find-dwim` and
  `cider-find-dwim-other-window`. These functions combine the functionality of `cider-jump-to-var` and
  `cider-jump-to-resource`. Which are now renamed to `cider-find-var` and `cider-find-resource` respectively.
- [#1014](https://github.com/clojure-emacs/cider/issues/1014): A prefix of <kbd>-</kbd> causes `cider-find-var` and
  `cider-find-resource` to show results in other window. Additionally, a double prefix argument <kbd>C-u C-u</kbd>
  inverts the meaning of `cider-prompt-for-symbol` and shows the results in other window.
- [#1062](https://github.com/clojure-emacs/cider/issues/1062): Added completion candidates to `cider-find-resource`.
- Middleware support for Piggieback 0.2.x.
- In the namespace browser, `d` and `s` are now bound to show the documentation
  or the source respectively for the symbol at point.
- [#1090](https://github.com/clojure-emacs/cider/issues/1090): New defcustom,
  `cider-macroexpansion-print-metadata` (boolean). Controls whether metadata of
  forms is included in macroexpansion results. Defaults to nil.

### Changes

- Display the current connection instead of the current namespace in `cider-mode`'s modeline.
- [#1078](https://github.com/clojure-emacs/cider/issues/1078): Removed
  `cider-load-fn-into-repl-buffer`, previously bound to `C-c M-f` in the REPL.
- [#1019](https://github.com/clojure-emacs/cider/pull/1019):
  <kbd>C-u C-M-x</kbd> no longer does `eval-defun`+print-result. Instead it debugs the form at point.
- [#854](https://github.com/clojure-emacs/cider/pull/854): Error navigation now
  favors line information reported by the stacktrace, being more detailed than
  the info reported by `info` middleware.
- [#854](https://github.com/clojure-emacs/cider/pull/854): Add `nrepl-dict` constructor.
- [#934](https://github.com/clojure-emacs/cider/issues/934): Remove
  `cider-turn-on-eldoc-mode` in favor of simply using `eldoc-mode`.
- [#953](https://github.com/clojure-emacs/cider/pull/953): Use `sshx` instead of `ssh` in `cider-select-endpoint`.
- [#956](https://github.com/clojure-emacs/cider/pull/956): Eval full ns form only when needed.
- Enable annotated completion candidates by default.
- [#1031](https://github.com/clojure-emacs/cider/pull/1031): Interactive functions prompt with
  symbol at point as a default value.
- Remapped `cider-grimoire` to <kbd>C-c C-d r</kbd> & <kbd>C-c C-d C-r</kbd>
to avoid conflicts with <kbd>C-g</kbd>.
- [#1088](https://github.com/clojure-emacs/cider/issues/1088): Kill the
source-tracking evaluation hack as it wasn't compatible with ClojureScript.
- Removed `clojure-enable-cider` and `clojure-disable-cider`.

### Bugs fixed

- [#921](https://github.com/clojure-emacs/cider/issues/921): Fixed
non-functioning `cider-test-jump` from test reports.
- [#962](https://github.com/clojure-emacs/cider/pull/962): On error don't auto-jump to tooling files.
- [#909](https://github.com/clojure-emacs/cider/issues/909): Fixed
`cider-repl-set-ns`'s behavior for ClojureScript.
- [#950](https://github.com/clojure-emacs/cider/issues/950): Eval `ns` form in the
`user` namespace when using `cider-interactive-eval`.
- [#954](https://github.com/clojure-emacs/cider/issues/954): Detect properly a project's root
when in buffer that's not visiting a file (e.g. a REPL buffer).
- [#977](https://github.com/clojure-emacs/cider/issues/977): `cider-format-region` now respects indentation of the region start position.
- [#979](https://github.com/clojure-emacs/cider/issues/979): Fixed the inspector buffer popping up needlessly.
- [#981](https://github.com/clojure-emacs/cider/issues/981): Updated `cider-find-file` to use `find-buffer-visiting` instead of `get-file-buffer`.
- [#1004](https://github.com/clojure-emacs/cider/issues/1004): `:repl-env` key is now filtered from exception causes, as it contains unprintably large strings of compiled javascript when using ClojureScript.
- Tunneled ssh connection now deals correctly with the ssh password request.
- [#1033](https://github.com/clojure-emacs/cider/issues/1033): Removed erroneous underlining from stacktrace frames and disabled frame filters in the error buffer.
- The error buffer no longer pops up when there is no error to display.
- `cider-find-resource` now correctly throws an error when no path is provided.
- [#946](https://github.com/clojure-emacs/cider/issues/946): `cider-stacktrace-mode` is now enabled before the error buffer is displayed.
- [#1077](https://github.com/clojure-emacs/cider/issues/1077): Respect `cider-repl-display-in-current-window` in `cider-switch-to-last-clojure-buffer`.

## 0.8.2 (2014-12-21)

### Bugs fixed

- [#867](https://github.com/clojure-emacs/cider/issues/867): Update Grimoire URL to fix (cider-grimoire-lookup) regression due to HTTP 301 (Moved Permanently).
- [#883](https://github.com/clojure-emacs/cider/issues/883): Encode properly the javadoc url.
- [#824](https://github.com/clojure-emacs/cider/issues/824): Fix REPL font-locking.
- [#888](https://github.com/clojure-emacs/cider/issues/888): Handle comments in `cider-repl-mode`.
- [#830](https://github.com/clojure-emacs/cider/issues/830): Stop using `load-file` for most interactive evaluation commands.
- [#885](https://github.com/clojure-emacs/cider/issues/885): Translate nREPL-delivered map keys to symbols before adding as text properties.
- Fix tab completion in `cider-read-from-minibuffer`.
- [#894](https://github.com/clojure-emacs/cider/issues/894): Make it possible to enter any symbol with `cider-read-symbol-name`.
- Report Clojure's version including its qualifier (e.g. `alpha4`) if present.
- Use the `field` text property to make move-beginning-of-line respect the REPL prompt instead of writing our own beginning-of-line commands.

## 0.8.1 (2014-11-20)

### Bugs fixed

- Fixed version mismatch warning on CIDER startup (the actual bug was in `cider-nrepl`).

## 0.8.0 (2014-11-20)

### New features

- `cider-auto-jump-to-error` accepts new option `'errors-only`
- `cider-connect` now asks for remote hosts defined in machine-wide `ssh`
  configuration files and automatically detects running instances of lein
  server, both on local and remote machines.
- New defcustom `cider-stacktrace-print-level`.  Controls the `*print-level*` used when
  pretty printing an exception cause's data.  Defaults to 50.
- New interactive command `cider-undef`.
- New interactive command `cider-clear-compilation-highlights`.
- First pass at a CIDER quick reference card.
- `completion-at-point` now annotates functions, macros and special forms, thus making it
simpler to gain understanding of what you're using (disabled by default).
- When invoked with a prefix argument `cider-quit` doesn't ask for confirmation.
- Enhance stacktrace to definition navigation to work for interactively defined vars.
- New vars: `cider-to-nrepl-filename-function` and `cider-from-nrepl-filename-function`
are used to translate filenames from/to the nREPL server (default Cygwin implementation provided).
- Java classpath browser (`M-x cider-classpath`).
- Clojure namespace browser (`M-x cider-browse-ns` and `M-x cider-browse-ns-all`).
- Added the ability to jump to a definition from a docview buffer.
- New interactive command `cider-close-nrepl-session`.
- New interactive command `cider-describe-nrepl-session`.
- New interactive command `cider-toggle-trace-ns` (mapped to <kbd>C-c M-t n</kbd>)
- New interactive command `cider-repl-require-repl-utils`.
- [#784](https://github.com/clojure-emacs/cider/issues/784): Make it possible to run tests in
the current ns with `C-u C-c ,`.

### Changes

- bencode decoder was rewritten:
  - nREPL dicts are now plists and accessor api is given by `nrepl-dict-p`,
    `nrepl-dict-get` and `nrepl-dict-put`.
  - nested stack is used for decoded messages to avoid re-parsing of incomplete messages
  - queues are used for incoming strings from the server and for the decoded responses
- REPL buffers are now connection buffers for REPL client connections.
- Server and client cranking were isolated into `nrepl-start-server-process` and
  `nrepl-start-client-process`.

- nrepl-client.el refactoring:

  - `nrepl-send-request-sync` was renamed into `nrepl-send-sync-request` to comply
  - with the names of other 'sync' variables.

  - nREPL requests are now named with `nrepl-request:OP` where "OP" stands for
    the type of the request (eval, clone etc.). The following functions
    were renamed:

       `nrepl-send-string` -> `nrepl-request:eval`
       `nrepl-send-string-sync` -> `nrepl-sync-request:eval`
       `nrepl-send-interrupt` -> `nrepl-request:interrupt`
       `nrepl-send-stdin` -> `nrepl-request:stdin`
       `nrepl-describe-session` -> `nrepl-request:describe`
       `nrepl-create-client-session` -> `nrepl-request:clone`

- Renamed `cider-macroexpansion-suppress-namespaces` to `cider-macroexpansion-display-namespaces`.
- [#652](https://github.com/clojure-emacs/cider/issues/652): Suppress eldoc when
an error message is displayed in the minibuffer.
- [#719](https://github.com/clojure-emacs/cider/issues/719) The customization
variable `cider-test-show-report-on-success` controls now, whether to show the
`*cider-test-report*` buffer on passing tests. The default is to not show the
buffer.
- Renamed `cider-toggle-trace` to `cider-toggle-trace-var` and remapped it to <kbd>C-c M-t v</kbd>.

### Bugs fixed

- [#705](https://github.com/clojure-emacs/cider/pull/705): Fixed macroexpansion
bug for `tidy` namespace display.
- Font-lock properly error messages in the REPL resulting from interactive evaluation.
- [#671](https://github.com/clojure-emacs/cider/issues/671): Remove problematic code that was
setting the REPL's initial ns based on lein's `:init-ns` option.
- [#695](https://github.com/clojure-emacs/cider/issues/695): Keep point at
original position when clearing or highlighting test results.
- [#744](https://github.com/clojure-emacs/cider/issues/744): Fix the ability to customize the
lein command invoked by `cider-jack-in`.
- [#752](https://github.com/clojure-emacs/cider/issues/752): Don't assume
`clojure.core/let` is always available as `let`.
- [#772](https://github.com/clojure-emacs/cider/issues/772): Don't try to read Clojure results as
Emacs Lisp code.
- [#631](https://github.com/clojure-emacs/cider/issues/631): Set `file` and `line` metadata when
doing interactive evaluation.
- nREPL sessions are now closed on `cider-quit`.
- Fix minibuffer history for `cider-read-and-eval`.

## 0.7.0 (2014-08-05)

### New features

- New `cider-auto-jump-to-error` control variable for auto jumping to error
  location.
- [#537](https://github.com/clojure-emacs/cider/pull/537): New support for
Java symbol lookup from cider-nrepl's info middleware.
- [#570](https://github.com/clojure-emacs/cider/pull/570): Enable toggling
of the 'all' filter on stacktraces.
- [#588](https://github.com/clojure-emacs/cider/pull/588): New `doc-mode`
for presenting fontified documentation, including Javadoc.
- New interactive command `cider-toggle-trace`.
- `cider-select` can now switch to the `*cider-error*` buffer (bound to `x`).
- [#613](https://github.com/clojure-emacs/cider/issues/613): New `clojure.test`
integration.
- [#22](https://github.com/clojure-emacs/cider/issues/22): New command
`cider-jump-to-resource` (bound to <kbd>C-c M-.</kbd>).
- [#664](https://github.com/clojure-emacs/cider/pull/664): New apropos support:
search function/var names (bound to <kbd>C-c C-d a</kbd>) or documentation
(bound to <kbd>C-c C-d A</kbd>).
- You can view Grimoire's entry for a particular Clojure (built-in) symbol in
Emacs with `cider-grimoire` (<kbd>C-c C-d g</kbd>) or your default browser with
`cider-grimoire-web` (<kbd>C-c C-d h</kbd>).
- `cider-mode` now displays the namespace of the current buffer in the mode-line
  (as SLIME does).

### Changes

- [#597](https://github.com/clojure-emacs/cider/issues/597): Don't process nREPL
  messages unless the whole message has been received.
- [#603](https://github.com/clojure-emacs/cider/pull/603): New variable
`cider-show-error-buffer` to control the behavior of the error buffer. Obsoletes
`cider-popup-on-error`, `cider-popup-stacktraces` and
`cider-repl-popup-stacktraces`.
- `cider-nrepl` is now required. Without it pretty much nothing will work.
- Removed redundant command `cider-src`.
- Renamed `nrepl-log-events` variable to `nrepl-log-messages`.
- Renamed `nrepl-log-events` command to `nrepl-log-messages`.
- Remove redundant `cider-src` command.
- [#582](https://github.com/clojure-emacs/cider/pull/582): Enable efficient
loading of jar/zip resources.
- [#589](https://github.com/clojure-emacs/cider/pull/589): Don't prefer local
paths over tramp by default.
- [#554](https://github.com/clojure-emacs/cider/issues/554): `cider-auto-select-error-buffer` is set to `t` by default.
- [#610](https://github.com/clojure-emacs/cider/pull/610): Present error and
stacktrace info for all exception causes.
- Removed `cider-repl-print-length` config option and
`cider-repl-toggle-print-length-limiting` command.
- Remapped `cider-doc` to <kbd>C-c C-d d</kbd>.
- Remapped `cider-javadoc` to <kbd>C-c C-d j</kbd>
- cider's scratch is now more consistent with an Emacs Lisp scratch buffer.

### Bugs fixed

- [#577](https://github.com/clojure-emacs/cider/pull/577): Fix bencode decoding
of negative integers.
- [#607](https://github.com/clojure-emacs/cider/pull/607): Respect
  `*print-length*` in `cider-pprint-eval-defun-at-point` and
  `cider-pprint-eval-last-sexp`.

## 0.6.0 (2014-04-24)

### New features

- New interactive command `cider-change-buffers-designation`.
- Cider command uses `cider-known-endpoints`.
- [#490](https://github.com/clojure-emacs/cider/pull/490): Dedicated
  support for `company-mode` in `cider-complete-at-point`.
- [#489](https://github.com/clojure-emacs/cider/issues/489): Enable
  cider-jack-in on tramp source buffers.
- [#460](https://github.com/clojure-emacs/cider/issues/460): Support for
cider-nrepl's complete middleware for CLJ/CLJS autocomplete.
- [#465](https://github.com/clojure-emacs/cider/issues/465): Support for
cider-nrepl's info middleware for jump-to-definition.
- [#469](https://github.com/clojure-emacs/cider/issues/469): Add option
`cider-prompt-save-file-on-load`.
- New interactive command `cider-insert-defun-in-repl`.
- New interactive command `cider-insert-ns-form-in-repl`.
- New inspector inspired by SLIME's inspector
- STDERR output is now font-locked with `cider-repl-err-output-face` to make it
visually distinctive from `cider-repl-output-face` (used for STDOUT output).
- New interactive command `cider-scratch`.
- [#521](https://github.com/clojure-emacs/cider/pull/521): New interactive
stacktrace filtering/navigation using cider-nrepl's stacktrace middleware.

### Changes

- [#513](https://github.com/clojure-emacs/cider/issues/513):
  Remove hardcoded use of IDO mode and use `completing-read`.
- Required Emacs version is now 24.1.
- [#486](https://github.com/clojure-emacs/cider/issues/486): Improve
  support for tramp, so tramp paths do not get used in compiled debug
  information.  `cider-jump` still uses tramp filenames to find
  definitions if used in a buffer associated with a tramp file.
- Renamed `cider` command to `cider-connect`.

### Bugs fixed

- [#515](https://github.com/clojure-emacs/cider/issues/515): Fix
inconsistent prompt used for load symbol functions.
- [#501](https://github.com/clojure-emacs/cider/issues/501): Fix
nil appearing in nrepl-server buffer name when no project directory.
- [#493](https://github.com/clojure-emacs/cider/issues/493) Fix rotate connection to handle no
nREPL connection.
- [#468](https://github.com/clojure-emacs/cider/issues/468): Fix
pretty-printing of evaluation results so that `*1` is set properly.
- [#439](https://github.com/clojure-emacs/cider/issues/439): Fix
race condition bug in `cider-restart`.
- [#441](https://github.com/clojure-emacs/cider/issues/441): Fix timing bug in `cider-jack-in`.
- [#482](https://github.com/clojure-emacs/cider/issues/482): Fix jump-to-def for cljx dependency jars.

## 0.5.0 (2014-01-24)

### New features

- <kbd>C-c M-f</kbd> Select a function from the current namespace using IDO and insert into the REPL buffer.
- `cider-read-and-eval` now supports completion and keeps history.
- Added ability to limit the number of objects printed in collections
  by managing `*print-length*`. `cider-repl-print-length` can be used
  to set a limit, and `cider-repl-toggle-print-length-limiting` can be
  used to toggle the enforcement of the limit.
- New config `cider-eval-result-prefix` controls the prefix displayed before results
from interactive evaluation displayed in the minibuffer.
- New config `cider-repl-result-prefix` controls the prefix displayed before results in the REPL.
- Font-lock interactive evaluation results as Clojure code.
- Added the ability to font-lock input and results in the REPL as Clojure code. This is controlled via
the option `cider-repl-use-clojure-font-lock`.
- Added `cider-pprint-eval-defun-at-point`, a companion to `cider-pprint-eval-last-sexp` which works on the top-level form.
- The REPL buffer name uses host if no project directory available; `*cider-repl*` will appear as `*cider-repl <host>*`.

### Bugs fixed

- [#316](https://github.com/clojure-emacs/cider/issues/316): Honor the `:init-ns` namespace on startup.
- [#436](https://github.com/clojure-emacs/cider/issues/436): Fix an infinite loop when evaluating ns forms.
- [#435](https://github.com/clojure-emacs/cider/issues/435): Fix trampling of `cider-switch-to-repl-buffer` by `cider-switch-to-relevant-repl-buffer`.

## 0.4.0 (2013-12-03)

### New features

- Added new interactive command `cider-read-and-eval` (bound to `C-c M-:` in `cider-mode`).
- Added new interactive command `cider-eval-last-sexp-to-repl` (`C-c M-e`). The command will output the result
of the evaluated code to the REPL buffer, so you can easily play with the output there afterwards.
- Added new interactive command `cider-insert-last-sexp-in-repl` (`C-c M-p`).
- Added new interactive command `cider-eval-last-expression-and-replace` (`C-c C-w`).
- Implemented REPL shortcuts, triggered by pressing `,` at the start of a REPL input line (similar to the ones in SLIME).
- Added new interactive command `cider-ping` to check connectivity with the server.

### Changes

- Renamed `cider-history-size` to `cider-repl-history-size`.
- Renamed `cider-history-file` to `cider-repl-history-file`.
- Renamed `cider-wrap-history` to `cider-repl-wrap-history`.
- Renamed `cider-eval-expression-at-point` to `cider-eval-defun-at-point`.
- Changed `last-expression` to `last-sexp` in a number of functions.

### Bugs fixed

- [#315](https://github.com/clojure-emacs/cider/issues/393): Removed spurious newlines in output.
- [#237](https://github.com/clojure-emacs/cider/issues/237): Don't swallow output from futures.
- Create non-existing namespaces, when evaluating code in Clojure buffers.

## 0.3.1 (2013-10-29)

- Fix REPL init

## 0.3.0 (2013-10-28)

### New features

- The variable `cider-repl-display-in-current-window` controls whether the REPL should be displayed in the current window when switched to.
- `cider-repl-set-ns` can now be invoked in the REPL.
- The content of `.nrepl-port`, if present, will be used as the
  default port for <kbd>M-x nrepl</kbd>. This is in addition to `target/repl-port`.
- Applies ANSI color to all output in the REPL buffer.

### Changes

- Renamed package to CIDER.
- Split package into several files.
- Renamed `cider-interaction-mode` to `cider-mode`.

### Bugs fixed

- [#393](https://github.com/clojure-emacs/cider/issues/393) - Error when evaluating strings with a namespace declaration in them.

## 0.2.0 (2013-10-10)

### New features

- <kbd>C-c M-d</kbd> will display default nREPL connection details.
- <kbd>C-c M-r</kbd> will rotate and display the default nREPL connection.
- Setting the variable `nrepl-buffer-name-show-port` will display the port on which the nREPL server is running.
- The REPL buffer name uses project directory name; `*nrepl*` will appear as `*nrepl project-directory-name*`.
- The nREPL connection buffer name uses project directory name; `*nrepl-connection*` will appear as `*nrepl-connection project-directory-name*`.
- nREPL server buffer name uses project directory name; `*nrepl-server*` will appear as `*nrepl-server project-directory-name*`.
- <kbd>C-c C-Z</kbd> will select the nrepl buffer based on the current namespace.
- <kbd>C-u C-c C-Z</kbd> will select the nrepl buffer based on a user project directory prompt.
- Bind <kbd>C-c C-q</kbd> to `nrepl-quit`
- Added an option to auto-select error popups (`nrepl-auto-select-error-buffer`)
- Made the display of the REPL buffer on connect optional

### Changes

- Renamed `nrepl-mode` to `nrepl-repl-mode`

### Bugs fixed

- <kbd>C-c M-s</kbd> (`nrepl-selector`) was bound to non-existing symbol.
- Fix indentation in REPL buffers.
- Fix `nrepl-doc` on Clojure 1.5

## 0.1.8 (2013-08-08)

### New features

- Evaluate all namespace forms `(ns ...)` in the user namespace.
- Add highlighting of compilation warnings in addition to existing highlighting of errors
- Add support for selecting last Clojure source buffer with keybinding
<kbd>C-c C-z</kbd> (the same as `nrepl-switch-to-repl-buffer`).
- The content of `target/repl-port`, if present, will be used as the
  default port for <kbd>M-x nrepl</kbd>
- Added an extendable slime-style selector command and binding <kbd>C-c M-s</kbd>

### Bugs fixed

- <kbd>M-.</kbd> (`nrepl-jump`) on remote nrepl connection (across OS hosts) has been fixed.

## 0.1.7 (2013-03-13)

### New features

- Add support for multiple nrepl sessions.  A single session is closed with
  `M-x nrepl-close`.  A REPL session is made default with
  `M-x nrepl-make-repl-connection-default`.
- Added support for pretty-printing in the REPL buffer.
- Added a check for the presence of an existing `*nrepl*` buffer before
creating a new one with `nrepl-jack-in` or `nrepl`.
- `M-.` learned about namespaces.
- Added new customization variable `nrepl-popup-stacktraces-in-repl`.
- Added some convenience keybindings to `clojure-mode` -
`nrepl-jack-in` is now bound to <kbd>C-c M-j</kbd> and `nrepl` is
bound to <kbd>C-c M-c</kbd>.
- Added `nrepl-hide-special-buffers` setting to control the display of special
buffers like `*nrepl-server*` and `*nrepl-connection*`.
- Apply ANSI color codes to output sent to nrepl buffers.
- Add a connection browser `nrepl-connection-browser` to allow control of
  multiple connections.
- Add macroexpand key bindings to `nrepl-mode-map`.
- Don't suppress namespaces in macroexpansion.
- Add explicit require of expected namespaces in the REPL buffer.

- Add command `nrepl-pprint-eval-last-expression`.
- Add an event buffer for debugging.
- Allow connections without REPL buffers.
- Add hook `nrepl-file-loaded-hook` which runs on load-file
  completion.
- Expand ido-completion to include "used" variables in addition to
  "interned" variables.

### Bugs fixed

- More accurate matching of filenames in stacktraces.
- Fix #290 - Macroexpand buffer truncates long expansions

## 0.1.6 (2013-01-29)

### New features

- Ported SLIME macroexpansion mode (see README for full documentation)
- Updated macroexpansion to use pprint with code-dispatch
- Eldoc argument highlighting
- Simplify popup buffer quit/restore using `quit-window'.
- Add nrepl-disconnected-hook and disable nrepl when disconnected.
- Get key bindings documentation into the minor mode descriptions (Ivan Necas)
- made the TAB command in the nrepl-mode buffers configurable (Bozhidar Batsov)
- Added convenience function to report the version of nREPL in use. (fogus)
- Shift-Home and Shift-Ctrl-a in repl, which select just the user input when on the input line. (Ivan Kozik)

### Bugs fixed

- Emit server log output at bottom of `*nrepl-server*` buffer. (Brian Rowe)
- Reset nrepl-buffer-ns on nrepl-restart.  Fixes issue #187.
- Implement nrepl-mode as a derived mode. (Bozhidar Batsov)
- fix #194 - stacktrace buffer was not respecting nrepl-popup-stacktraces (Bozhidar Batsov)
- Fix message formatting for results containing "%" (fixes issue #195).
- Fix NPE in nrepl-jump (issue #124).  (cola-zero)
- Fix nrepl to work with fish shell (issue #192). (Dario Bertini)
- Adjusted the javadoc keybinding and mentioned it in the README. (Bozhidar Batsov)
- Fix issue #163 - exclude ns from nrepl-load-file.
- Ignore "killed" and "hangup" events in sentinel (Chris Bilson)
- Clear the correct region when replacing the input line. (Ivan Kozik)
- Fix issue #146.  Include "@" in nrepl-input-complete-p.
- Handle stdout messages that arrive after status "done"

## 0.1.5 (2012-10-22)

### New features

- Support for describe op to determine which server ops are available at startup
- Support for the following server ops (if available): load-file, complete, and javadoc (available in ritz)
- Added nrepl-host and nrepl-port custom variables M-x nrepl default hostname/port
- Ported over the following REPL buffer functions from slime:
    History regexp filtering - M-s nrepl-next-matching-input, M-r nrepl-previous-matching-input
    C-c C-u nrepl-kill-input
    C-c C-n nrepl-next-prompt/C-c C-p nrepl-previous-prompt
- Added nrepl-quit and nrepl-restart commands
- Added menus for nrepl-mode and nrepl-interaction-mode
- Add nrepl-eval-print-last-expression

### Bugs fixed

- Ensure nrepl-eval-sync waits for :done when response is chunked

## 0.1.4 (2012-09-18)

### New features

- Improvements and simplifications for completion (Tassilo Horn)
- Documentation additions and fixes (Ryan Fowler, Nikita Beloglazov, Bozhidar Batsov, Juha Syrjl, Philipp Meier)
- Make completion back-end and error handler configurable (Hugo Duncan)
- Accept host as well as port on connect (Ken Restivo)
- Enable nrepl-interaction-mode in clojurescript-mode (Nelson Morris)
- Emit stdout from interactive evaluations into the REPL buffer

### Bugs fixed

- Fix paredit .. don't make clojure-mode-map parent of nrepl-interaction-mode-map (Tassilo Horn)
- Fixes for ECB interop (Matthew Willson)
- Namespace qualify tooling calls (Justin Kramer)
- Eldoc fixes (Jack Moffitt)
- Fix path quoting in load file for Windows (Philipp Meier)
- Fix nREPL / Emacs error "Unable to resolve symbol: if-let"

## 0.1.3 (2012-08-19)

### New features

- eldoc support for displaying arglists in the minibuffer (Stefan Kamphausen)
- persistent REPL history (Stefan Kamphausen)
- fix for jumbled stacktraces (Ryan Fowler)
- add a doc keybinding for the REPL buffer (Ken Restivo)
- plumbing to support ac-nrepl [https://github.com/purcell/ac-nrepl] (Steve Purcell)
- stdin support (which also provides support for debug-repl
  [https://github.com/GeorgeJahad/debug-repl] and limit-break [https://github.com/technomancy/limit-break])

## 0.1.2 (2012-07-24)

### New features

- convert nrepl-interaction-mode into a major mode
- display stacktrace on eval-error
- change lein command to `lein`
- add fn to eval current buffer's ns
- handle filter messages spanning multiple chunks of output
- Let nrepl-jack-in accept project dir when given a prefix arg.
- C-c C-b nrepl-interrupt
- client session management
- added words of inspiration + version at startup
- Add M-n and M-p to nrepl-mode-map.
- Implement M-.: nrepl-jump-to-def.
- Implement basic completion.
- Implement nrepl-doc.
- Prevent M-p at top of history from pushing position one step further.
- M-n after end of history should blank out input.
- Add M-n and M-p to nrepl-mode-map.
- Implement M-.: nrepl-jump-to-def.

## 0.1.1 (2012-07-11)

- Initial version
