# Refactor of site-pkgs.org: notes, inactive files and key-map issues

## Summary

The refactored `site-pkgs.org` applies every change proposed by the audit,
including those tagged _Low confidence_. Each change is tagged in the code
with a comment of the form `;;; #PNX(ID): description`.

- Size: 10,033 lines and 150 source blocks became 5,520 lines and 85 blocks.
- `use-package` forms: 235 before, 170 after. All 170 macroexpand without
  error in Emacs 29.3 (the container used for checking).
- Markers: 252 `#PNX` comments (179 OBS, 37 DUP, 28 ENH, 4 DEF, 4 NOTE).
- Retired packages: 150, listed one per line in `site-attic-additions.org`.
- IDs `NOTE-01` to `NOTE-04` are extra fixes from the audit notes and from
  the code read while refactoring (see the next section).

Checks performed on the tangled output: the file tangles, every top-level
form can be read, every `use-package` form macroexpands, and no marker
comment lies inside a string (hydra docstrings). Nothing could be run
against the real packages, so runtime behaviour is untested.

## Change index

| ID | Change applied |
| --- | --- |
| OBS-01 | removed `(package-initialize)` and its suppressor |
| OBS-02 | removed the internal lexical-binding variable |
| OBS-03 | `:ensure nil` for built-ins; `restart-emacs` removed |
| OBS-04 | `undo-tree` replaced by `vundo` on `C-x u` |
| OBS-05 | `ace-jump-mode` replaced by `avy` |
| OBS-06 | Projectile family replaced by `project.el` |
| OBS-07 | `company-posframe` removed |
| OBS-08 | Helm and ido leftovers removed |
| OBS-09 | dead version branches removed |
| OBS-10 | disabled and commented-out code removed |
| OBS-11 | `all-the-icons` replaced by `nerd-icons` |
| OBS-12 | grammar sources moved to `tree-sitter-grammars` |
| OBS-13 | gcc-10 snap block replaced by probing |
| OBS-14 | `evil`, `general`, `ha-leader` removed |
| DUP-01 | Company removed; Corfu only |
| DUP-02 | one diagnostics checker per buffer |
| DUP-03 | fixed by the dispatcher (ENH-01) |
| DUP-04 | `python-base-mode` guard |
| DUP-05 | unbalanced hook replaced |
| DUP-06 | Eglot launches basedpyright |
| DUP-07 | Julia: Eglot only, hook fixed |
| DUP-08 | one `.md` mode, `poly-R` enabled |
| DUP-09 | prefix collisions fixed (see ENH-08) |
| DUP-10 | hydras no longer call missing commands |
| DUP-11 | folding: `treesit-fold` and built-ins |
| DUP-12 | `ag`, `wgrep-ag`, `deadgrep` removed |
| DUP-13 | `jinx` removed, flyspell kept |
| DUP-14 | `minions`, `diminish` removed |
| DUP-15 | repeated settings and forms removed |
| ENH-01 | Python LSP dispatcher |
| ENH-02 | Eglot server command |
| ENH-03 | cape bridges for company backends |
| ENH-04 | `h7/diagnostics`, Flycheck off in Eglot |
| ENH-05 | Python interpreter moved to `:config` |
| ENH-06 | consult `:ensure t`, orderless fallbacks |
| ENH-07 | `early-init.el` target, measurement flags |
| ENH-08 | `C-c L` prefix, fewer global binds |
| ENH-09 | hydras repaired |
| ENH-10 | platform guard helpers and `:if` guards |
| ENH-11 | attic list, header note |
| ENH-12 | Behave regexp, `h7/notebook-new` |
| DEF-01 to DEF-03 | eshell and tramp left as is, marked |
| NOTE-01 | `:ensure f` replaced by `:ensure t` |
| NOTE-02 | manual tree-sitter remap removed |
| NOTE-03 | `hl-todo` `:custom` pairs fixed |
| NOTE-04 | `wgrep` `:custom` typo fixed |

### Decisions taken where the audit left a choice

- `.md` files: `markdown-mode` (gfm) was kept; `markdown-ts-mode` and the
  `.md` mapping of `poly-markdown` were removed.
- Spelling: `flyspell` was kept because it is wired in this file; `jinx`
  was removed.
- Search: `consult-ripgrep`, `rg` and `wgrep` were kept.
- Folding: `treesit-fold` plus built-in outline and hideshow; the hook
  lists of `kirigami` were compacted into one `use-package emacs` form.
- Buffer swapping in the hydra: `buf-move` is not installed anywhere in the
  file, so built-in `windmove-swap-states-*` was used.
- Avy keys: `C-:`, `C-c j` and `M-g w`. `C-'` is not used because
  `site-keys.el` binds it in the CUA keymaps (lines 98 to 100).

## Inactive Configuration Files

Judged from the keymap scan and the documented load order of
`site-boot.el`, which was not provided.

- `site-load.el`: appears dead. It has 296 scan hits and none is
  uncommented; it is the legacy branch for Emacs older than 24.3.
- `site-init.el`: appears dead. It also has 296 scan hits; 148 distinct
  lines are uncommented and 86 of them also occur in `site-keys.el`, so it
  looks like an older copy of it.
- `site-attic.org`: not loaded by design; append
  `site-attic-additions.org` to it.
- `site-config.org`: not loaded; no scan hits, so no verdict is possible
  from the provided files. Check for references with
  `rg -n "site-config" ~/.emacs-site`.
- `site-custom.el`: not loaded; no verdict from the provided files. Check
  that `custom-file` does not point to it.
- `site-local.el`: not loaded; no verdict from the provided files. It may
  be superseded by `~/.emacs-local.el`.
- `site-pkgs.el`: not dead, but a generated file; it must be re-tangled
  after replacing `site-pkgs.org`.

## Key-map Issues

### In site-pkgs.org (use-package blocks)

- key: "M-s d" in `site-pkgs.org`: `consult` (`consult-find`) conflicts with
  the `grep` block (`find-grep-dired`); the last block loaded wins.
- key: "M-s G" in `site-pkgs.org`: `consult-git-grep` conflicts with `grep`
  in the same way.
- key: "C-c h" in `site-pkgs.org`: `consult-history`, but the REFS table
  documents "code/navigation Hydra". The hydras are on `C-c 0` to `C-c 7`.
- key: "C-x C-r" in `site-pkgs.org`: `recentf` binds `recentf-open-files`,
  while the REFS table documents `consult-recent-file`.
- key: "C-c i", "C-c m", "C-c k" and "C-c h" in `site-pkgs.org`: consult
  uses the user-reserved `C-c <letter>` space; any mode that binds the
  same letter will shadow it.
- key: "C-." and "C-;" in `site-pkgs.org`: `embark-act` and `embark-dwim`
  are shadowed in flyspell buffers by flyspell defaults (needs
  verification with `C-h k`).
- key: "M-c M-e", "M-c M-j" and "M-c M-r" in `site-pkgs.org`: bound twice
  in the ESS block (`ess-mode-map` and the extra map); verify which wins.
- key: "Ctrl-KP-Prior", "Ctrl-KP-Next", "Meta-KP-Prior" and "Meta-KP-Next" in
  `site-pkgs.org`: ported to `markdown-mode-map`, but `site-keys.el` binds
  the same keys globally (`other-frame`, `other-window`); behaviour now
  differs between Markdown and other buffers.
- key: "C-c L ..." in `site-pkgs.org`: new shared prefix for lsp-mode and
  Eglot; `C-c L E` and `C-c L S` are bound only in Python buffers.
- key: "C-c f" in `site-pkgs.org`: `treemacs` only. The `fontaine` binding
  was in a disabled block and is gone.
- key: "C-c j" in `site-pkgs.org`: new, `avy-goto-char-timer`.

### In site-keys.el (legacy overrides, function keys, keypad)

- key: "C-SPC" in `site-keys.el` (line 319): `completion-at-point` replaces
  `set-mark-command`. `M-SPC` (line 318) is mapped to `cua-set-mark` to
  compensate, and Corfu already uses `C-M-i` and `TAB`. Remove line 319.
- key: "C-t" in `site-keys.el` (line 799): `forward-char` shadows
  `transpose-chars`.
- key: "C-f" in `site-keys.el` (line 800): `consult-line` shadows
  `forward-char`, and duplicates `M-s l` from consult. Not documented in the
  REFS table.
- key: "F4" in `site-keys.el` (line 454): `vimish-fold-toggle` is undefined
  now that `vimish-fold` is gone. Use `treesit-fold-toggle`.
- key: "Ctrl-F4" in `site-keys.el` (line 456):
  `vimish-fold-refold-all-from-marks` is undefined. Use
  `treesit-fold-close-all`.
- key: "Ctrl-Shift-F4" in `site-keys.el` (line 457): `vimish-fold-unfold-all`
  is undefined. Use `treesit-fold-open-all`.
- key: "Shift-Meta-F4" in `site-keys.el` (line 458): `vimish-fold` is
  undefined. Use `treesit-fold-close`.
- key: "Shift-F4" in `site-keys.el` (line 455): `hydra-fold/body` works
  again, now on treesit-fold and outline.
- key: "Shift-Meta-F9" in `site-keys.el` (line 522): maps to
  `projectile-run-vterm`, which no longer exists. Use `h7/project-vterm`.
- key: "Ctrl-F9" in `site-keys.el` (lines 510, 514, 518): bound three times
  (`vterm-here`, `multi-term`, `ansi-term`). Check whether the forms sit in
  exclusive branches; `multi-term` is not installed in `site-pkgs.org`.
- key: "F11", "Meta-F11", "Shift-Meta-F11" and "Ctrl-Meta-F11" in
  `site-keys.el` (lines 548 to 560): each is bound twice, with different
  commands (`magit-status` vs `vc-next-action`, `vc-diff` vs
  `vc-version-diff`). Keep one set.
- key: "Ctrl-F11" in `site-keys.el` (line 557): `vc-directory` is an old
  name; `vc-dir` is the current command.
- key: "M-RET", "Ctrl-Meta-F11" in `site-keys.el` (lines 367, 551, 560):
  `toggle-fullscreen` is not a GNU Emacs command; use
  `toggle-frame-fullscreen` (not verifiable: it may be defined in
  `site-func.el`).
- key: "Ctrl-F10", "Shift-F10" and "Shift-Meta-F10" in `site-keys.el`
  (lines 536, 537, 540): `toggle-menubar`, `toggle-toolbar` and
  `toggle-gutter` are XEmacs-era names; use `menu-bar-mode` and
  `tool-bar-mode` (not verifiable from the provided files).
- key: "kp-subtract" and "kp-add" in `site-keys.el` (lines 639, 640):
  `xah-cut-line-or-region` and `xah-copy-line-or-region` are not provided by
  any package in `site-pkgs.org`.
- key: "M-DEL" in `site-keys.el` (line 208): `undo` replaces
  `backward-kill-word`; `Meta-KP-Divide` (line 653) is a second `undo`
  binding. `vundo` is on `C-x u`.
- key: "M-f" in `site-keys.el` (line 849): becomes the prefix
  `z-meta-f-prefix`, so `forward-word` is lost on `M-f`; `Ctrl-Right` is the
  replacement (line 131).
- key: "C-," in `site-keys.el` (line 75): `ctl-h7-map` shadows
  `flyspell-goto-next-error` in flyspell buffers. `ranger` is bound twice
  in that map (lines 80 and 81).
- key: "C-'" in `site-keys.el` (lines 98 to 100): CUA binds it in three
  keymaps, so it cannot be used for other commands such as avy.
- key: "Meta-Up", "Meta-Down", "Meta-Left" and "Meta-Right" in `site-keys.el`
  (lines 151 to 154): `dired`, `bs-show` and `bs-cycle-*` are global,
  but Org, Markdown and outline modes bind the same keys locally.
- key: "Ctrl-Tab" and "Ctrl-Shift-Tab" in `site-keys.el` (lines 212, 213):
  `bs-cycle-next` and `bs-cycle-previous` shadow `tab-next` and Org's
  global cycling outside Org buffers.
- key: keypad block in `site-keys.el` (lines 124 to 165, 195 to 200, 632
  to 667): about 40 lines repeat arrow and navigation bindings for `kp-*`
  keys. Translate the keypad once with `key-translation-map` (as done for
  `kp-delete`, line 648) and delete the duplicates.
- key: "F1" in `site-keys.el` (line 390): the target `help` should be
  `help-command` (needs verification).
- key: "Ctrl-Up", "Ctrl-Down", "Shift-Meta-Up" and "Shift-Meta-Down" in
  `site-keys.el` (lines 124 to 127, 142, 143): `scroll-down-one`,
  `scroll-up-one`, `backward-sexp-mark` and `forward-sexp-mark` are custom
  functions that are not verifiable from the provided files.
- key: "bookmark-map [return]" in `site-keys.el` (line 867): defined at load
  time; it fails if `bookmark-map` is not yet loaded (needs verification).

## Items that need manual verification

All of these were applied, as requested, but have Low confidence.

- `OBS-02`: removal of `internal--get-default-lexical-binding-function`.
- `OBS-03`: `:ensure nil` for `hilit-chg` and `calc`; removal of
  `restart-emacs` and `markdown-ts-mode`.
- `OBS-11`: nerd-icons packages and the glyph `nf-md-note_text` in citar.
- `OBS-12`: repository URLs under `tree-sitter-grammars`.
- `OBS-13`: gcc version list in `h7/snap-gcc`.
- `DUP-04`, `DUP-06`: behaviour of `derived-mode-p` and of
  `eglot-server-programs` keys.
- `ENH-03`: `cape-company-to-capf` for each backend, and `cape-dict` for
  Org word completion.
- `ENH-01`: run `M-x h7/python-lsp-status` in a normal buffer and in a
  `notebooks/` buffer; both must report exactly one client.
- `NOTE-01`: `use-package-ensure-system-package` with `:ensure t`.
- `DUP-08`: `poly-R` was enabled; `flycheck-markdown-markdownlint-cli`
  with `markdownlint-cli2` output needs a check.
