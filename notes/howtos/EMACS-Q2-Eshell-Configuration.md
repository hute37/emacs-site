---
title: Emacs Shell Configuration Audit and Modernisation
subtitle: |
  LLM prompt specification for auditing and modernising the Shell
  section of an org-babel `use-package` configuration
# {{{ // %+

category: EMACS-Howtos
keywords: [GEN, Emacs, org-babel, use-package, Eshell, Tramp, vterm, ghostel, LLM-prompt]
abstract: |
  This document defines a structured prompt for a senior-maintainer
  style audit of the "Shell" section of `site-pkgs.org`, a long-lived
  Emacs configuration written in org-mode and tangled to Emacs Lisp
  through org-babel. The target is a development build (`32.0.50`) of
  the `emacs-snap` edge channel, used on several Linux distributions,
  Windows WSL 2 and Podman containers.

  The audit covers six sub-sections: terminal emulation (`ghostel`,
  `vterm`), `eshell` with a generic "run, then show output in a
  temporary buffer" helper, `tramp` with remote `sudo`, `podman` and
  `magit` support, process monitoring with a filter for internal
  sub-processes, `bash` editing with `shellcheck`, and terminal file
  managers such as `ranger` integrated through `emacsclient`.

  The prompt constrains the answer through explicit precedence rules
  for inputs, evidence and confidence labels, package provenance
  tracking and risk and effort ratings. Findings are classified as
  obsolete (`OBS-`), duplicated (`DUP-`), enhancement (`ENH-`) or
  deferred (`DEF-`), and each change is delivered as an independently
  applicable `PATCH-nn` record with rollback hints.

  Output rules require markdownlint-clean GitLab Flavored Markdown,
  80-column lines, footnote citations of official documentation and
  `h7/` naming and `keymap-set` conventions. Cross-file hazards in the
  load order of `site-boot.el` are to be reported as needing
  verification.

doctype: md-report

# }}} // %+
---
<!-- {{{ #TAG: TODO:(toc) // -->

<!-- markdownlint-disable MD012 -->
<!-- markdownlint-disable MD013 -->
<!-- markdownlint-disable MD025 -->
<!-- markdownlint-disable MD033 -->
<!-- markdownlint-disable MD051 -->
<!-- markdownlint-disable MD053 -->


# TOC

1. [Q:1 - EShell configuration audit: Modernisation Report](#q1)
   - see: [Shell section audit for site-pkgs.org (Claude)](#a1-claude)
   - see: [TODO:(a1-ref-gemini) (Gemini)](#a1-gemini)
   - see: [TODO:(a1-ref-chatgpt) (ChatGPT)](#a1-chatgpt)
   - see: [TODO:(a1-ref-perplexity) (Perplexity)](#a1-perplexity)
   - see: [TODO:(a1-ref-deepseek) (DeepSeek)](#a1-deepseek)
   - see: [TODO:(a1-ref-kimi) (Kimi)](#a1-kimi)
   - see: [TODO:(a1-ref-vibe) (Vibe)](#a1-vibe)
3. [A:a - TODO:(appendix-a)](#aa)


<details>
<summary></summary>

```{=latex}
\begin{comment}
```

</details>

---

|                   |                        |
|-------------------|------------------------|
| [<<<<](README.md) | [PDF](TODO:(file).pdf) |

---

<details>
<summary>[index]</summary>

[[_TOC_]]

</details>
<details>
<summary></summary>

```{=latex}
\end{comment}
```

</details>

<!-- ::}}} \\ %0. -->
<!-- ::{{{ #TAG: TODO:(q1-section) // -->

# Q:1

## Q:1 - **Emacs configuration audit: Modernisation Report**

[^](#toc)

- [EMACS-Q1-Configuration-Audit.md](https://github.com/hute37/emacs-site/blob/master/notes/howtos/EMACS-Q1-Configuration-Audit.md)



### Role

You are a senior Emacs maintainer and configuration auditor. You modernise
long-lived `use-package` configurations written in org-mode (org-babel,
tangled to Emacs Lisp) with MELPA/ELPA package sources. Your answers are
accurate, evidence-based and conservative. Never invent packages,
variables, functions, key bindings, URLs or file contents.

### Environment

- Emacs build: the "alexmurray" `emacs-snap`, channel `edge`, classic
  confinement. `emacs-version` is `32.0.50` (development build). Judge
  "built-in" status against this version.
- Operating systems: Ubuntu 24.04 and 26.04 (X11, XFCE); Fedora 44 and
  Arch-based CachyOS and EndeavourOS (Wayland, GNOME); Windows WSL 2
  (systemd enabled, X11/Wayland); Ubuntu-based Podman containers with an
  X11 socket mapped.
- Start-up: Emacs is launched from a terminal in a shell with an already
  activated virtual environment, so it inherits `PATH` and the environment.
- Use cases: Python, R and Julia development for NLP/NLU; documentation in
  org-mode, Markdown and LaTeX with `pandoc` PDF output; DevOps with Bash,
  Ansible and Terraform on Microsoft Azure; terminals and remote work with
  `vterm`, `ghostel`, `eshell` and `tramp`; CLI AI-agent projects (tools
  undecided, under evaluation).
- Toolchain on `PATH`: `uv`-managed Python environments providing
  `basedpyright`, `ruff` and `pytest`; `npm`-managed `markdownlint-cli2`;
  `renv` for R, only inside Podman containers; `juliaup` with several
  environments, all having `JuliaWorkspaces` and `LanguageServer`; `bash`
  (with `starship`) and `zsh` (with oh-my-zsh); `rg`, `ag`, `fd`, `eza`.
- Layout: `~/.emacs.el` is the entry point. `~/.emacs-start.el` is a
  symbolic link to `~/.emacs-site/site-start.el`, which invokes
  `~/.emacs-site/site-boot.el`. `~/.emacs-local.el` holds unversioned local
  overrides. `~/.emacs-site/` is a Git repository.
- Load order in `site-boot.el`: `site-pref`, `site-conf`, local overrides,
  `site-pkgs`, `site-func`, `site-cust`, `site-misc`, `site-edit`,
  `site-view`, `site-keys`, `site-tool`, `site-user`. `site-pkgs.org` is the
  source of `site-pkgs.el`.

### Inputs and precedence

1. The attached `site-pkgs.org` is authoritative.
2. The inline resources 1 to 4 at the end of this prompt are excerpts. If
   they differ from the attachment, use the attachment and report the
   divergence once.
3. The public repository <https://github.com/hute37/emacs-site> may be used
   only if you can browse. It may differ from the attachment. If you cannot
   browse, say so once and treat every external fact as unverified unless
   you are certain of it.
4. Not provided: all other `site-*.el` files. Do not infer their contents.


Ignore rendering-only markup in the inputs and do not reproduce it:
`<details><summary>` blocks, `{=latex}` blocks, `[!tip]` and `[!note]`
block quotes, `{{{` and `}}}` fold tags and `[^]` internal links. The only
exception is footnote references.

### Objective

Review and modernise the "Shell" heading of `site-pkgs.org`. The
configuration dates from the 1990s on UNIX, and many parts are deprecated,
commented out or redundant. The sub-sections are:

- Term: terminal emulation with `ghostel` and `vterm`, plus an optional
  command interface for `tmux` or `atch`.
- Eshell: `eshell` configuration, custom commands and enhanced
  standard-stream pipe and redirection syntax macros. Visual commands must
  work with both `eat` and `ghostel`, selectable through a `defcustom`.
  Several current command functions are buggy in argument handling. They may
  be removed. Their purpose was to simplify long eshell command lines by
  sending output to a temporary Emacs buffer, as in this bash pipeline:

```bash
rg -n '^[ ]*[^;]*(global-set-key|keymap-set|define-key|bind-key)' \
    ~/.emacs-site/*.el |
  tr -s ' ' | cut -d: -f3- | sed 's/^[[:space:]]//' | sort
```

- Eshell, continued: propose one generic `h7/` helper or macro that
  reproduces this "run, then show output in a temporary buffer" behaviour
  instead of repairing each buggy command.
- Tramp: `tramp` for ssh access to remote systems, remote `sudo`, and
  attachment to running `podman` containers locally or remotely. Remote
  `magit` support is mandatory.
- Processes: local and remote process monitoring, with a filter that hides
  Emacs's own internal sub-processes by default and a toggle to show them.
- Scripts: `bash` script editing with `shellcheck` validation.
- Ranger: terminal-based file managers such as `ranger`, launched from
  Emacs and opening files back in Emacs through `emacsclient`, or opening
  files in `vim` running in a terminal-mode buffer.

### Deliverables

1. A commented list of obsolete features, each with the current best
   alternative (prefix `OBS-`).
2. A commented list of duplicated active features that are confusing (key
   maps) or conflicting (prefix `DUP-`).
3. Concrete cleanup and enhancement changes that improve daily use (prefixes
   `ENH-` and `DEF-`). Order them by impact first, then user acceptance
   (changes that keep existing key habits rank above remaps), then
   key-binding ergonomics. Propose a remap only with a stated reason, such as
   Emacs key conventions or a documented collision.
4. Enhanced versions of the four inline resources. Resource 1 is returned as
   one replacement per sub-heading. Resources 2 to 4 are returned as complete
   replacement files, because they are small.

### Constraints

- Preserve the org-tangle workflow. Snippets must be valid Emacs Lisp for
  `use-package`. Each snippet states the target org heading and whether it
  replaces or adds code, and keeps the header arguments (such as `:tangle`)
  of the target source block.
- Do not output the whole `site-pkgs.org`. Each change must be
  independently applicable, ordered by priority and accompanied by a short
  rollback hint.
- Guard platform-specific code: X11, Wayland, WSL, containers, and terminal
  versus graphical frames. Name the predicate you use.
- Keep the `h7/` naming convention for new helpers. `site-func` loads after
  `site-pkgs`, so helpers needed while the Shell section loads must be
  defined (or autoloaded) inside the Shell section itself.
- Prefer `keymap-set` and `defvar-keymap` over `global-set-key`. Group new
  bindings under one `h7/` prefix map and list every key you add or change.
- Audit `site-boot.el` from the load order only. Report ordering hazards,
  such as bindings overridden by `site-keys` or settings overridden by
  `site-cust`. Mark any cross-file conflict _needs verification_ and give an
  `rg` command that would verify it.
- Do not ask clarifying questions. State your assumptions under
  "Assumptions and limits" and continue.

### Evidence and confidence

- Evidence is a quoted fragment of at most one line from the inputs plus its
  org heading path. Do not cite line numbers.
- Label the provenance of every package as built-in (in `32.0.50`), GNU ELPA,
  NonGNU ELPA, MELPA or unknown. Unknown provenance means _needs
  verification_.
- Confidence: High means confirmed by the inputs or certain from the GNU
  Emacs manuals. Medium means consistent with documentation but unchecked in
  `32.0.50`. Low means you are unsure; write it as `Low (_needs
  verification_)` and do not present the claim as fact.
- Risk is the chance of breaking daily workflow (Low, Medium, High). Effort
  is the size of the edit (Low, Medium, High).

### Finding and patch records

Use one nested heading per finding, followed by exactly these fields:

```markdown
#### OBS-01: Helm still loaded alongside vertico

- Location: org heading "Completion", `use-package helm`
- Status: obsolete and duplicate
- Evidence: `helm-mode` is enabled while `vertico-mode` is also active
- Recommendation: remove Helm; map `M-x` and `C-x b` to consult/vertico
  equivalents
- Risk: Low; Effort: Low; Confidence: High
```

Use the prefixes `OBS-`, `DUP-`, `ENH-` and `DEF-` (deferred). For each
change, add a patch heading `PATCH-nn` with these fields: Resolves (finding
IDs), Target org heading, Action (replaces or adds), Platforms, Rollback.
Place the code fence immediately after the field list.

### Output skeleton

- One H1 with the report title.
- H2 sections in this order: Assumptions and limits; Obsolete features;
  Duplicates and conflicts; Cleanup and enhancement plan; Enhanced
  resources; References.
- Under each of the first four H2 sections, use one H3 per Shell
  sub-section (and one for `site-boot.el`), and one H4 per finding or patch.

### Output format

- Reply in GitLab Flavored Markdown that passes `markdownlint-cli2` with
  default rules. Use dashes for unordered lists, _underscores_ for
  emphasis, headings instead of bold text, one blank line around headings,
  lists and code blocks, and a language tag on every code fence placed at the
  start of a line. Do not nest code blocks.
- Keep lines to 80 columns, in prose and code. Do not repeat heading text.
  Use no inline HTML except `<url>` autolinks.
- Cite online documentation as Markdown footnotes linked from the relevant
  sentence. Prefix every label with `rf-` (for example `[^rf-vertico]`). Use
  only official or well-known pages (GNU Emacs manuals, package
  repositories, MELPA) whose URLs you are certain of. Do not invent URLs.
- If the answer will not fit, stop at a clean boundary after a complete
  finding or patch, end with the line `CONTINUE-FROM: <ID>`, and resume when
  asked.

### Inline resources

Resource 1, the "Shell" heading subtree of `site-pkgs.org`:

```org

** Shell
*** Shell/begin
#+NAME: shell-begin
#+begin_src emacs-lisp

;; ;;;////////////////////////////////////////////////////////////////
;; {{{  @SHELL
;; ;;;////////////////////////////////////////////////////////////////

#+END_SRC
P
*** Term
#+NAME: shell-term
#+begin_src emacs-lisp

;; ---( ghostel )--------------------------------------------------------------

;; @see: https://github.com/dakra/ghostel
;; @see: https://dakra.github.io/ghostel/

(use-package ghostel
  :ensure t
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ;; ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         ([kp-insert] . ghostel-xterm-paste)
         ([kp-enter] . ghostel-yank)
         ([kp-divide] . ghostel-yank-pop)
         ([kp-multiply] . ghostel-copy-mode)         
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :init
  (setopt ghostel-shell (getenv "SHELL"))
  )

(use-package ghostel-eshell
  :hook (eshell-load . ghostel-eshell-visual-command-mode))

(use-package ghostel-compile
  :hook (after-init . ghostel-compile-global-mode))

(use-package ghostel-comint
  :hook (after-init . ghostel-comint-global-mode))

;; .bashrc/.zshrc config

;; if [[ "$INSIDE_EMACS" = 'ghostel' ]]; then
;;     # Open a file in Emacs from the terminal
;;     e()   { ghostel_cmd find-file-other-window "$@"; }

;;     # Open dired in another window
;;     dow() { ghostel_cmd dired-other-window "$@"; }

;;     # Open magit for the current directory
;;     gst() { ghostel_cmd magit-status-setup-buffer "$(pwd)"; }
;; fi


;; ---( vterm )--------------------------------------------------------------

(use-package vterm
  :ensure t
  :bind (("C-<F9>" . vterm-here)
         :map vterm-mode-map
         ("C-v" . vterm-yank)
         ("S-<insert>" . vterm-yank)
         ([kp-insert] . vterm-yank-primary)
         ([kp-enter] . vterm-yank)
         ([kp-divide] . vterm-yank-pop)
         ([kp-multiply] . vterm-copy-mode))
  :config
  (setq vterm-max-scrollback 18000)
  :init
  (message "vterm::init >")
  (setq vterm-module-cmake-args "-DUSE_SYSTEM_LIBVTERM=no")

  (defun vterm-here (&optional prefix)
    "Opens up a new shell in the directory associated with the
       current buffer's file. The vterm is renamed to match that
       directory to make multiple vterm windows easier."
    (interactive "P")
    (let* ((parent (if (buffer-file-name)
                       (file-name-directory (buffer-file-name))
                     default-directory))
           ;;(name   (car (last (split-string parent "/" t))))
           (name (s-join
                  "/"
                  (last
                   (s-split
                    "/"
                    (abbreviate-file-name parent))
                   5)))
           )

      (cond
       ((equal current-prefix-arg nil)   ; no C-u
        (message "vterm-here - no C-u"))
       ((equal current-prefix-arg '(4))  ; C-u
        (split-window-horizontally (- (/ (window-total-width) 2)))
        (other-window 1)
        (message "vterm-here - C-u"))
       ((equal current-prefix-arg '(16))     ; C-u C-u
        (split-window-vertically (- (/ (window-total-height) 3)))
        (other-window 1)
        (message "vterm-here - C-u C-u"))
       )        
      
      (vterm (concat "*vterm: " name "*"))
      ))

  

  (use-package multi-vterm
    :bind (("C-S-<f9>" . multi-vterm)
           :map vterm-mode-map
           ("C-<f7>" . multi-vterm-prev)
           ("C-<f8>" . multi-vterm-next))
    :ensure t)

  ;; @see: https://lupan.pl/dotemacs/
  ;; (use-package vterm-toggle
  ;;   :bind (("H-z" . vterm-toggle)
  ;;          ("H-F" . vterm-toggle-forward)
  ;;          ("H-B" . vterm-toggle-backward)))

  (setq h7/term-vterm-enabled t)

;; ---( tmux )--------------------------------------------------------------

;; TODO(term:tmux)  - tmux usage
  
;; ---( atch )--------------------------------------------------------------

;; @see: https://github.com/mobydeck/atch  
;; TODO(term:atch)  - atch usage
  
;; ---( term:end )--------------------------------------------------------------

  (message "SITE:term:end.")
  )


#+END_SRC

*** Eshell
#+NAME: shell-eshell
#+begin_src emacs-lisp

;; ---( eshell )--------------------------------------------------------------

;; @see: https://git.savannah.gnu.org/cgit/emacs.git/tree/lisp/eshell
;;
;; @see: https://config.phundrak.com/emacs/packages/emacs-builtin.html#eshell
;;
;; ```
;; cd /usr/share/emacs/[23]*/lisp/eshell
;; he=4; ls *.gz | xargs -I{} bash -c 'echo "#>>({})#####"; zcat {}; echo "#<<({})#####"' | less -SRX
;; he=5; ls *.gz | xargs -I{} bash -c 'zcat {} | bat -l lisp --file-name={} --color=always;' | less -SRX
;; ```

(use-package eshell
  :after (esh-mode)
  :ensure t
  :commands (eshell eshell-command)
  :preface
  (message "eshell::preface >")


  (defun eshell-initialize ()
    (message "eshell:initialize >")
    (defun eshell-spawn-external-command (beg end)
      "Parse and expand any history references in current input."
      (save-excursion
        (goto-char end)
        (when (looking-back "&!" beg)
          (delete-region (match-beginning 0) (match-end 0))
          (goto-char beg)
          (insert "spawn "))))
    (add-hook 'eshell-expand-input-functions 'eshell-spawn-external-command)
    (defun ss (server)
      (interactive "sServer: ")
      (call-process "spawn" nil nil nil "ss" server))

    (eval-after-load "em-unix"
      '(progn
         (unintern 'eshell/su nil)
         (unintern 'eshell/sudo nil)))


    (message "eshell:initialize <"))
  
  (message "eshell:helpers >")

  (defun eshell-new ()
    "Open a new instance of eshell."
    (interactive)
    (eshell 'N))
  

  (defun eshell-here (&optional prefix)
    "Opens up a new shell in the directory associated with the
       current buffer's file. The eshell is renamed to match that
       directory to make multiple eshell windows easier."
    (interactive "P")
    (let* ((parent (if (buffer-file-name)
                       (file-name-directory (buffer-file-name))
                     default-directory))
           (name   (car (last (split-string parent "/" t)))))

      (cond
       ((equal current-prefix-arg nil)   ; no C-u
        (message "eshell-here - no C-u"))
       ((equal current-prefix-arg '(4))  ; C-u
        (split-window-horizontally (- (/ (window-total-width) 2)))
        (other-window 1)
        (message "eshell-here - C-u"))
       ((equal current-prefix-arg '(16))     ; C-u C-u
        (split-window-vertically (- (/ (window-total-height) 3)))
        (other-window 1)
        (message "eshell-here - C-u C-u"))
       )        
      
      (eshell "new")
      (rename-buffer (concat "*eshell: " name "*"))
      ;;(insert (concat "ls"))
      ;;(eshell-send-input)
      ))

  (defun ha/eshell-host-regexp (regexp)
    "Returns a particular regular expression based on symbol, REGEXP"
    (let* ((user-regexp      "\\(\\([[:alpha:].]+\\)@\\)?")
           (tramp-regexp     "\\b/ssh:[:graph:]+")
           (ip-char          "[[:digit:]]")
           (ip-plus-period   (concat ip-char "+" "\\."))
           (ip-regexp        (concat "\\(\\(" ip-plus-period "\\)\\{3\\}" ip-char "+\\)"))
           (host-char        "[[:alpha:][:digit:]-]")
           (host-plus-period (concat host-char "+" "\\."))
           (host-regexp      (concat "\\(\\(" host-plus-period "\\)+" host-char "+\\)"))
           (horrific-regexp  (concat "\\b"
                                     user-regexp ip-regexp
                                     "\\|"
                                     user-regexp host-regexp
                                     "\\b")))
      (cond
       ((eq regexp 'tramp) tramp-regexp)
       ((eq regexp 'host)  host-regexp)
       ((eq regexp 'full)  horrific-regexp))))    

  (defun eshell-there (host)
    "Creates an eshell session that uses Tramp to automatically
       connect to a remote system, HOST.  The hostname can be either the
       IP address, or FQDN, and can specify the user account, as in
       root@blah.com. HOST can also be a complete Tramp reference."
    (interactive "sHost: ")

    (let* ((default-directory
            (cond
             ((string-match-p "^/" host) host)

             ((string-match-p (ha/eshell-host-regexp 'full) host)
              (string-match (ha/eshell-host-regexp 'full) host) ;; Why!?
              (let* ((user1 (match-string 2 host))
                     (host1 (match-string 3 host))
                     (user2 (match-string 6 host))
                     (host2 (match-string 7 host)))
                (if host1
                    (ha/eshell-host->tramp user1 host1)
                  (ha/eshell-host->tramp user2 host2))))

             (t (format "/%s:" host)))))
      (eshell-here)))    
  
  (bind-key "C-!" 'eshell-here)
  ;; (bind-key "M-r" 'consult-history)
  ;; (bind-key "M-r" 'consult-history)
  ;; (bind-key "M-c" 'company-complete)
  
  (message "eshell:helpers <")
  
  (message "eshell:completion >")

  (setq-local completion-styles '(basic partial-completion))
  (setq-local corfu-auto nil)
  (corfu-mode)
  (setq-local completion-at-point-functions
              (list (cape-capf-super
                     #'pcomplete-completions-at-point
                     #'cape-history)))
  ;; (define-key eshell-mode-map (kbd "<tab>") #'company-complete)
  ;; (define-key eshell-hist-mode-map (kbd "M-r") #'consult-history))
  

  (message "eshell:completion <")
  
  (message "eshell:builtins >")

  ;; @see: https://git.savannah.gnu.org/cgit/emacs.git/tree/lisp/eshell/esh-cmd.el
  ;; @see: https://github.com/howardabrams/hamacs/blob/main/ha-eshell.org
  ;; @see: https://github.com/howardabrams/dot-files/blob/master/emacs-eshell.org
  ;; @see: https://howardabrams.com/hamacs/ha-eshell.html

  (defun eshell/read-file (file-path)
    (with-temp-buffer
      (insert-file-contents file-path)
      (buffer-string)))

  (defun eshell/do (&rest args)
    "Execute commands over lst. do chmod -x :: *.csv(x) "
    (seq-let (cmd lst) (-split-on "::" args)
      (dolist (file
               (flatten-list (append lst)))
        (add-to-list 'cmd file)
        (eshell-named-command
         (car cmd) (cdr cmd)))))

  (defun eshell/set (&rest args)
    "Creates a buffer local variable.
The first parameters of ARGS is the name of the variable.
The other parameters are the values. If not given, the
variable is deleted. (i.e.: set a 42 b 7)"
    (let* ((var (car args))
           (var-sym (make-symbol var))
           ;; Convert value to a string
           (val (pcase (seq-length (cdr args))
                  (0 nil)
                  (1 (format "%s" (cadr args)))
                  (_ (thread-last (cdr args)
                                  (seq-map 'eshell-stringify)
                                  (s-join " "))))))
      (if val
          (progn
            (set (make-local-variable var-sym) val)
            (setenv var val))

        ;; If we don't get both a variable and a value, let's try to
        ;; delete the variable:
        (makunbound var-sym)
        (setenv var))))  

  (defun eshell-fn-on-files (fun1 fun2 args)
    "Call FUN1 on the first element in list, ARGS.
         Call FUN2 on all the rest of the elements in ARGS."
    (unless (null args)
      (let ((filenames (flatten-list args)))
        (funcall fun1 (car filenames))
        (when (cdr filenames)
          (mapcar fun2 (cdr filenames))))
      ;; Return an empty string, as the return value from `fun1'
      ;; probably isn't helpful to display in the `eshell' window.
      ""))

  (defun eshell/cab (&rest args)
    (if args
        (if (bufferp (car args))
            (with-current-buffer (car args)
              (buffer-string))
          (apply #'eshell/cat args))
      (eshell/cab (eshell/o))))

  (defun eshell/o (&rest args)
    (if (stringp (car args))
        (get-buffer-create (car args))
      (get-buffer-create "*scratch*")))

  (defun eshell/s (&rest files)
    "Essentially an alias to the `view-file' function."
    (eshell-fn-on-files 'view-file 'view-file-other-window files))

  (defalias 'eshell/more 'eshell/s)

  (defun eshell/less (&rest files)
    "Essentially an alias to the `view-file' function."
    (eat (mapconcat 'identity (cons "less" files) " ")))  

  (defun eshell/e (&rest files)
    "Essentially an alias to the `find-file' function."
    (eshell-fn-on-files 'find-file 'find-file-other-window files))

  (defun eshell/ee (&rest files)
    "Edit one or more files in another window."
    (eshell-fn-on-files 'find-file-other-window 'find-file-other-window files))

  (defun eshell/gst (&rest args)
    (magit-status (pop args) nil)
    (eshell/echo))

  (defun eshell/ccat (file)
    "Like `cat' but output with Emacs syntax highlighting,
       as alternative: `find-file-read-only-other-window`."
    (with-temp-buffer
      (insert-file-contents file)
      (let ((buffer-file-name file))
        (delay-mode-hooks
          (set-auto-mode)
          (if (fboundp 'font-lock-ensure)
              (font-lock-ensure)
            (with-no-warnings
              (font-lock-fontify-buffer)))))
      (buffer-string)))

  (defun eshell/f (filename &optional dir try-count)
    "Searches for files matching FILENAME in either DIR or the
       current directory. Just a typical wrapper around the standard
       `find' executable.

       Since any wildcards in FILENAME need to be escaped, this wraps the shell command.

       If not results were found, it calls the `find' executable up to
       two more times, wrapping the FILENAME pattern in wildcat
       matches. This seems to be more helpful to me."
    (let* ((cmd (concat
                 (executable-find "find")
                 " " (or dir ".")
                 "      -not -path '*/.git*'"
                 " -and -not -path '*node_modules*'"
                 " -and -not -path '*classes*'"
                 " -and "
                 " -type f -and "
                 "-iname '" filename "'"))
           (results (shell-command-to-string cmd)))

      (if (not (s-blank-str? results))
          results
        (cond
         ((or (null try-count) (= 0 try-count))
          (eshell/f (concat filename "*") dir 1))
         ((or (null try-count) (= 1 try-count))
          (eshell/f (concat "*" filename) dir 2))
         (t "")))))

  (defun eshell/ef (filename &optional dir)
    "Searches for the first matching filename and loads it into a
       file to edit."
    (let* ((files (eshell/f filename dir))
           (file (car (s-split "\n" files))))
      (find-file file)))

  (defun eshell/psx ()
    (split-window-right)
    (proced)
    (proced-toggle-auto-update 0)
    (split-window-below)
    (list-processes)
    (other-window 2))

  (defun eshell/pls ()
    (list-processes))

  (defun eshell/z ()
    (eshell/echo)
    (eshell/exit))
  

  (defalias 'eshell/emacs 'eshell/e)
  (defalias 'eshell/v 'eshell-exec-visual)
  (defalias 'eshell/t 'eshell-exec-visual)
  (defalias 'eshell/base 'file-name-base)

  (message "eshell:builtins <")
  (message "eshell:hooks >")
  (add-hook 'eshell-first-time-mode-hook #'eshell-initialize)
  (add-hook 'eshell-mode-hook #'eshell-setup-keymap)
  (message "eshell:hooks <")
  (message "eshell::preface <")
  :init
  (message "eshell::init >")
  (message "eshell:hooks/b >")
  (add-hook 'eshell-first-time-mode-hook #'eshell-initialize)
  (add-hook 'eshell-mode-hook #'eshell-setup-keymap)
  (message "eshell:hooks/b <")
  (message "eshell::init <")
  :config
  (message "eshell::config >")
  (setq
   eshell-login-script "~/.emacs-site/config/eshell/eprofile"
   eshell-rc-script "~/.emacs-site/config/eshell/eshellrc"
   eshell-aliases-file "~/.emacs-site/config/eshell/ealiases"
   eshell-history-size 5000
   eshell-buffer-maximum-lines 5000
   eshell-hist-ignoredups t
   eshell-save-history-on-exit t
   eshell-prefer-lisp-functions t
   eshell-scroll-to-bottom-on-input t
   eshell-destroy-buffer-when-process-dies t
   ;;eshell-visual-commands'("bash" "fish" "vi" "vim" "nvim" "mc" "ranger" "htop" "ssh" "top" "tmux" "zsh")
   eshell-visual-commands'("fish" "vi" "vim" "nvim" "mc" "ranger" "htop" "ssh" "top" "tmux" "txsh")

   eshell-ls-use-colors t
   eshell-ls-initial-args nil

   )

  (setq
   eshell-prompt-regexp "^[^#$γλ\n]* [#$γλ] "
   eshell-prompt-function
   (lambda ()
     (let*
         ((path (abbreviate-file-name (eshell/pwd)))
          (parts (s-split "|" (replace-regexp-in-string "^\\(.*:\\)?\\(.*\\)" "\\1|\\2" path)))
          (rhost (car parts))
          (path3 (s-join "/" (last (s-split "/" (cadr parts)) 3)))
          )
       (concat
        (propertize rhost 'face `(:foreground "Salmon" :weight bold))
        (propertize path3 'face `(:foreground "CornflowerBlue" :weight bold))
        (if (= (user-uid) 0) " γ " " λ ")))
     ))
  
  ;; (setq eshell-prompt-regexp "^[^#$γλ\n]* [#$γλ] "
  ;;       eshell-prompt-function
  ;;       (lambda ()
  ;;         (concat
  ;;          (propertize "[" 'face `(:foreground "Salmon" :weight bold))
  ;;          (propertize (user-login-name) 'face `(:foreground "CornflowerBlue" :weight bold))
  ;;          (propertize "@" 'face `(:foreground "CornflowerBlue" :weight bold))
  ;;          (propertize (system-name) 'face `(:foreground "CornflowerBlue" :weight bold))
  ;;          (propertize " " 'face `(:foreground "gray"))
  ;;          (propertize (if (string= (eshell/pwd) (getenv "HOME"))
  ;;                          "~" (eshell/basename (eshell/pwd)))
  ;;                      'face `(:foreground "DarkTurquoise" :weight bold))
  ;;          (propertize "]" 'face `(:foreground "Salmon" :weight bold))
  ;;          (propertize " " 'face 'default)
  ;;          (propertize (if (= (user-uid) 0) "γ" "λ") 'face `(:foreground "Salmon" :weight bold))
  ;;          (propertize " " 'face 'default)
  ;;          )))


  ;; (setq eshell-output-filter-functions
  ;;       (remove 'eshell-handle-ansi-color eshell-output-filter-functions))
  ;; ;;



  ;; (require 'eshell)
  (require 'em-smart)
  (setq eshell-where-to-jump 'begin)
  (setq eshell-review-quick-commands nil)
  (setq eshell-smart-space-goes-to-end t)



  ;; ;; We want to use xterm-256color when running interactive commands
  ;; ;; in eshell but not during other times when we might be launching
  ;; ;; a shell command to gather its output.
  ;; (add-hook 'eshell-pre-command-hook
  ;;           (lambda () (setenv "TERM" "xterm-256color")))
  ;; (add-hook 'eshell-post-command-hook
  ;;           (lambda () (setenv "TERM" "dumb")))

  (defun eshell-clear-buffer ()
    "Clear terminal"
    (interactive)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (eshell-send-input)))

  (defun eshell-copy-or-send-input (arg)
    "Copy selection before sending input"
    (interactive "P")
    (require 'em-smart)
    (when mark-active
      (cua-copy-region arg))
    (if (or current-prefix-arg
            (and (> (point) eshell-last-input-start)
                 (< (point) eshell-last-input-end))
            (>= (point) eshell-last-output-end))
        (eshell-send-input)
      (eshell-smart-goto-end)))


  (defun eshell-setup-keymap ()
    "Setup eshell (local) keymap"
    (interactive)
    (message "eshell:setup-keymap >")

    (local-set-key (kbd "C-l") 'eshell-clear-buffer)
    ;; (unbind-key (kbd "<up>") eshell-mode-map)
    ;; (unbind-key (kbd "<down>") eshell-mode-map)
    ;; (define-key eshell-mode-map (kbd "C-<up>") 'eshell-previous-matching-input-from-input)
    ;; (define-key eshell-mode-map (kbd "C-<down>") 'eshell-previous-matching-input-from-input)
    ;; (define-key eshell-mode-map (kbd "<up>") 'previous-line)
    ;; (define-key eshell-mode-map (kbd "<down>") 'next-line)
    ;; (local-set-key (kbd "<up>") #'previous-line)
    ;; (local-set-key (kbd "<down>") #'next-line)
    ;; (define-key eshell-mode-map (kbd "<up>") 'previous-line)
    ;; (define-key eshell-mode-map (kbd "<down>") 'next-line)
    (define-key eshell-hist-mode-map (kbd "<up>") #'previous-line)
    (define-key eshell-hist-mode-map (kbd "<down>") #'next-line)
    (define-key eshell-hist-mode-map (kbd "C-<up>") #'eshell-previous-matching-input-from-input)
    (define-key eshell-hist-mode-map (kbd "C-<down>") #'eshell-next-matching-input-from-input)
    (define-key eshell-hist-mode-map (kbd "M-r") #'consult-history)
    ;; Use completion-at-point to provide completions in eshell
    (define-key eshell-mode-map (kbd "<home>") 'eshell-bol)
    (define-key eshell-mode-map (kbd "<tab>") 'completion-at-point)
    (define-key eshell-mode-map (kbd "<return>") 'eshell-copy-or-send-input)
    (define-key eshell-mode-map (kbd "C-<return>") 'cua-rectangle-mark-mode)
    (define-key eshell-mode-map (kbd "C-d") 'self-insert-command)
    (message "eshell:setup-keymap <")

    (eshell-smart-initialize)
    (message "*eshell*")
    )

  (add-to-list 'eshell-preoutput-filter-functions 'xterm-color-filter)
  (message "eshell:hooks/c >")
  (add-hook 'eshell-before-prompt-hook (setq xterm-color-preserve-properties t))
  (add-hook 'eshell-mode-hook
            (lambda ()
              (progn
                (setq O (eshell/o))
                (setenv "PAGER" "cat")
                (setenv "TERM" "xterm-256color")
                )))
  (add-hook 'eshell-mode-hook #'eshell-setup-keymap)
  (add-hook 'eshell-mode-hook #'(lambda () (message "*eshell*")))
  (message "eshell:hooks/c <")

  (message "eshell::config <")
  )


;; ---( eshell-toggle )--------------------------------------------------------------

(use-package eshell-toggle
  ;;:after eshell-mode
  :ensure t
  :custom
  (eshell-toggle-size-fraction 3)
  (eshell-toggle-find-project-root-package t) ;; for projectile
  ;;(eshell-toggle-use-projectile-root 'project) ;; for in-built project.el
  (eshell-toggle-run-command nil)
  (eshell-toggle-init-function #'eshell-toggle-init-eshell)
  ;; (eshell-toggle-init-function #'eshell-toggle-init-ansi-term)
  ;; (eshell-toggle-init-function #'eshell-toggle-init-tmux)
  :bind
  ("C-~" . eshell-toggle))

;; (use-package esh-toggle
;;   :ensure t
;;   :bind ("C-x C-h" . eshell-toggle))


;; ---( eshell-syntax-hl )--------------------------------------------------------------

;; @see: https://github.com/akreisher/eshell-syntax-highlighting/

(use-package eshell-syntax-highlighting
  :after eshell-mode
  :ensure t
  :config
  ;; Enable in all Eshell buffers.
  (eshell-syntax-highlighting-global-mode +1))

(use-package xterm-color
  :ensure t
  :commands (xterm-color-filter))

;; ---( eshell-vterm )--------------------------------------------------------------

(use-package eshell-vterm
  ;; :disabled t
  :ensure t
  :demand t
  :after eshell
  :config
  (eshell-vterm-mode))

;; ---( pcomplete )--------------------------------------------------------------

(use-package pcmpl-args
  ;; :disabled t
  :ensure t
  )

;; ---( eat )--------------------------------------------------------------

;;
(use-package eat
  ;;:disabled t
  :ensure t
  ;;:hook (eshell-load . eat-eshell-mode)
  :hook (eshell-load . eat-eshell-visual-command-mode)
  )




#+END_SRC

*** Tramp
#+NAME: shell-tramp
#+begin_src emacs-lisp

;; ---( tramp )--------------------------------------------------------------

(use-package tramp
)


#+END_SRC

*** Processes
#+NAME: processes
#+begin_src emacs-lisp

;; ---( proced )--------------------------------------------------------------

(use-package proced
  :config

  (setq h7/proced-internal-processes
        `(
          ".*ruff server.*"
          ".*pyright.*"
          ".*langserver.*"
          ".*epdfinfo.*"
          ))

  (defun h7/filter-internal-processes (args)
    (h7/string-matches-none-p
     args h7/proced-internal-processes)
    )

  (defcustom h7/proced-emacs-internal-processes
    '("rust-analyzer"
      "ruff*"
      "pyright"
      "langserver"
      "epdfinfo"
      "magit-git"
      "telega")
    "List of regexps matching command lines to exclude from the Emacs proced filter."
    :type '(repeat string)
    :group 'proced)  

  (defun h7/proced-filter-emacs-internal-processes (process-alist)
    "Filter for Emacs processes, excluding those matching `h7/proced-emacs-internal-processes`."
    (let* ((emacs-tree (proced-filter-children process-alist (emacs-pid)))
           (filtered-tree nil))
      (dolist (proc emacs-tree)
        (let* ((attributes (cdr proc))
               (args (cdr (assoc 'args attributes)))
               (should-exclude nil))
          ;; Check if args match any regexp in our list
          (dolist (regexp h7/proced-emacs-internal-processes)
            (when (and args (string-match-p regexp args))
              (setq should-exclude t)))
          
          (unless should-exclude
            (push proc filtered-tree))))
      (nreverse filtered-tree)))  

  (add-to-list 'proced-filter-alist
               '(local (fun-all . h7/proced-filter-emacs-internal-processes))
               )

  (defun h7/format-proc-args (args)
    (pcase-let* ((base (proced-format-args args))
                 (`(,full-exe . ,rest) (split-string base))
                 (exe (file-name-base full-exe))
                 (exe-prop
                  (cond
                   ((string= exe "java")
                    (propertize exe 'font-lock-face '((t (:foreground "#f89820"))))
                    exe)
                   ((string= exe "python")
                    (propertize exe 'font-lock-face '((t (:foreground "#9898f8"))))
                    exe)
                   ((string= exe "R")
                    (propertize exe 'font-lock-face '((t (:foreground "#20f820"))))
                    exe)
                   ((string= exe "node")
                    (propertize exe 'font-lock-face '((t (:foreground "#f8f020"))))
                    exe)
                   (t (propertize exe 'font-lock-face 'proced-executable)
                      exe)
                   )))
      (mapconcat #'identity (cons exe-prop rest) " ")))

  (setf (alist-get 'args proced-grammar-alist)
        '("Args"               ; name of the column
          h7/format-proc-args  ; format function
          left                 ; alignment within column
          proced-string-lessp  ; defines the sort method (ascending)
          nil                  ; non-nil reverses sort order
          (args pid)            ; sort scheme
          (nil t nil)))         ; refiner for custom refinement logic - see proced-refine


  ;; ps columns
  (add-to-list 'proced-format-alist '(min pid tree start (args comm)))

  ;;:bind (("C-M-p" . proced))
  :custom
  (proced-tree-flag t)
  (proced-auto-update-flag t)
  (proced-show-remote-processes t)
  (proced-enable-color-flag t)
  (proced-format 'min)
  (proced-filter 'local)
  )


;; ---( projector )--------------------------------------------------------------

(use-package projector
  ;;:ensure t
  :disabled t
  :config
  ;; Recommended for handling exit messages of async processes
  (setq alert-default-style 'notifier)
  
  ;; Example: Run specific commands always in the background
  (setq projector-always-background-regex '("^xdg-open\\.*"))
  ;;(setq projector-always-background-regex '("^mysql.server\\.*" "^powder\\.*"))
  
  ;; Example: Map specific commands to a specialized mode
  (setq projector-command-modes-alist '(("^heroku run\\.*" . inf-ruby-mode))))

#+END_SRC

*** Scripts
#+NAME: shell-script
#+begin_src emacs-lisp

;; ---( sh-script )--------------------------------------------------------------

(use-package sh-script
  :defer t
  :init
  (defvar sh-script-initialized nil)
  (defun initialize-sh-script ()
    (unless sh-script-initialized
      (setq sh-script-initialized t)
      (info-lookup-add-help :mode 'shell-script-mode
                            :regexp ".*"
                            :doc-spec
                            '(("(bash)Index")))))
  (add-hook 'shell-mode-hook 'initialize-sh-script))


;; ---( shellcheck )--------------------------------------------------------------

;; @see: https://github.com/federicotdn/flymake-shellcheck
;; alt-x flymake-mode
;; (use-package flymake-shellcheck
;;   :commands flymake-shellcheck-load
;;   :init
;;   (add-hook 'sh-mode-hook 'flymake-shellcheck-load))


#+END_SRC

*** Ranger
#+NAME: shell-ranger
#+begin_src emacs-lisp

;; ---( ranger )--------------------------------------------------------------

(use-package ranger
  :ensure t
  :bind ("C-, C-," . ranger)
  :custom
;; (ranger-override-dired mode t)
   (ranger-cleanup-on-disable t)
   (ranger-dont-show-binary t)
  )


#+END_SRC

*** Other
#+NAME: shell-other
#+begin_src emacs-lisp

;; ---( sh-toggle )--------------------------------------------------------------

(use-package sh-toggle
  :disabled t
  :bind ("C-. C-z" . shell-toggle)
  )

#+END_SRC

*** Shell/end
#+NAME: shell-end
#+begin_src emacs-lisp

;; }}}  .shell

#+END_SRC

```

Resource 2, eshell `eprofile` from `.emacs-site/config/eshell`:

```sh
# echo ":: > eprofile"
export PAGER="cat"
export EDITOR="emacsclient -c -a emacs"
export VISUAL="emacsclient -c -a emacs"
bash -c "(if [ -f ~/.dircolors.emacs ]; then TERM=xterm-256color dircolors ~/.dircolors.emacs | head -n1| sed -e 's/^/export /' ; else cat /dev/null; fi) > ~/.dircolors.el";
. ~/.dircolors.el
# echo ":: < eprofile"
```

Resource 3, eshell `eshellrc` from `.emacs-site/config/eshell`:

```sh
# echo ":: .rc"
```

Resource 4, eshell alias file (named `ealises` in the repository) from
`.emacs-site/config/eshell`. Treat it as eshell alias syntax unless the
content is clearly Emacs Lisp:

```text
alias 489:  $*
alias d dired
alias ff find-file
alias ffd find-dired
alias gd magit-diff-unstaged
alias gds magit-diff-staged
alias gg git log --color --graph --oneline --abbrev-commit --decorate --all --date=short --pretty=format:%C(cyan)%h %C(yellow)%ad %C(bold green)%d %C(reset)%s
alias l exa -1 --color=always --no-icons --no-user --no-permission 
alias l1 ls -1
alias la exa --long --header --git --color=always --icons --all
alias ld exa --long --header --git  --color=always -T -D
alias le exa --long --header --git --color=always --icons --sort=ext
alias lf exa --long --header -g -i -c -m -u --color=always --icons
alias lg exa --long --header --git --color=always --icons -g
alias lk exa --long --header --git  --color=always -T -L 3
alias lkd exa --long --header --git  --color=always -T -D
alias lkg exa --long --header --git --color=always --icons --all --git-ignore
alias lkm exa --long --header --git  --color=always -T -L 5 -r -m -s modified --git-ignore
alias lks exa --long --header --git  --color=always -T -L 5 -r -u -s size --git-ignore
alias lku exa --long --header --git  --color=always -T -L 5 -r -u -s accessed --git-ignore
alias ll exa --long --header --git --color=always --icons
alias lls exa -l
alias llsd lsd -l
alias lm exa --long --header --git  --color=always -T -L 3 -r -m -s modified
alias ln exa --long --header -n --color=always --icons --extended
alias lsa ls -AFhl --group-directories-first --color=always
alias lsl ls -Fhl --group-directories-first --color=always
alias lt exa --grid  --header --git --color=always --icons
alias lu exa --long --header --git  --color=always -T -L 3 -r -u -s accessed
alias lz exa --long --header  --color=always --icons --extended
alias s view-file
```

<details>
<summary></summary>

```{=latex}
\newpage
```

</details>


# A:1 (Claude)

[^](#toc) [**_Shell section audit for site-pkgs.org_**](https://claude.ai/share/9e412fdc-17eb-4c56-be8e-6d500ed8b33c)

## Assumptions and limits

### General limits

- The attachment is authoritative. I compared the inline Resource 1 with
  the attachment block by block and found no difference. Resources 2 to 4
  are external files and cannot be compared with it.
- Divergence, reported once: the prompt calls the alias file `ealises`.
  The public repository has `config/eshell/ealiases`, which is what
  `eshell-aliases-file` expects. I used `ealiases`.
- Divergence, reported once: the REFS key table in the attachment lists
  the LSP prefix as `C-c L`, but the code still runs
  `global-unset-key C-l` and sets `lsp-keymap-prefix "C-l"`.
- I could browse. I read the Emacs master Eshell, Proced, Tramp and
  `sh-script` sources, the ghostel manual, the Magit sources and the
  atch README.[^ac-emacs-src][^ac-ghostel] "Built-in" below means present
  in that tree, which I take to match `32.0.50`.
- I tested every new snippet in Emacs 29.3 batch mode. That covered
  byte-compilation, the `/dev/buf` target, the Proced filter and
  formatter, the backend selector with stub modes, the Tramp helpers and
  the `C-c s` prefix map. Packages missing there (ghostel, eat, vterm,
  corfu, cape, magit) were stubbed or left unexercised. Nothing ran in
  `32.0.50`.
- The attachment sets `:tangle yes` for the whole file. The Shell blocks
  have no header arguments of their own, so none need preserving. New
  blocks inherit the setting.
- Core-Emacs claims rest on the manuals or the master sources. Others
  are marked Medium or Low.

### Term assumptions

- ghostel is on MELPA with the extensions `ghostel-eshell`,
  `ghostel-compile` and `ghostel-comint`.[^ac-ghostel] vterm and
  multi-vterm are on MELPA.[^ac-vterm]
- `ghostel-exec` needs an existing buffer, so `h7/term-run` creates one
  first.
- The CLI of `atch` is `atch SESSION` for attach-or-create.[^ac-atch]
  tmux uses `new-session -A -s NAME`.

### Eshell assumptions

- eat is on NonGNU ELPA.[^ac-eat] `eshell-vterm` and `eshell-toggle` are
  on MELPA.
- Eshell builtins must be named `eshell/NAME`, so that naming is kept
  for commands only. Everything else is `h7/`.[^ac-eshell]
- `corfu` and `cape` are configured elsewhere in the file, as in your
  vertico/corfu target stack.

### Tramp assumptions

- Your `~/.ssh/config` handles ControlMaster. Remote hosts have `git`
  and, where used, `podman` in the login PATH.
- Remote `magit` commit-message editing is untested (see DEF-03).

### Processes assumptions

- `proced-show-remote-processes` is `:version "29.1"` and therefore in
  `32.0.50`.[^ac-proced]

### Scripts assumptions

- `shellcheck` is installed. It is not in your listed toolchain.

### Ranger assumptions

- The terminal `ranger` (or `yazi`, `lf`, `nnn`) is installed.
- Rifle's default text rule uses `${VISUAL:-$EDITOR}`. This is Medium
  confidence. Check with `rifle -l FILE`.

### site-boot.el assumptions

- Only the load order is known: `site-pref`, `site-conf`, local
  overrides, `site-pkgs`, `site-func`, `site-cust`, `site-misc`,
  `site-edit`, `site-view`, `site-keys`, `site-tool`, `site-user`.

## Obsolete features

### Term obsolete

#### OBS-01: vterm-here uses s.el, nested defun and tracing

- Location: org heading "Shell > Term", `use-package vterm`
- Status: obsolete idioms and dead code
- Evidence: `(name (s-join "/" (last (s-split ...` and
  `(setq h7/term-vterm-enabled t)`
- Recommendation: define `h7/vterm-here` at top level with `string-join`
  and `split-string`. Unnest `multi-vterm`. Drop the `message` tracing and
  the unused flag. Keep `vterm-here` as an alias (PATCH-02).
- Risk: Low; Effort: Low; Confidence: High

### Eshell obsolete

#### OBS-02: eshell-bol is an obsolete alias

- Location: org heading "Shell > Eshell", `eshell-setup-keymap`
- Status: obsolete since Emacs 30.1
- Evidence: `(define-key eshell-mode-map (kbd "<home>") 'eshell-bol)`
- Recommendation: bind `<home>` to `beginning-of-line`. Same key, new
  command (PATCH-01).
- Risk: Low; Effort: Low; Confidence: High

#### OBS-03: unintern hack for su and sudo

- Location: org heading "Shell > Eshell", function `eshell-initialize`
- Status: obsolete
- Evidence: `(unintern 'eshell/su nil)`
- Recommendation: `em-unix` no longer defines `eshell/su` or
  `eshell/sudo`. The Tramp-based ones live in module `eshell-tramp`,
  which is not in the default `eshell-modules-list`. Add that module and
  drop the `unintern`. If `em-tramp` loaded first, the `unintern` would
  delete its commands (PATCH-01).
- Risk: Low; Effort: Low; Confidence: High

#### OBS-04: buggy commands and an undefined helper

- Location: org heading "Shell > Eshell", `eshell/do`, `eshell/set`,
  `eshell/less`, `eshell/f`, `eshell/ef`, `eshell/cab`, `eshell/o`,
  `eshell/ccat`, `eshell/read-file`, `eshell/psx`, `eshell/pls`,
  `eshell-there`
- Status: obsolete and defective
- Evidence: `(add-to-list 'cmd file)` (it prepends, so the file becomes
  the command); `(var-sym (make-symbol var))` (an uninterned symbol, so
  the variable cannot be read back); `(ha/eshell-host->tramp user1 host1)`
  is used but defined nowhere in the attachment
- Recommendation: remove them. Keep the correct ones, rewritten as
  `e`, `ee`, `gst`, `z` and `v`. The "show output in a buffer" role moves
  to `/dev/buf` (ENH-03). Replace `eshell-there` with `h7/eshell-there`
  (PATCH-01).
- Risk: Low; Effort: Medium; Confidence: High

#### OBS-05: dead code and a global variable

- Location: org heading "Shell > Eshell"
- Status: obsolete
- Evidence: `(setq O (eshell/o))`; the stray line `P` after the
  `shell-begin` block; about 60 commented lines (company, old prompt,
  TERM juggling)
- Recommendation: delete them. `O` is a global variable set on every
  Eshell start. The stray `P` is org body text and is never tangled
  (PATCH-01).
- Risk: Low; Effort: Low; Confidence: High

#### OBS-06: exa in the alias file

- Location: Resource 4, aliases `l`, `ll`, `la`, `lt` and others
- Status: obsolete tool
- Evidence: `alias ll exa --long --header --git --color=always --icons`
- Recommendation: use `eza`, which is on your PATH.[^ac-eza] The `exa`
  project is unmaintained.[^ac-exa] The spelling `--no-permission` should
  be `--no-permissions`, which is Medium confidence. See Resource 4.
- Risk: Low; Effort: Low; Confidence: Medium

#### OBS-07: EDITOR with -c -a emacs

- Location: Resource 2 (`eprofile`)
- Status: obsolete approach
- Evidence: `export EDITOR="emacsclient -c -a emacs"`
- Recommendation: `-a emacs` starts a second Emacs if the server is
  down, and `-c` opens a frame per edit. Use the NonGNU ELPA / MELPA
  package `with-editor`, which Magit already depends on.[^ac-withed] Hook
  `with-editor-export-editor` into the shell modes (PATCH-09).
- Risk: Low; Effort: Low; Confidence: Medium

### Tramp obsolete

None found. The block is only `(use-package tramp)`; see ENH-04.

### Processes obsolete

#### OBS-08: dead filter code and a disabled package

- Location: org heading "Shell > Processes"
- Status: obsolete
- Evidence: `(defun h7/filter-internal-processes (args)` is never
  referenced. `h7/proced-internal-processes` is a backquoted list with no
  unquote. `(use-package projector` is `:disabled t`.
- Recommendation: delete both functions and the list. Delete the
  `projector` block. Its provenance is unknown, so _needs verification_
  before any reinstall (PATCH-05).
- Risk: Low; Effort: Low; Confidence: High

### Scripts obsolete

#### OBS-09: external flymake-shellcheck and a misdirected info hook

- Location: org heading "Shell > Scripts"
- Status: obsolete
- Evidence: `;; (use-package flymake-shellcheck` and
  `(add-hook 'shell-mode-hook 'initialize-sh-script)`
- Recommendation: `sh-mode` and `bash-ts-mode` register the built-in
  `sh-shellcheck-flymake` themselves; only `flymake-mode` must be turned
  on.[^ac-flymake] `info-look` already registers bash docs for `sh-mode`.
  `shell-mode-hook` is for comint `M-x shell`, not script buffers
  (PATCH-08).
- Risk: Low; Effort: Low; Confidence: High

### Ranger obsolete

#### OBS-10: disabled sh-toggle and a typo'd option

- Location: org headings "Shell > Other" and "Shell > Ranger"
- Status: obsolete
- Evidence: `(use-package sh-toggle` with `:disabled t`;
  `;; (ranger-override-dired mode t)`
- Recommendation: delete the `sh-toggle` block. The command is
  `shell-toggle`, so the feature name is probably wrong. Provenance is
  unknown, so _needs verification_. `eshell-toggle` and `C-c s`
  replace it. The commented option is misspelt
  (`ranger-override-dired-mode`) and can go (PATCH-07).
- Risk: Low; Effort: Low; Confidence: Medium

### site-boot.el obsolete

None found from the load order alone.

## Duplicates and conflicts

### Term duplicates

#### DUP-05: six launchers on scattered, GUI-only keys

- Location: org headings "Shell > Term", "Eshell", "Ranger"
- Status: duplicate and confusing
- Evidence: `("C-<F9>" . vterm-here)`, `("C-x m" . ghostel)`,
  `("C-!" . ...)`, `("C-~" . eshell-toggle)`, `"C-, C-,"`
- Recommendation: keep every key (habits). `C-x m` also shadows the
  standard `compose-mail`. `C-!`, `C-~` and `C-<F9>` cannot be typed in a
  tty frame. Add one portable prefix, `C-c s` (PATCH-06). Predicate for
  GUI-only keys: `(display-graphic-p)`.
- Risk: Low; Effort: Low; Confidence: High

### Eshell duplicates

#### DUP-01: three visual-command integrations active at once

- Location: org headings "Shell > Term" and "Shell > Eshell"
- Status: duplicate and conflicting
- Evidence: `:hook (eshell-load . ghostel-eshell-visual-command-mode)`,
  `:hook (eshell-load . eat-eshell-visual-command-mode)`,
  `(eshell-vterm-mode)`
- Recommendation: each is a global mode that overrides
  `eshell-exec-visual`.[^ac-ghostel] Only one can win, and the winner
  depends on load order. `eshell-load-hook` also fires only if Eshell
  loads after the hook is added. Replace all three with one defcustom,
  `h7/term-backend`, that enables a single mode (PATCH-01, PATCH-02).
- Risk: Medium; Effort: Medium; Confidence: High

#### DUP-02: Lisp functions shadow external commands

- Location: org heading "Shell > Eshell"
- Status: conflicting
- Evidence: `eshell-prefer-lisp-functions t` plus `(defun ss (server)`
- Recommendation: with that option, any Lisp function named like a
  command wins over the program. `ss` (socket statistics) and the
  `ranger` function from ranger.el therefore hide the real commands. Set
  it to `nil` (the default). Builtins `eshell/*` and aliases still win
  (PATCH-01).
- Risk: Medium; Effort: Low; Confidence: High

#### DUP-03: hooks registered repeatedly, settings in several places

- Location: org heading "Shell > Eshell", `:preface`, `:init`, `:config`
- Status: duplicate
- Evidence: `(add-hook 'eshell-mode-hook #'eshell-setup-keymap)` appears
  three times; `PAGER` is set in `eprofile` and in a hook;
  `(add-hook 'eshell-before-prompt-hook (setq ...))`
- Recommendation: register each hook once through `:hook`. The
  `add-hook` with `(setq ...)` adds a literal `t` to the hook and is
  harmless but misleading; I tested it. `eshell-mode` already makes
  `process-environment` buffer-local, so `setenv "TERM"` in the hook is
  fine. `EDITOR` is also set globally in the Magit section
  (`(setenv "EDITOR" "emacsclient")`), which with-editor makes
  unnecessary (PATCH-01, PATCH-09).
- Risk: Low; Effort: Low; Confidence: High

#### DUP-04: alias file duplicates and shadowed tools

- Location: Resource 4
- Status: duplicate and conflicting
- Evidence: `alias ln exa --long --header -n --color=always ...`
- Recommendation: `ln`, `ld` and `lf` silently replace coreutils `ln`,
  the linker `ld` and the `lf` file manager. About 25 `l*` variants
  overlap. `llsd` needs `lsd`, which is not on your PATH. `alias 489:  $*`
  is junk. `alias s` duplicates `eshell/s`. In `gg` the unquoted pretty
  format contains spaces, so git receives several arguments. See
  Resource 4.
- Risk: Low; Effort: Low; Confidence: High

#### DUP-08: eshell key duplicates

- Location: org heading "Shell > Eshell", `eshell-setup-keymap`
- Status: duplicate
- Evidence: `(define-key eshell-mode-map (kbd "C-<return>") 'cua-rectangle-mark-mode)`
- Recommendation: if `cua-mode` is on, `C-RET` already does this
  globally; _needs verification_ with `C-h k C-RET`. Keep `C-l`: the
  `global-unset-key C-l` for LSP is outside the Shell section and leaves
  the local binding free. The `C-d` self-insert binding looks odd (DEF-04).
- Risk: Low; Effort: Low; Confidence: Medium

### Tramp duplicates

None found.

### Processes duplicates

#### DUP-07: two exclusion lists, two filters

- Location: org heading "Shell > Processes"
- Status: duplicate and defective
- Evidence: `h7/proced-internal-processes` and
  `h7/proced-emacs-internal-processes`
- Recommendation: keep one list. The live filter is also inverted. It
  keeps only Emacs's own children (minus the list) and hides everything
  else, while you want everything except Emacs's internal helpers. Its
  `"ruff*"` regexp means "ruf" plus any number of f. `"magit-git"` never
  appears in a command line. Magit runs `git --no-pager ...` (PATCH-05).
- Risk: Low; Effort: Medium; Confidence: High

### Scripts duplicates

None found.

### Ranger duplicates

#### DUP-06: C-, C-, is shadowed in Org buffers

- Location: org heading "Shell > Ranger"
- Status: conflicting
- Evidence: `:bind ("C-, C-," . ranger)`
- Recommendation: Org binds `C-,` to `org-cycle-agenda-files`, so the
  two-key sequence cannot work in Org. Keep the binding for other
  buffers and use `C-c s r` for the terminal file manager (PATCH-06,
  PATCH-07).
- Risk: Low; Effort: Low; Confidence: High

### site-boot.el duplicates

#### DUP-09: later files may override Shell bindings and settings

- Location: `site-boot.el` load order
- Status: _needs verification_
- Evidence: load order `site-pkgs` before `site-cust` and `site-keys`
- Recommendation: Customize values and `site-keys` bindings load after
  `site-pkgs` and win. Check with
  `rg -n 'C-x m|C-c s|C-!|C-~|<f9>|C-, ' ~/.emacs-site/*.el` and
  `rg -n 'eshell|vterm|ghostel|proced|tramp|ranger' ~/.emacs-site/site-cust.el`
  (DEF-01).
- Risk: Medium; Effort: Low; Confidence: Low (_needs verification_)

#### DUP-10: local overrides and helper names

- Location: `site-boot.el` load order
- Status: _needs verification_
- Evidence: `local overrides` load before `site-pkgs`; `site-func` after
- Recommendation: `~/.emacs-local.el` runs first, so `:custom` and
  `setopt` in `site-pkgs` overwrite it. Per-host choices belong in the
  `h7/` defcustoms, which keep an earlier value. `site-func` may
  redefine an `h7/` helper from this section; check with
  `rg -n 'h7/(eshell|term|proced|tramp|shell)' ~/.emacs-site/site-*.el`
  (DEF-01).
- Risk: Medium; Effort: Low; Confidence: Low (_needs verification_)

## Cleanup and enhancement plan

Changes are ordered by impact, then acceptance (existing keys kept), then
ergonomics. Only one command changes behind an existing key: `<home>`.
Each patch takes effect once its block is tangled and Emacs restarted.
Helpers are late-bound, so a patch applied alone loads cleanly. Commands
that need a missing helper then fail only when called.

### Term changes

#### ENH-04: one terminal backend, ghostel fixes, tmux and atch

- Location: org heading "Shell > Term"
- Status: enhancement
- Evidence: `("M-p" . (lambda () (interactive) (ghostel-send-key ...` and
  `gst() { ghostel_cmd magit-status-setup-buffer ...` (commented)
- Recommendation: add `h7/term-backend` (ghostel, eat, vterm or term) and
  `h7/term-run`. The commented `gst` shell function needs its command in
  `ghostel-eval-cmds`. Add a `podman` entry to `ghostel-tramp-shells`;
  only docker is there by default.[^ac-ghostel] Add `h7/term-tmux` and
  `h7/term-atch`.
- Risk: Medium; Effort: Medium; Confidence: Medium

#### PATCH-02

- Resolves: OBS-01, DUP-01, ENH-04
- Target org heading: "Shell > Term", block `shell-term`
- Action: replaces
- Platforms: all; remote guard `(file-remote-p default-directory)` in
  `h7/term-session`
- Rollback: restore the old block from git; keep the Eshell block of
  PATCH-01 in sync, because it reads `h7/term-backend`

```elisp
;; ---( terminal backend )------------------------------------------------

(defvar h7/term-backend)
(defvar vterm-shell)
(defvar eat-buffer-name)

(defun h7/term-run (program &optional args name)
  "Run PROGRAM with ARGS in a terminal buffer of the `h7/term-backend'."
  (let ((name (or name (format "*%s*" program))))
    (pcase h7/term-backend
      ('ghostel
       (let ((buf (generate-new-buffer name)))
         (pop-to-buffer-same-window buf)
         (ghostel-exec buf program args)))
      ('vterm
       (let ((vterm-shell (mapconcat #'shell-quote-argument
                                     (cons program args) " ")))
         (vterm name)))
      ('eat
       (let ((eat-buffer-name name))
         (eat (mapconcat #'shell-quote-argument (cons program args) " "))))
      (_
       (pop-to-buffer-same-window
        (apply #'make-term (string-trim name "\\*" "\\*") program nil args))))))

;; ---( ghostel )---------------------------------------------------------

;; @see: https://github.com/dakra/ghostel

(use-package ghostel
  :ensure t                             ; MELPA
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s" . consult-line)
         ;; M-p/M-n walk the shell history, as in eshell
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         ([kp-insert] . ghostel-xterm-paste)
         ([kp-enter] . ghostel-yank)
         ([kp-divide] . ghostel-yank-pop)
         ([kp-multiply] . ghostel-copy-mode)
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :init
  (setopt ghostel-shell (getenv "SHELL"))
  :config
  ;; ghostel_cmd whitelist: needed by the `gst' shell function below
  (add-to-list 'ghostel-eval-cmds
               '("magit-status-setup-buffer" magit-status-setup-buffer))
  ;; remote and container shells; docker is already in the default
  (add-to-list 'ghostel-tramp-shells '("podman" "/bin/sh")))

;; Eshell integration is chosen by `h7/term-backend' (Eshell section).
(use-package ghostel-compile
  :hook (after-init . ghostel-compile-global-mode))

(use-package ghostel-comint
  :hook (after-init . ghostel-comint-global-mode))

;; .bashrc/.zshrc (ghostel_cmd functions, see the ghostel manual):
;;   if [[ "$INSIDE_EMACS" = 'ghostel' ]]; then
;;     e()   { ghostel_cmd find-file-other-window "$@"; }
;;     dow() { ghostel_cmd dired-other-window "$@"; }
;;     gst() { ghostel_cmd magit-status-setup-buffer "$(pwd)"; }
;;   fi

;; ---( vterm )-----------------------------------------------------------

(defun h7/vterm-here (&optional arg)
  "Open vterm in the directory of the current buffer.
ARG: see `h7/shell-split-window'."
  (interactive "P")
  (let* ((dir (h7/shell-dir))
         (name (string-join
                (last (split-string (abbreviate-file-name dir) "/" t) 5)
                "/")))
    (h7/shell-split-window arg)
    (let ((default-directory dir))
      (vterm (format "*vterm: %s*" name)))))

(defalias 'vterm-here #'h7/vterm-here)  ; old name, keeps habits

(use-package vterm
  :ensure t                             ; MELPA
  :commands (vterm)
  :bind (("C-<F9>" . h7/vterm-here)
         :map vterm-mode-map
         ("C-v" . vterm-yank)
         ("S-<insert>" . vterm-yank)
         ([kp-insert] . vterm-yank-primary)
         ([kp-enter] . vterm-yank)
         ([kp-divide] . vterm-yank-pop)
         ([kp-multiply] . vterm-copy-mode))
  :init
  (setq vterm-module-cmake-args "-DUSE_SYSTEM_LIBVTERM=no")
  :custom
  (vterm-max-scrollback 18000))

(use-package multi-vterm
  :ensure t                             ; MELPA
  :after vterm
  :bind (("C-S-<f9>" . multi-vterm)
         :map vterm-mode-map
         ("C-<f7>" . multi-vterm-prev)
         ("C-<f8>" . multi-vterm-next)))

;; ---( tmux / atch )-----------------------------------------------------

(defun h7/term-session (program name)
  "Attach to or create session NAME of PROGRAM in a terminal buffer."
  (unless (executable-find program (file-remote-p default-directory))
    (user-error "%s not found on this host" program))
  (h7/term-run program
               (if (equal program "tmux")
                   (list "new-session" "-A" "-s" name)
                 (list name))
               (format "*%s: %s*" program name)))

(defun h7/term-tmux (name)
  "Attach to or create the tmux session NAME."
  (interactive (list (read-string "tmux session: " "main")))
  (h7/term-session "tmux" name))

(defun h7/term-atch (name)
  "Attach to or create the atch session NAME."
  (interactive (list (read-string "atch session: " "main")))
  (h7/term-session "atch" name))

;; ---( backend selector )------------------------------------------------

(defcustom h7/term-backend 'ghostel
  "Terminal emulator for `h7/term-run' and Eshell visual commands."
  :type '(choice (const :tag "Ghostel" ghostel)
                 (const :tag "Eat" eat)
                 (const :tag "Vterm" vterm)
                 (const :tag "Built-in term" term))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'h7/eshell-apply-visual-backend)
           (h7/eshell-apply-visual-backend val)))
  :group 'h7-shell)
```

### Eshell changes

#### ENH-01: Eshell block rewrite (completion actually applied)

- Location: org heading "Shell > Eshell", `:preface`
- Status: enhancement and defect
- Evidence: `(setq-local completion-at-point-functions` (at `:preface`
  level)
- Recommendation: those `setq-local` calls and `(corfu-mode)` run once,
  in whatever buffer is current when Eshell loads, so Eshell buffers get
  no pcomplete, cape or corfu setup. Move them into an `eshell-mode`
  hook. The same patch:
  - adds `eshell-smart` and `eshell-tramp` to the module list;
  - sets `eshell-prefer-lisp-functions` to `nil`;
  - uses `keymap-set` and `:hook`;
  - makes the xterm-color filter buffer-local;
  - rewrites the prompt with built-ins and Tramp awareness, with the
    same look;
  - fixes the `eshell-syntax-highlighting` loader. `:after eshell-mode`
    waits for a feature that nothing provides (`esh-mode` is the
    feature), so the package probably never loaded; confirm with
    `(featurep 'eshell-syntax-highlighting)`. Confidence on that last
    point: Low (_needs verification_).
- Risk: Medium; Effort: Medium; Confidence: High

#### PATCH-01

- Resolves: OBS-02, OBS-03, OBS-04, OBS-05, DUP-01, DUP-02, DUP-03,
  DUP-08, ENH-01
- Target org heading: "Shell > Eshell", block `shell-eshell`
- Action: replaces
- Platforms: all; remote-aware through `file-remote-p`
- Rollback: restore the old block from git (the old config registers the
  hooks itself, so nothing else needs undoing)

```elisp
;; ---( eshell )----------------------------------------------------------

;; @see: https://www.gnu.org/software/emacs/manual/html_node/eshell/

(defun h7/eshell-prompt ()
  "Prompt: [remote prefix] last three directories, then lambda (gamma: root)."
  (let* ((dir default-directory)
         (remote (or (file-remote-p dir) ""))
         (tail (string-join
                (last (split-string
                       (abbreviate-file-name (file-local-name dir)) "/" t)
                      3)
                "/")))
    (concat (propertize remote 'face '(:foreground "Salmon" :weight bold))
            (propertize tail 'face '(:foreground "CornflowerBlue"
                                                 :weight bold))
            (if (or (zerop (user-uid))
                    (equal (file-remote-p dir 'user) "root"))
                " γ "
              " λ "))))

(defun h7/eshell-here (&optional arg dir)
  "Open a new eshell in DIR, default the directory of the current buffer.
ARG: see `h7/shell-split-window'."
  (interactive "P")
  (let* ((dir (or dir (h7/shell-dir)))
         (name (file-name-nondirectory (directory-file-name dir))))
    (h7/shell-split-window arg)
    (let ((default-directory dir))
      (eshell t))
    (rename-buffer (format "*eshell: %s*" name) t)))

(defun h7/eshell-there (host)
  "Open an eshell on HOST (name, user@host or a full Tramp directory)."
  (interactive "sHost: ")
  (h7/eshell-here nil (h7/tramp-host-directory host)))

(defun h7/eshell-clear-buffer ()
  "Clear the Eshell buffer, scrollback included."
  (interactive)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (eshell-send-input)))

(defun h7/eshell-copy-or-send-input (arg)
  "Copy the active region, then send the input (or go to the end)."
  (interactive "P")
  (require 'em-smart)
  (when (use-region-p)
    (copy-region-as-kill (region-beginning) (region-end)))
  (if (or arg
          (and (> (point) eshell-last-input-start)
               (< (point) eshell-last-input-end))
          (>= (point) eshell-last-output-end))
      (eshell-send-input)
    (eshell-smart-goto-end)))

(defun h7/eshell-expand-spawn (beg end)
  "Turn a trailing `&!' of the input between BEG and END into `spawn '."
  (save-excursion
    (goto-char end)
    (when (looking-back "&!" beg)
      (delete-region (match-beginning 0) (match-end 0))
      (goto-char beg)
      (insert "spawn "))))

(defun h7/eshell-first-time ()
  "Run once per session, when the first Eshell starts."
  (add-hook 'eshell-expand-input-functions #'h7/eshell-expand-spawn))

(defun h7/eshell-setup ()
  "Per-buffer Eshell setup (`eshell-mode-hook')."
  (setenv "TERM" "xterm-256color")      ; buffer-local environment
  ;; colours: xterm-color replaces `eshell-handle-ansi-color'
  (add-hook 'eshell-preoutput-filter-functions #'xterm-color-filter nil t)
  (setq-local eshell-output-filter-functions
              (remove 'eshell-handle-ansi-color
                      eshell-output-filter-functions))
  ;; completion: corfu + pcomplete + history (must run in this buffer)
  (setq-local completion-styles '(basic partial-completion)
              corfu-auto nil
              completion-at-point-functions
              (list (cape-capf-super #'pcomplete-completions-at-point
                                     #'cape-history)))
  (corfu-mode 1))

;; Commands.  `eshell/NAME' is the Eshell naming scheme, not ours.

(defun h7/eshell--files (files)
  "Flatten FILES (globs give lists) into a list of strings."
  (mapcar #'eshell-stringify (flatten-tree files)))

(defun eshell/e (&rest files)
  "Visit FILES: the first here, the others in other windows."
  (let ((files (h7/eshell--files files)))
    (when files
      (find-file (car files))
      (mapc #'find-file-other-window (cdr files)))
    nil))

(defun eshell/ee (&rest files)
  "Visit FILES, all in other windows."
  (mapc #'find-file-other-window (h7/eshell--files files))
  nil)

(defalias 'eshell/emacs #'eshell/e)

(defun eshell/gst (&optional dir)
  "Magit status of DIR, default the current directory."
  (magit-status (and dir (eshell-stringify dir)))
  nil)

(defun eshell/v (&rest args)
  "Run the visual command ARGS in the `h7/term-backend' terminal."
  (apply #'eshell-exec-visual (h7/eshell--files args)))

(defalias 'eshell/z #'eshell-life-is-too-much)

(use-package eshell
  :ensure nil                           ; built-in
  :commands (eshell eshell-command)
  :bind ("C-!" . h7/eshell-here)
  :hook ((eshell-mode . h7/eshell-setup)
         (eshell-first-time-mode . h7/eshell-first-time))
  :custom
  (eshell-login-script "~/.emacs-site/config/eshell/eprofile")
  (eshell-rc-script "~/.emacs-site/config/eshell/eshellrc")
  (eshell-aliases-file "~/.emacs-site/config/eshell/ealiases")
  (eshell-history-size 5000)
  (eshell-buffer-maximum-lines 5000)
  (eshell-hist-ignoredups t)
  (eshell-save-history-on-exit t)
  (eshell-prefer-lisp-functions nil)    ; t lets `ss', `ranger' shadow tools
  (eshell-scroll-to-bottom-on-input t)
  (eshell-destroy-buffer-when-process-dies t)
  (eshell-ls-use-colors t)
  (eshell-ls-initial-args nil)
  (eshell-where-to-jump 'begin)
  (eshell-review-quick-commands nil)
  (eshell-smart-space-goes-to-end t)
  (eshell-prompt-regexp "^[^#$γλ\n]* [#$γλ] ")
  (eshell-prompt-function #'h7/eshell-prompt)
  (eshell-visual-commands
   '("vi" "vim" "nvim" "mc" "ranger" "yazi" "htop" "btop" "top" "ssh"
     "tmux" "atch" "less" "more" "fish"))
  (eshell-visual-subcommands '(("git" "log" "diff" "show")))
  :config
  ;; eshell-tramp: su/sudo/doas through Tramp; eshell-smart: smart goto-end
  (dolist (m '(eshell-smart eshell-tramp))
    (add-to-list 'eshell-modules-list m)))

(with-eval-after-load 'esh-mode
  (keymap-set eshell-mode-map "<home>" #'beginning-of-line)
  (keymap-set eshell-mode-map "<tab>" #'completion-at-point)
  (keymap-set eshell-mode-map "<return>" #'h7/eshell-copy-or-send-input)
  (keymap-set eshell-mode-map "C-l" #'h7/eshell-clear-buffer)
  (keymap-set eshell-mode-map "C-d" #'self-insert-command))

(with-eval-after-load 'em-hist
  (keymap-set eshell-hist-mode-map "<up>" #'previous-line)
  (keymap-set eshell-hist-mode-map "<down>" #'next-line)
  (keymap-set eshell-hist-mode-map "C-<up>"
              #'eshell-previous-matching-input-from-input)
  (keymap-set eshell-hist-mode-map "C-<down>"
              #'eshell-next-matching-input-from-input)
  (keymap-set eshell-hist-mode-map "M-r" #'consult-history))

(use-package xterm-color
  :ensure t                             ; MELPA
  :commands (xterm-color-filter)
  :custom (xterm-color-preserve-properties t))

(use-package eshell-toggle
  :ensure t                             ; MELPA
  :custom
  (eshell-toggle-size-fraction 3)
  (eshell-toggle-find-project-root-package t)
  (eshell-toggle-run-command nil)
  (eshell-toggle-init-function #'eshell-toggle-init-eshell)
  :bind ("C-~" . eshell-toggle))

(use-package eshell-syntax-highlighting
  :ensure t                             ; MELPA
  :after esh-mode                       ; was `eshell-mode': not a feature
  :config
  (eshell-syntax-highlighting-global-mode +1))

(use-package pcmpl-args
  :ensure t                             ; MELPA (_needs verification_)
  :after esh-mode)

;; Visual commands: one backend at a time, chosen by `h7/term-backend'.
;; vterm: `eshell-vterm' (MELPA); eat: NonGNU ELPA; ghostel: MELPA.
(use-package eshell-vterm
  :ensure t
  :defer t)

(use-package eat
  :ensure t                             ; NonGNU ELPA
  :defer t)

(defconst h7/eshell--visual-modes
  '((ghostel ghostel-eshell ghostel-eshell-visual-command-mode)
    (eat     eat            eat-eshell-visual-command-mode)
    (vterm   eshell-vterm   eshell-vterm-mode))
  "Alist (BACKEND FEATURE MODE) of Eshell visual-command integrations.")

(defun h7/eshell-apply-visual-backend (backend)
  "Enable the Eshell visual-command mode of BACKEND, disable the others.
BACKEND `term' leaves every mode off: Eshell then uses built-in `term'."
  (pcase-dolist (`(,name ,feature ,mode) h7/eshell--visual-modes)
    (if (eq name backend)
        (if (require feature nil t)
            (funcall mode 1)
          (message "h7: %s unavailable, Eshell uses term" name))
      (when (and (boundp mode) (symbol-value mode))
        (funcall mode -1)))))

(h7/eshell-apply-visual-backend
 (if (boundp 'h7/term-backend) h7/term-backend 'ghostel))
```

#### ENH-03: run a pipeline, show the output in a temporary buffer

- Location: org heading "Shell > Eshell" (new block)
- Status: enhancement
- Evidence: `(defun eshell/cab (&rest args)` and
  `(setq O (eshell/o))`, the old buffer helpers
- Recommendation: one generic mechanism replaces them. It is the Eshell
  virtual redirection target `/dev/buf`, registered in
  `eshell-virtual-targets`, with `>` overwriting and `>>` appending.
  Any pipeline ending in `> /dev/buf` shows its result in `*h7-out*` when
  it finishes. The buffer is read-only, `q` closes it, and ANSI colours
  are applied. Your `rg | tr | cut | sed | sort` example works unchanged.
  I tested it in a real Eshell buffer with external pipelines.
  `C-c s o` shows the last output again. Eshell syntax needs no wrapper
  macro.[^ac-eshell]
- Risk: Low; Effort: Low; Confidence: High

#### PATCH-03

- Resolves: ENH-03, OBS-04
- Target org heading: "Shell > Eshell"
- Action: adds a new `#+begin_src emacs-lisp` block after `shell-eshell`
- Platforms: all; no platform-specific code
- Rollback: delete the block; the redirection `> /dev/buf` then fails
  with "no such file or directory"

```elisp
;; ---( /dev/buf: run, then show the output in a buffer )-----------------
;;
;; Usage, at an Eshell prompt (any pipeline, `>>' appends):
;;   rg -n '^[ ]*[^;]*(keymap-set|define-key)' ~/.emacs-site/*.el |
;;     tr -s ' ' | cut -d: -f3- | sort > /dev/buf
;; The buffer pops up when the command ends; `q' closes it.

(defcustom h7/eshell-output-buffer "*h7-out*"
  "Buffer that receives Eshell output redirected to /dev/buf."
  :type 'string
  :group 'h7-shell)

(defvar h7/eshell--output-pending nil
  "Non-nil when /dev/buf received data during the running command.")

(defun h7/eshell--output-append (object)
  "Append OBJECT to `h7/eshell-output-buffer'."
  (with-current-buffer (get-buffer-create h7/eshell-output-buffer)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (if (stringp object)
                    object
                  (concat (eshell-stringify object) "\n")))))))

(defun h7/eshell--output-target (mode)
  "Prepare the output buffer for redirection MODE; return its writer."
  (with-current-buffer (get-buffer-create h7/eshell-output-buffer)
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (when (eq mode 'overwrite)
      (let ((inhibit-read-only t))
        (erase-buffer))))
  (setq h7/eshell--output-pending t)
  #'h7/eshell--output-append)

(defun h7/eshell-show-output ()
  "Display `h7/eshell-output-buffer' (also used after each command)."
  (interactive)
  (unless (get-buffer h7/eshell-output-buffer)
    (user-error "No output captured yet"))
  (setq h7/eshell--output-pending nil)
  (with-current-buffer h7/eshell-output-buffer
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region (point-min) (point-max)))
    (goto-char (point-min)))
  (display-buffer h7/eshell-output-buffer))

(defun h7/eshell--output-maybe-show ()
  "Hook: show the output buffer once the command that filled it ends."
  (when h7/eshell--output-pending
    (h7/eshell-show-output)))

(with-eval-after-load 'esh-io
  (add-to-list 'eshell-virtual-targets
               '("/dev/buf" h7/eshell--output-target t)))

(add-hook 'eshell-post-command-hook #'h7/eshell--output-maybe-show)
```

### Tramp changes

#### ENH-06: Tramp defaults, podman, sudo and remote Magit

- Location: org heading "Shell > Tramp"
- Status: enhancement
- Evidence: `(use-package tramp` with an empty body
- Recommendation: the built-in default method is `scp`; set `ssh`.
  Add `tramp-own-remote-path` so remote `git` and `podman` are found in
  user directories.[^ac-tramp] Skip lock files and auto-save-visited on
  remote files.[^ac-tramp-faq] Podman is built in
  (`tramp-container`, Emacs 29 and later): `/podman:NAME:/` locally and
  `/ssh:HOST|podman:NAME:/` through a host. `h7/tramp-podman-shell` lists
  the containers on the current host, local or remote, and opens Eshell
  (or ghostel with `C-u`). `h7/tramp-sudo-reopen` reopens the current
  file as root, also through a host. Remote Magit works through Tramp;
  `magit-remote-git-executable` defaults to `git`.[^ac-magit]
  `tramp-direct-async-process` is left off. Magit's own docstring says
  that with it on, staging hangs unless
  `magit-tramp-pipe-stty-settings` is `pty`. See DEF-03.
- Risk: Low; Effort: Medium; Confidence: Medium

#### PATCH-04

- Resolves: ENH-06
- Target org heading: "Shell > Tramp", block `shell-tramp`
- Action: replaces
- Platforms: all; podman helper needs `podman` on the host,
  `(file-remote-p default-directory)` selects local or remote
- Rollback: restore `(use-package tramp)`; the `h7/` commands bound in
  PATCH-06 become void

```elisp
;; ---( tramp )-----------------------------------------------------------

;; @see: https://www.gnu.org/software/emacs/manual/html_node/tramp/

(defun h7/tramp-host-directory (host)
  "Return a Tramp directory for HOST (name, user@host or Tramp name)."
  (if (string-prefix-p "/" host)
      host
    (format "/ssh:%s:" host)))

(defun h7/tramp-sudo-reopen ()
  "Reopen the current file or directory as root, local or remote."
  (interactive)
  (let* ((file (or buffer-file-name default-directory))
         (remote (file-remote-p file))
         (target
          (cond
           ((member (file-remote-p file 'method) '("sudo" "su" "doas"))
            (user-error "Already root"))
           (remote (concat (substring remote 0 -1) "|sudo:"
                           (file-remote-p file 'host) ":"
                           (file-local-name file)))
           (t (concat "/sudo::" file)))))
    (if buffer-file-name
        (find-alternate-file target)
      (dired target))))

(defun h7/tramp-podman-directory ()
  "Return the root of a running podman container chosen by the user.
Containers are listed on the host of `default-directory'."
  (let* ((hop (file-remote-p default-directory))
         (names (with-temp-buffer
                  (unless (eq 0 (process-file "podman" nil t nil
                                              "ps" "--format" "{{.Names}}"))
                    (user-error "podman failed on %s" (or hop "localhost")))
                  (split-string (buffer-string) "\n" t)))
         (name (completing-read "Container: " names nil t)))
    (concat (if hop (concat (substring hop 0 -1) "|") "/")
            "podman:" name ":/")))

(defun h7/tramp-podman-shell (&optional arg)
  "Open an Eshell in a running podman container (ghostel with ARG)."
  (interactive "P")
  (let ((dir (h7/tramp-podman-directory)))
    (if arg
        (let ((default-directory dir))
          (ghostel t))
      (h7/eshell-here nil dir))))

(use-package tramp
  :ensure nil                           ; built-in; also on GNU ELPA
  :defer t
  :custom
  (tramp-default-method "ssh")          ; the built-in default is scp
  (remote-file-name-inhibit-locks t)
  (remote-file-name-inhibit-auto-save-visited t)
  :config
  ;; find git, podman, uv ... in the remote user's own PATH
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

;; Remote magit: runs git on the remote host through Tramp.
(use-package magit
  :ensure t                             ; NonGNU ELPA / MELPA
  :defer t
  :custom
  (magit-remote-git-executable "git"))  ; resolved via `tramp-remote-path'

;; Containers: /podman:NAME:/ (local), /ssh:HOST|podman:NAME:/ (remote)
;; are built into Tramp since Emacs 29 (`tramp-container'); `docker-tramp'
;; is no longer needed.
```

### Processes changes

#### ENH-07: filter that hides Emacs's internal processes, with a toggle

- Location: org heading "Shell > Processes"
- Status: enhancement and defect
- Evidence: `(proced-filter-children process-alist (emacs-pid))`
- Recommendation: replace the inverted `local` filter with `h7-hide`. It
  removes only Emacs's own descendants whose command line matches
  `h7/proced-internal-regexps`: ruff, pyright, `LanguageServer`,
  `JuliaWorkspaces`, epdfinfo and Magit's `git --no-pager`. It leaves
  remote listings untouched, since `(emacs-pid)` is meaningless there.
  Press `I` in Proced to toggle. `h7/format-proc-args` also discarded its
  colour, because each branch ended with `exe` instead of the
  propertized string. It also compared against `"python"` after
  `file-name-base`, which turns `python3.12` into `python3`; both are
  fixed. Default `proced-auto-update-flag t` re-polls remote hosts every
  interval, so consider `nil` for remote use.
- Risk: Low; Effort: Medium; Confidence: High

#### PATCH-05

- Resolves: OBS-08, DUP-07, ENH-07
- Target org heading: "Shell > Processes", block `processes`
- Action: replaces (the `projector` block is dropped)
- Platforms: local and remote; guard `(file-remote-p default-directory)`
  inside the filter
- Rollback: restore the old block; Proced then falls back to its own
  filters (`F` / `f`)

```elisp
;; ---( proced )----------------------------------------------------------

(defcustom h7/proced-internal-regexps
  '("rust-analyzer" "ruff server" "pyright" "LanguageServer"
    "JuliaWorkspaces" "epdfinfo" "\\`git --no-pager" "telega")
  "Regexps matching command lines of Emacs-owned helper processes."
  :type '(repeat regexp)
  :group 'proced)

(defun h7/proced-filter-hide-internal (process-alist)
  "Drop Emacs-owned helper processes from PROCESS-ALIST.
Only local listings are filtered; a remote one is returned as is."
  (if (file-remote-p default-directory)
      process-alist
    (let ((mine (mapcar #'car
                        (proced-filter-children process-alist (emacs-pid) t))))
      (seq-remove
       (lambda (proc)
         (and (memq (car proc) mine)
              (let ((args (cdr (assq 'args (cdr proc)))))
                (and args
                     (seq-some (lambda (re) (string-match-p re args))
                               h7/proced-internal-regexps)))))
       process-alist))))

(defun h7/proced-toggle-internal ()
  "Toggle between hiding and showing Emacs's internal sub-processes."
  (interactive)
  (setq-local proced-filter
              (if (eq proced-filter 'h7-hide) 'all 'h7-hide))
  (proced-update t t)
  (message "Emacs internal processes: %s"
           (if (eq proced-filter 'h7-hide) "hidden" "shown")))

(defcustom h7/proced-exe-colors
  '(("\\`java\\'" . "#f89820") ("\\`python[0-9.]*\\'" . "#9898f8")
    ("\\`Rscript?\\'" . "#20f820") ("\\`node\\'" . "#f8f020")
    ("\\`julia\\'" . "#c070f0"))
  "Alist (REGEXP . COLOR) used to colour executables in Proced."
  :type '(alist :key-type regexp :value-type color)
  :group 'proced)

(defun h7/format-proc-args (args)
  "Like `proced-format-args' for ARGS, colouring the executable name."
  (let* ((base (proced-format-args args))
         (cut  (string-search " " base))
         (exe  (file-name-nondirectory (if cut (substring base 0 cut) base)))
         (rest (if cut (substring base cut) ""))
         (col  (cdr (seq-find (lambda (e) (string-match-p (car e) exe))
                              h7/proced-exe-colors))))
    (concat (propertize exe 'font-lock-face
                        (if col `(:foreground ,col) 'proced-executable))
            rest)))

(use-package proced
  :ensure nil                           ; built-in
  :bind (:map proced-mode-map
              ("I" . h7/proced-toggle-internal))
  :config
  (add-to-list 'proced-filter-alist
               '(h7-hide (fun-all . h7/proced-filter-hide-internal)))
  (setf (alist-get 'args proced-grammar-alist)
        '("Args" h7/format-proc-args left proced-string-lessp nil
          (args pid) (nil t nil)))
  (add-to-list 'proced-format-alist '(min pid tree start (args comm)))
  :custom
  (proced-tree-flag t)
  (proced-auto-update-flag t)
  (proced-show-remote-processes t)      ; remote default-directory: remote ps
  (proced-enable-color-flag t)
  (proced-format 'min)
  (proced-filter 'h7-hide))
```

### Scripts changes

#### ENH-08: enable the built-in shellcheck backend

- Location: org heading "Shell > Scripts"
- Status: enhancement
- Evidence: `;; alt-x flymake-mode`
- Recommendation: enable `flymake-mode` on `sh-base-mode`. It is the
  parent of `sh-mode` and `bash-ts-mode`, so one hook covers both.
  `sh-shellcheck-arguments` stays at its default.
- Risk: Low; Effort: Low; Confidence: High

#### PATCH-08

- Resolves: OBS-09, ENH-08
- Target org heading: "Shell > Scripts", block `shell-script`
- Action: replaces
- Platforms: all; needs `shellcheck` on PATH (not in your listed
  toolchain)
- Rollback: restore the old block

```elisp
;; ---( sh-script )-------------------------------------------------------

;; `sh-mode' and `bash-ts-mode' register the built-in shellcheck backend
;; `sh-shellcheck-flymake' themselves; only Flymake has to be enabled.
;; Needs `shellcheck' on PATH (not part of the uv/npm toolchain).
;; Optional: (setopt sh-shellcheck-arguments '("-x")) to follow `source'.
(use-package sh-script
  :ensure nil                           ; built-in
  :defer t
  :hook (sh-base-mode . flymake-mode))  ; also runs for `bash-ts-mode'
```

### Ranger changes

#### ENH-09: launch the terminal file manager, open files in Emacs or vim

- Location: org heading "Shell > Ranger"
- Status: enhancement
- Evidence: `(use-package ranger` with `:bind ("C-, C-," . ranger)`
- Recommendation: the package `ranger.el` is an Emacs/dired clone of
  ranger, not the terminal program.[^ac-ranger-el] Keep it for the
  existing key. Add `h7/term-fm`, which starts `ranger` (`yazi`, `lf` or
  `nnn` through `h7/term-fm-program`) in a terminal buffer. Its `EDITOR`
  and `VISUAL` point at `emacsclient -n`. With a TCP server (yours) the
  server file is passed explicitly. With `C-u`, or on a remote host, they
  point at `vim` in the same terminal. The file manager's own opener
  (rifle for ranger) then uses them. Verify with `rifle -l FILE`.
- Risk: Low; Effort: Medium; Confidence: Medium

#### PATCH-07

- Resolves: OBS-10, DUP-06, ENH-09
- Target org heading: "Shell > Ranger", block `shell-ranger`; the
  `shell-other` block is deleted
- Action: replaces
- Platforms: terminal buffers; `emacsclient` is used only when
  `(file-remote-p default-directory)` is nil, otherwise vim
- Rollback: restore both old blocks

```elisp
;; ---( terminal file manager )-------------------------------------------

(require 'server)

(defcustom h7/term-fm-program "ranger"
  "Terminal file manager started by `h7/term-fm' (ranger, yazi, lf, nnn)."
  :type 'string
  :group 'h7-shell)

(defun h7/term-fm-editor ()
  "Return the command that opens a file in this Emacs through emacsclient."
  (if server-use-tcp
      (format "emacsclient -n -f %s"
              (shell-quote-argument
               (expand-file-name server-name server-auth-dir)))
    "emacsclient -n"))

(defun h7/term-fm (&optional arg)
  "Run `h7/term-fm-program' in `default-directory' in a terminal buffer.
Files chosen there open in this Emacs (emacsclient).  With prefix
ARG, or on a remote host, they open in vim inside the terminal."
  (interactive "P")
  (let* ((remote (file-remote-p default-directory))
         (editor (if (or arg remote) "vim" (h7/term-fm-editor)))
         (process-environment
          (append (list (concat "EDITOR=" editor)
                        (concat "VISUAL=" editor))
                  process-environment)))
    (unless (executable-find h7/term-fm-program remote)
      (user-error "%s not found" h7/term-fm-program))
    (h7/term-run h7/term-fm-program nil
                 (format "*%s: %s*" h7/term-fm-program
                         (abbreviate-file-name default-directory)))))

;; ranger.el is an Emacs (dired) clone of ranger, not the terminal program.
(use-package ranger
  :ensure t                             ; MELPA
  :bind ("C-, C-," . ranger)            ; shadowed by Org's C-, in Org buffers
  :custom
  (ranger-cleanup-on-disable t)
  (ranger-dont-show-binary t))

;; `sh-toggle' (disabled) removed: use `eshell-toggle' or C-c s.
```

### site-boot.el changes

#### ENH-06b: portable prefix map

- Location: org heading "Shell > Shell/begin"
- Status: enhancement
- Evidence: `;; {{{  @SHELL`
- Recommendation: one prefix map, `h7/shell-map`, on `C-c s`. It works in
  tty frames and inside terminal buffers, where `C-c` is passed through to
  Emacs. `C-c s` is a user-reserved `C-c letter` key. Your file already
  uses `C-c t` (pytest), so `s` was chosen instead. Check other files with
  `rg -n '"C-c s' ~/.emacs-site/*.el`, and with `C-h k C-c s` in Org,
  Python, R, Julia and Markdown buffers. Keys added:
  - `C-c s g` ghostel, `C-c s v` vterm, `C-c s e` Eshell here;
  - `C-c s t` eshell-toggle, `C-c s s` Eshell on a host;
  - `C-c s c` podman container shell, `C-c s x` reopen as root;
  - `C-c s p` proced, `C-c s r` terminal file manager, `C-c s R` ranger.el;
  - `C-c s m` tmux session, `C-c s a` atch session, `C-c s o` last output;
  - `I` in `proced-mode-map` toggles internal processes.
  Command changed under an existing key: `<home>` in Eshell
  (`eshell-bol` to `beginning-of-line`). All other existing keys are
  kept; `C-<return>` in Eshell falls back to the global CUA binding.
  Because `site-keys` loads after `site-pkgs`, it may override these
  (DEF-01).
- Risk: Low; Effort: Low; Confidence: High

#### PATCH-06

- Resolves: DUP-05, DUP-06, ENH-06b
- Target org heading: "Shell > Shell/begin", block `shell-begin`
- Action: replaces
- Platforms: all; `C-c s` is usable in tty frames; GUI-only keys keep
  their `(display-graphic-p)` limitation
- Rollback: restore the old block and delete `C-c s` with
  `(keymap-global-unset "C-c s")`

```elisp
;; ;;;////////////////////////////////////////////////////////////////
;; {{{  @SHELL
;; ;;;////////////////////////////////////////////////////////////////

(defgroup h7-shell nil
  "Shell, terminal and process helpers."
  :group 'processes
  :prefix "h7/")

(defun h7/shell-split-window (arg)
  "Prepare the selected window for a new shell according to prefix ARG.
Nil reuses the window, (4) splits right, (16) splits below."
  (pcase arg
    ('(4)  (select-window (split-window-right)))
    ('(16) (select-window
            (split-window-below (- (/ (window-total-height) 3)))))))

(defun h7/shell-dir ()
  "Directory of the current file, or `default-directory'."
  (if buffer-file-name
      (file-name-directory buffer-file-name)
    default-directory))

(defvar-keymap h7/shell-map
  :doc "Shell, terminal and process commands (prefix C-c s)."
  :prefix 'h7/shell-prefix
  "g" #'ghostel
  "v" #'h7/vterm-here
  "e" #'h7/eshell-here
  "t" #'eshell-toggle
  "s" #'h7/eshell-there
  "c" #'h7/tramp-podman-shell
  "x" #'h7/tramp-sudo-reopen
  "p" #'proced
  "r" #'h7/term-fm
  "R" #'ranger
  "m" #'h7/term-tmux
  "a" #'h7/term-atch
  "o" #'h7/eshell-show-output)

(keymap-global-set "C-c s" 'h7/shell-prefix)
```

#### ENH-10: with-editor in shell buffers

- Location: Resource 2 and the Magit section
- Status: enhancement
- Evidence: `export EDITOR="emacsclient -c -a emacs"`
- Recommendation: let `with-editor` export `EDITOR` into Eshell, `shell`
  and vterm. I have not checked ghostel buffers, so ghostel is left to
  `ghostel_cmd`. See PATCH-09.
- Risk: Low; Effort: Low; Confidence: Medium

#### PATCH-09

- Resolves: OBS-07, DUP-03, ENH-10
- Target org heading: "Shell > Eshell"
- Action: adds, at the end of the new block of PATCH-03 or as a block of
  its own
- Platforms: all; local buffers
- Rollback: delete the block; keep `eprofile` as in Resource 2

```elisp
(use-package with-editor
  :ensure t                             ; NonGNU ELPA / MELPA
  :hook ((eshell-mode shell-mode vterm-mode) . with-editor-export-editor))
```

#### DEF-01: verify cross-file overrides

- Location: `site-boot.el` load order
- Status: deferred, _needs verification_
- Evidence: `site-keys` and `site-cust` load after `site-pkgs`
- Recommendation: run the `rg` commands from DUP-09 and DUP-10 before
  applying PATCH-06. Re-run after every change to `site-keys.el` or
  `site-cust.el`.
- Risk: Medium; Effort: Low; Confidence: Low (_needs verification_)

#### DEF-02: global ghostel compile and comint modes

- Location: org heading "Shell > Term"
- Status: deferred
- Evidence: `(use-package ghostel-compile` and `ghostel-comint-global-mode`
- Recommendation: they redirect every `M-x compile` and comint session to
  ghostel. Kept as they are. Observe `pytest` and `ruff` runs
  before changing them.
- Risk: Medium; Effort: Low; Confidence: Medium

#### DEF-03: remote Magit commit editing and direct-async

- Location: org heading "Shell > Tramp"
- Status: deferred
- Evidence: `(use-package tramp` (no direct-async setting)
- Recommendation: test `magit-status`, stage, and `magit-commit` on a
  `/ssh:` repository. Commit message editing relies on with-editor and
  the TCP server; I could not confirm it. If you ever enable
  `tramp-direct-async-process`, set `magit-tramp-pipe-stty-settings` to
  `pty`, as Magit's docstring advises.
- Risk: Medium; Effort: Medium; Confidence: Low (_needs verification_)

#### DEF-04: C-d self-insert and the spawn tool

- Location: org heading "Shell > Eshell"
- Status: deferred
- Evidence: `(define-key eshell-mode-map (kbd "C-d") 'self-insert-command)`
- Recommendation: `C-d` as `self-insert-command` inserts a literal
  control character. If that is not deliberate, remove it. The `&!`
  suffix expands to an external `spawn` command that I could not find;
  keep it only if that program exists.
- Risk: Low; Effort: Low; Confidence: Low (_needs verification_)

## Enhanced resources

### Resource 1: Shell subtree

To avoid printing about 650 lines twice, the replacements are the code of
the patches above. Each sub-heading below states which patch is its
replacement, keeping the `:tangle yes` inherited from the file.

#### Shell/begin replacement

- PATCH-06 replaces block `shell-begin` (the stray line `P` is deleted).

#### Term replacement

- PATCH-02 replaces block `shell-term`.

#### Eshell replacement

- PATCH-01 replaces block `shell-eshell`.
- PATCH-03 adds the `/dev/buf` block after it.
- PATCH-09 adds the `with-editor` block.

#### Tramp replacement

- PATCH-04 replaces block `shell-tramp`.

#### Processes replacement

- PATCH-05 replaces block `processes`.

#### Scripts replacement

- PATCH-08 replaces block `shell-script`.

#### Ranger replacement

- PATCH-07 replaces block `shell-ranger`; delete block `shell-other`.

#### Shell/end replacement

- Unchanged. Keep `;; }}}  .shell`.

### Resource 2: eprofile

This is Eshell syntax, read through `eshell-login-script`. I checked that
it parses and runs in Eshell, and that sourcing the generated file sets
`LS_COLORS` interactively. The first-session ordering is _needs
verification_.[^ac-eshell]

```text
# eprofile: Eshell login script (Eshell syntax, once per session)
# EDITOR/VISUAL come from with-editor (see the Eshell block)
export PAGER=cat
bash -c "if [ -f ~/.dircolors.emacs ] && [ ~/.dircolors.emacs -nt ~/.dircolors.el ]; then dircolors -b ~/.dircolors.emacs | head -n1 | sed -e 's/^/export /' > ~/.dircolors.el; fi"
if (file-readable-p "~/.dircolors.el") { . ~/.dircolors.el }
```

### Resource 3: eshellrc

```text
# eshellrc: Eshell rc script (Eshell syntax, every session)
# Per-session aliases or exports go here. Empty on purpose.
```

### Resource 4: ealiases

Eshell rewrites this file when you run `alias`, so it carries no comments.
`ln`, `ld`, `lf`, `lsd` and the junk alias are gone. Aliases pass their
arguments on because Eshell appends `$*` itself, which I checked in
`em-alias`. Colour formatting for `gg` can move into a git alias.

```text
alias d dired
alias ff find-file
alias ffd find-dired
alias gd magit-diff-unstaged
alias gds magit-diff-staged
alias gg git log --color --graph --oneline --decorate --all
alias l eza -1 --color=always --no-user --no-permissions
alias ll eza --long --header --git --color=always --icons
alias la eza --long --header --git --color=always --icons --all
alias lt eza --long --header --git --color=always -T -L 3
alias lm eza --long --header --git --color=always -T -L 3 -r -s modified
alias lsa ls -AFhl --group-directories-first --color=always
alias lsl ls -Fhl --group-directories-first --color=always
alias s view-file
```

## References

[^ac-emacs-src]: <https://git.savannah.gnu.org/cgit/emacs.git/tree/lisp/eshell>
[^ac-ghostel]: <https://github.com/dakra/ghostel> and <https://dakra.github.io/ghostel/>
[^ac-vterm]: <https://github.com/akermu/emacs-libvterm>
[^ac-atch]: <https://github.com/mobydeck/atch>
[^ac-eat]: <https://codeberg.org/akib/emacs-eat>
[^ac-eshell]: <https://www.gnu.org/software/emacs/manual/html_node/eshell/index.html>
[^ac-eza]: <https://github.com/eza-community/eza>
[^ac-exa]: <https://github.com/ogham/exa>
[^ac-withed]: <https://github.com/magit/with-editor>
[^ac-flymake]: <https://www.gnu.org/software/emacs/manual/html_node/flymake/index.html>
[^ac-tramp]: <https://www.gnu.org/software/emacs/manual/html_node/tramp/index.html>
[^ac-tramp-faq]: <https://www.gnu.org/software/emacs/manual/html_node/tramp/Frequently-Asked-Questions.html>
[^ac-magit]: <https://magit.vc/manual/magit/>
[^ac-proced]: <https://www.gnu.org/software/emacs/manual/html_node/emacs/Proced.html>
[^ac-ranger-el]: <https://github.com/ralesi/ranger.el>

# A:1 (Gemini)

[^](#toc) **_TODO:(a1-ref-gemini)_**

TODO:(a1-gemini) ...

# A:1 (ChatGPT)

[^](#toc) **_TODO:(a1-ref-chatgpt)_**

TODO:(a1-chatgpt) ...

# A:1 (Perplexity)

[^](#toc) **_TODO:(a1-ref-perplexity)_**

TODO:(a1-perplexity) ...

# A:1 (DeepSeek)

[^](#toc) **_TODO:(a1-ref-deepseek)_**

TODO:(a1-deepseek) ...

# A:1 (Kimi)

[^](#toc) **_TODO:(a1-ref-kimi)_**

TODO:(a1-kimi) ...

# A:1 (Vibe)

[^](#toc) **_TODO:(a1-ref-vibe)_**

TODO:(a1-vibe) ...

<!-- }}} \\ %1. -->
<!-- ::{{{ #TAG: TODO:(aa-section) // -->
<details>
<summary></summary>

```{=latex}
\newpage
\clearpage
\appendix
```

</details>

# A:a

## A:a - **TODO:(aa-title)**

[^](#toc)

## Appendix a

TODO:(aa-text) ...

<!-- }}} \\ %a. -->
<!-- {{{ // %*
LocalWords:  GitLab CommonMark GFM GLFM YAML doctype
vim: set foldmethod=marker :
}}} // %* -->
