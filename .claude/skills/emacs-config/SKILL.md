---
name: emacs-config
description: Rules for editing the Emacs config in this repo (emacs/init.el). Use whenever adding, changing, or moving Emacs configuration, keybindings, packages, or settings.
---

# Editing emacs/init.el

The config is organized by `use-package` blocks. Keep it that way.

## Where new configuration goes

1. **Find the block it belongs to** before editing:
   `grep -n "^(use-package" emacs/init.el`
2. **Built-in, general Emacs settings** (global modes, core variables, `server`, registers, global keymaps) go inside `(use-package emacs ...)`:
   - variables settable via customize → `:custom`
   - everything else → `:config`, under a short `;; topic` comment like the existing sections.
3. **Package- or feature-specific settings** go in that package's existing block (e.g. dired settings in `(use-package dired ...)`, completion in `vertico`/`corfu`/`orderless`).
4. **No fitting block?** Add a new `use-package` block near related ones. Do not add bare top-level forms.
5. **Never append loose forms at the end of the file.** The end holds the `custom-set-variables` / `custom-set-faces` blocks managed by Custom; don't hand-edit those either.

## Verify

After editing, check that the file still parses:

```sh
emacs --batch --eval '(with-temp-buffer (insert-file-contents "emacs/init.el") (goto-char (point-min)) (condition-case _ (while t (read (current-buffer))) (end-of-file (message "parens ok"))))'
```

## Applying to the running Emacs

The config starts an Emacs server, so changes can be applied live with `emacsclient --eval '...'` (if the socket is missing, ask the user to `M-x server-start`).
