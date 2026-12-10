;;; -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'color)
(require-theme 'modus-themes)

(defconst mono-themes-green-palette
  '((bg-main "#010802")
    (bg-dim "#04120a")
    (bg-alt "#0a1d10")
    (fg-main "#4ae36f")
    (fg-dim "#2a8a45")
    (fg-alt "#8cf5a8")
    (bg-active "#174222")
    (bg-inactive "#06140a")
    (border "#1c5a2c")
    (cursor "#b5ffc6")

    (red "#e4ffea")
    (red-warmer "#e4ffea")
    (red-cooler "#c8ffd4")
    (red-faint "#a5eeb6")
    (green "#7dff9e")
    (green-warmer "#7dff9e")
    (green-cooler "#6af08c")
    (green-faint "#4fbf6b")
    (yellow "#c8ffd4")
    (yellow-warmer "#c8ffd4")
    (yellow-cooler "#b5ffc6")
    (yellow-faint "#8cd69e")
    (blue "#3fcf62")
    (blue-warmer "#5ce67e")
    (blue-cooler "#36b856")
    (blue-faint "#3a9a52")
    (magenta "#9dfdb4")
    (magenta-warmer "#a8ffbd")
    (magenta-cooler "#90f0a8")
    (magenta-faint "#6fc488")
    (cyan "#5ce67e")
    (cyan-warmer "#66ee88")
    (cyan-cooler "#52d873")
    (cyan-faint "#45a85e")

    (bg-red-intense "#3d8a50")
    (bg-green-intense "#2a7a3e")
    (bg-yellow-intense "#357f47")
    (bg-blue-intense "#1f6a33")
    (bg-magenta-intense "#2f7542")
    (bg-cyan-intense "#246f38")

    (bg-red-subtle "#1c3d24")
    (bg-green-subtle "#10351b")
    (bg-yellow-subtle "#1a3a22")
    (bg-blue-subtle "#0c2a15")
    (bg-magenta-subtle "#14321b")
    (bg-cyan-subtle "#0e2e18")

    (bg-added "#0d3218")
    (bg-added-faint "#081f0f")
    (bg-added-refine "#15482a")
    (bg-added-fringe "#2fae55")
    (fg-added "#9dfdb4")

    (bg-changed "#12291a")
    (bg-changed-faint "#0a1a10")
    (bg-changed-refine "#1d3d27")
    (bg-changed-fringe "#1f7a3a")
    (fg-changed "#7dd896")

    (bg-removed "#0a1a0e")
    (bg-removed-faint "#061209")
    (bg-removed-refine "#14281a")
    (bg-removed-fringe "#145024")
    (fg-removed "#3f8a52")

    (bg-mode-line-active "#0f3a1c")
    (fg-mode-line-active "#b5ffc6")
    (bg-completion "#123f1f")
    (bg-popup "#03100a")
    (bg-hover "#1f5a30")
    (bg-hover-secondary "#174a26")
    (bg-hl-line "#0b2213")
    (bg-paren-match "#1f6a33")
    (bg-err "#1c3d24")
    (bg-warning "#16331e")
    (bg-info "#0f2a17")
    (bg-region "#15402a")))

(defconst mono-themes-palette-mappings
  '((err red)
    (warning yellow)
    (info green)

    (fg-link fg-alt)
    (fg-link-visited green-faint)
    (name green)
    (keybind fg-alt)
    (identifier fg-dim)
    (fg-prompt fg-alt)

    (builtin fg-alt)
    (comment fg-dim)
    (constant green)
    (fnname fg-alt)
    (fnname-call fg-main)
    (keyword green)
    (preprocessor green-faint)
    (docstring green-faint)
    (string yellow-cooler)
    (type magenta-cooler)
    (variable fg-main)
    (variable-use fg-main)
    (rx-backslash fg-alt)
    (rx-construct green)
    (property fg-main)

    (accent-0 green)
    (accent-1 fg-alt)
    (accent-2 green-faint)
    (accent-3 red)

    (fg-prose-code fg-alt)
    (prose-done fg-dim)
    (fg-prose-macro green)
    (prose-metadata fg-dim)
    (prose-metadata-value fg-dim)
    (prose-table fg-alt)
    (prose-tag fg-dim)
    (prose-todo red)
    (fg-prose-verbatim fg-alt)

    (fg-heading-0 red)
    (fg-heading-1 yellow)
    (fg-heading-2 green)
    (fg-heading-3 fg-alt)
    (fg-heading-4 fg-main)
    (fg-heading-5 green-faint)
    (fg-heading-6 fg-dim)
    (fg-heading-7 fg-dim)
    (fg-heading-8 fg-dim)

    (fringe unspecified)
    (fg-region unspecified)
    (bg-diff-context bg-dim)))

(defconst mono-themes-faces
  '(`(font-lock-keyword-face ((,c :inherit bold :foreground ,keyword)))
    `(font-lock-builtin-face ((,c :inherit bold :foreground ,builtin)))
    `(font-lock-function-name-face ((,c :inherit bold :foreground ,fnname)))
    `(font-lock-comment-face ((,c :slant italic :foreground ,comment)))
    `(font-lock-doc-face ((,c :slant italic :foreground ,docstring)))
    `(font-lock-type-face ((,c :slant italic :foreground ,type)))
    `(error ((,c :inherit bold :foreground ,err)))
    `(warning ((,c :inherit bold :foreground ,warning)))))

(defconst mono-themes-text-threshold 0.3
  "Colors lighter than this are text; darker ones are backgrounds.")

(cl-defun mono-themes-recolor (palette &key (hue 0) (saturate 0) (lighten 0) saturation)
  "PALETTE with every color moved to HUE, a fraction of the color wheel.
Text colors move SATURATE of the way toward full saturation and LIGHTEN
of the way toward white.  SATURATION, when non-nil, replaces every
color's saturation."
  (mapcar (pcase-lambda (`(,name ,value))
            (pcase-let* ((`(,_ ,s ,l)
                          (apply #'color-rgb-to-hsl
                                 (mapcar (lambda (v) (/ v 65535.0))
                                         (color-values-from-color-spec value))))
                         (text (> l mono-themes-text-threshold))
                         (s (cond (saturation)
                                  (text (min 1 (+ s (* saturate (- 1 s)))))
                                  (t s)))
                         (l (if text (+ l (* lighten (- 1 l))) l)))
              (list name (apply #'color-rgb-to-hex
                                (append (color-hsl-to-rgb hue s l) '(2))))))
          palette))

(defun mono-themes-define (name description palette-partial)
  "Define theme NAME from PALETTE-PARTIAL, a list of (COLOR-NAME HEX)."
  (let ((palette (intern (format "%s-palette" name)))
        (overrides (intern (format "%s-palette-overrides" name))))
    (set palette (modus-themes-generate-palette
                  palette-partial 'cool nil mono-themes-palette-mappings))
    (unless (boundp overrides) (set overrides nil))
    (modus-themes-theme name 'mono-themes description 'dark
                        palette nil overrides 'mono-themes-faces)))

(defconst mono-themes '(matrix-mono amber-mono white-mono red-mono
                                     purple-mono pink-mono light-blue-mono)
  "The monochrome themes, in the order `mono-themes-switch' offers them.")

(defun mono-themes-switch (theme)
  "Load THEME, one of `mono-themes', replacing whatever theme is enabled."
  (interactive
   (list (intern (completing-read "Theme: " mono-themes nil t nil nil
                                  (symbol-name (cadr (memq (car custom-enabled-themes)
                                                           (append mono-themes mono-themes))))))))
  (mapc #'disable-theme custom-enabled-themes)
  (load-theme theme t))

(defun mono-themes--face-attributes (theme)
  "Alist of (FACE . ATTRIBUTES) that THEME sets, for faces defined now.
A face set more than once gets its last setting, as when THEME is enabled."
  (unless (get theme 'theme-settings)
    (load-theme theme t t))
  (let (faces)
    (dolist (setting (get theme 'theme-settings))
      (pcase-let ((`(,kind ,face ,_ ,spec) setting))
        (when-let* (((eq kind 'theme-face))
                    ((facep face))
                    (attributes (face-spec-choose spec)))
          (setf (alist-get face faces) attributes))))
    faces))

(defvar-local mono-themes--buffer-remaps nil
  "Face remapping cookies of this buffer's own theme.")

(defun mono-themes-buffer (theme)
  "Show the current buffer in THEME's colors.
Picking the globally enabled theme drops the buffer's own colors."
  (interactive
   (list (intern (completing-read "Buffer theme: " mono-themes nil t))))
  (mapc #'face-remap-remove-relative mono-themes--buffer-remaps)
  (setq mono-themes--buffer-remaps
        (unless (memq theme custom-enabled-themes)
          (mapcar (pcase-lambda (`(,face . ,attributes))
                    (face-remap-add-relative face attributes))
                  (mono-themes--face-attributes theme)))))

(provide 'mono-themes)
