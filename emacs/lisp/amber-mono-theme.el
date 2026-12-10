;;; amber-mono-theme.el --- Monochrome amber-on-black theme -*- lexical-binding: t -*-

;;; Code:

(require 'mono-themes)

(mono-themes-define 'amber-mono "Monochrome phosphor amber on black."
                    (mono-themes-recolor mono-themes-green-palette (/ 36.0 360) 1.5))

(provide 'amber-mono-theme)
;;; amber-mono-theme.el ends here
