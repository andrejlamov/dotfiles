;;; amber-mono-theme.el --- Monochrome amber-on-black theme -*- lexical-binding: t -*-

;;; Code:

(require 'mono-themes)

(mono-themes-define 'amber-mono "Monochrome phosphor amber on black."
                    (mono-themes-recolor mono-themes-green-palette (/ 30.0 360)))

(provide 'amber-mono-theme)
;;; amber-mono-theme.el ends here
