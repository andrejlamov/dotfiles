;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'amber-mono "Monochrome phosphor amber on black."
                    (mono-themes-recolor mono-themes-green-palette (/ 36.0 360) 1.5))

(provide 'amber-mono-theme)
