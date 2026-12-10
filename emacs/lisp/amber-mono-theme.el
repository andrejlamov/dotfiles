;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'amber-mono "Monochrome phosphor amber on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :hue (/ 36.0 360) :saturate 1.5 :lighten 0.15))

(provide 'amber-mono-theme)
