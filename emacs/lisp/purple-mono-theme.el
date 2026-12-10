;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'purple-mono "Monochrome phosphor purple on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :hue (/ 275.0 360) :saturate 1.5 :lighten 0.3))

(provide 'purple-mono-theme)
