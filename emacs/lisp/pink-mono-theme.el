;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'pink-mono "Monochrome phosphor pink on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :hue (/ 325.0 360) :saturate 1.5 :lighten 0.15))

(provide 'pink-mono-theme)
