;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'light-blue-mono "Monochrome phosphor light blue on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :hue (/ 200.0 360) :saturate 1.5 :lighten 0.4))

(provide 'light-blue-mono-theme)
