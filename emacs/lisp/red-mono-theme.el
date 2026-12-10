;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'red-mono "Monochrome phosphor red on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :hue 0 :saturate 1.5 :lighten 0.15))

(provide 'red-mono-theme)
