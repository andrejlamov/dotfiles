;;; -*- lexical-binding: t -*-

(require 'mono-themes)

(mono-themes-define 'white-mono "Monochrome phosphor white on black."
                    (mono-themes-recolor mono-themes-green-palette
                                         :saturation 0 :lighten 0.4))

(provide 'white-mono-theme)
