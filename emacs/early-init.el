;; -*- lexical-binding: t; -*-
;; gc: no collections during startup; init.el lowers it afterwards
(setq gc-cons-threshold most-positive-fixnum)

;; frame: turn bars and fringes off before the first frame is drawn,
;; and don't resize the frame when they or the font change
(setq frame-inhibit-implied-resize t)
(setq default-frame-alist
      (append '((menu-bar-lines . 0)
                (tool-bar-lines . 0)
                (vertical-scroll-bars)
                (left-fringe . 0)
                (right-fringe . 0))
              default-frame-alist))
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)
(setq visible-bell nil)

;; packages: load autoloads from one precomputed file
(setq package-quickstart t)
;; native-comp: don't pop up *Warnings* while compiling in the background
(setq native-comp-async-report-warnings-errors 'silent)

(setq use-package-always-defer t)
(setq use-package-always-ensure t)
(setq package-install-upgrade-built-in t)
