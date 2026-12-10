;;; -*- lexical-binding: t -*-
(setq gc-cons-threshold most-positive-fixnum)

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

(setq native-comp-async-report-warnings-errors 'silent)

(setq use-package-always-defer t)
(setq use-package-always-ensure t)
(setq package-install-upgrade-built-in t)
