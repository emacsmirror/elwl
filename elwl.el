;;; elwl.el --- Wayland client for Emacs Lisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; Author: Agnes Li <agnes.li@mf.me>
;; Maintainer: Agnes Li <agnes.li@mf.me>
;; URL: https://git.gay/agnes-li/elwl
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.2") (fd-fairy "0.1.0"))
;; Keywords: comm, tools
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;; elwl is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;;; Commentary:

;; elwl is a Wayland client library for Emacs Lisp.  It depends on the
;; fd-fairy dynamic module for AF_UNIX transport and SCM_RIGHTS
;; file-descriptor passing.
;;
;; Current status: W3.  Protocol XML parsing, wire encoding, connections,
;; objects, dispatch, roundtrips, the registry, shm buffers, surface/frame
;; callbacks, lifecycle cleanup, wlr-layer-shell, xdg-shell/toplevel,
;; xdg positioners/popups, wl_seat/keyboard/pointer/output, the input
;; translation/focus/grab policy, a frame scheduler, server-created object
;; adoption, the ext-workspace wrapper, and wlr foreign-toplevel support are
;; implemented.

;;; Code:

(require 'elwl-protocol)
(require 'elwl-wire)
(require 'elwl-object)
(require 'elwl-connection)
(require 'elwl-registry)
(require 'elwl-surface)
(require 'elwl-frame)
(require 'elwl-shm)
(require 'elwl-layer-shell)
(require 'elwl-xdg)
(require 'elwl-input)
(require 'elwl-xkb)
(require 'elwl-output)
(require 'elwl-keyboard)
(require 'elwl-pointer)
(require 'elwl-seat)
(require 'elwl-workspace)
(require 'elwl-foreign-toplevel)
(require 'elwl-input-policy)

(provide 'elwl)
;;; elwl.el ends here
