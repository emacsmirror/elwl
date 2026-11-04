;;; elwl.el --- Wayland client for Emacs Lisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;; Author: Agnes Li <agnes.li@mf.me>
;; Maintainer: Agnes Li <agnes.li@mf.me>
;; URL: https://git.gay/agnes-li/elwl
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.2"))
;; Keywords: comm, tools
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of elwl.

;; elwl is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.

;;; Commentary:

;; elwl is a Wayland client library for Emacs Lisp.  It depends on the
;; unix-domain-process dynamic module for AF_UNIX transport and SCM_RIGHTS
;; file-descriptor passing.
;;
;; Current status: W1.  Protocol XML parsing, wire encoding, connections,
;; objects, dispatch, roundtrips, and the registry are implemented.  The shm
;; and xdg-shell surface layer is W2.

;;; Code:

(require 'elwl-protocol)
(require 'elwl-wire)
(require 'elwl-object)
(require 'elwl-connection)
(require 'elwl-registry)

(provide 'elwl)
;;; elwl.el ends here
