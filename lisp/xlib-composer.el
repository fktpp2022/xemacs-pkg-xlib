;;; xlib-composer.el --- 

;; Copyright (C) 2004,2005 by XWEM Org.

;; Author: Zajcev Evgeny <zevlg@yandex.ru>
;; Created: Fri Jun  4 18:46:04 MSD 2004
;; Keywords: xlib
;; X-CVS: $Id: xlib-composer.el,v 1.2 2005-04-04 19:55:28 lg Exp $

;; This file is part of XWEM.

;; XWEM is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; XWEM is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.

;; You should have received a copy of the GNU General Public License
;; along with XEmacs; see the file COPYING.  If not, write to the Free
;; Software Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA
;; 02111-1307, USA.

;;; Synched up with: Not in FSF

;;; Commentary:

;; Composer.

;;; Code:

(require 'xlib-xlib)

(defstruct X-Composer
  xwin
  xpix)


(defun X:cmr-create (xdpy)
  "On display XDPY create new composer."
  )

(defun X:cmr-resize (xcmr width height)
  "Resize composer XCMR to WIDTH and HEIGHT."
  )


(provide 'xlib-composer)

;;; xlib-composer.el ends here
