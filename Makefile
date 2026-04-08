# Makefile for xlib lisp code

# This file is part of XEmacs.

# XEmacs is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the
# Free Software Foundation; either version 2, or (at your option) any
# later version.

# XEmacs is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
# FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
# for more details.

# You should have received a copy of the GNU General Public License
# along with XEmacs; see the file COPYING.  If not, write to
# the Free Software Foundation, Inc., 59 Temple Place - Suite 330,
# Boston, MA 02111-1307, USA.

VERSION = 1.16
AUTHOR_VERSION = lg@xwem.org--2005/xlib--main--2.1--version-0
MAINTAINER = Zajcev Evgeny <zevlg@yandex.ru>
PACKAGE = xlib
PKG_TYPE = regular
REQUIRES = xlib xemacs-base
CATEGORY = standard

DONTCOMPILE = lisp/_pkg.el lisp/auto-autoloads.el lisp/custom-load.el

ELCS = $(patsubst %.el,%.elc,$(filter-out $(DONTCOMPILE),$(wildcard lisp/*.el)))

AUTOLOAD_PATH = lisp

include ../../XEmacs.rules
