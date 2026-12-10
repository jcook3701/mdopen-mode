# SPDX-FileCopyrightText: Copyright (c) 2026, Jared W. Cook
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Standard CI interface (every repository): `make CI=1 install`, then `make CI=1 test`.
# test mirrors the GitHub workflow: load the package, byte-compile it and check the package headers cask package
# relies on. Native CI uses Debian bookworm's Emacs (28.2, inside the GitHub matrix 25.3-29.4).

EMACS ?= emacs
# Emacs comes from the signed Debian archive over https (the CI package proxy only tunnels https). In CI the
# standard workflow runs `install` as root in the shared Debian image; elsewhere it only checks Emacs is there.
APT_SOURCES := /etc/apt/sources.list.d/debian.sources
APT := apt-get -o Acquire::https::Proxy=$(or $(https_proxy),DIRECT) -o Acquire::http::Proxy=DIRECT

.PHONY: help install test

help: ## Show available targets.
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  %-10s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

install: ## CI: install emacs-nox from Debian; elsewhere: check that Emacs is installed.
ifeq ($(CI),1)
	sed -i 's#http://deb.debian.org/#https://deb.debian.org/#g' $(APT_SOURCES)
	$(APT) update -qq
	$(APT) install --yes --quiet --no-install-recommends emacs-nox
endif
	$(EMACS) --version

test: ## Load, byte-compile and package-check mdopen-mode.el.
	$(EMACS) -Q --batch -L . -l mdopen-mode.el --eval "(unless (featurep 'mdopen-mode) (kill-emacs 1))"
	$(EMACS) -Q --batch -L . --eval "(setq byte-compile-error-on-warn nil)" -f batch-byte-compile mdopen-mode.el
	$(EMACS) -Q --batch --eval "(progn (require 'package) (with-temp-buffer (insert-file-contents \"mdopen-mode.el\") (emacs-lisp-mode) (let ((info (package-buffer-info))) (princ (format \"package %s %s\\n\" (package-desc-name info) (package-version-join (package-desc-version info)))))))"
	rm -f mdopen-mode.elc
