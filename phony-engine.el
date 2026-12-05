;;; phony-engine.el --- Public grammar model for recognition engines -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Erik Präntare

;; Author: Erik Präntare <erik@prantare.xyz>

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU Affero General Public License
;; as published by the Free Software Foundation, either version 3 of
;; the License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public
;; License along with this program.  If not, see
;; <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Functions for recognition engines to read a finalized grammar, as
;; the engine generic functions receive it, without depending on
;; phony's internal structures.  Rules are named by the symbols users
;; define them with; the rules phony generates for interactivity are
;; left out.  Patterns are returned in the syntax of `phony-defun'.
;;
;; To add an engine, register it with `phony-register-engine' and
;; specialize the `phony-engine-' generic functions on it.

;;; Code:

(require 'phony)
(require 'phony-serialize-syntax)

(defconst phony-engine-model-version 1
  "Version of the model these functions expose.
It is incremented when one of them changes incompatibly.")

(defun phony-engine--rule (name grammar)
  "Return the rule NAME in GRAMMAR, or signal an error."
  (or (phony--get-rule name grammar)
      (error "No rule named `%s'" name)))

(defun phony-grammar-rule-names (grammar)
  "Return the names of the rules in GRAMMAR, in definition order."
  (thread-last
    (phony--get-rules grammar)
    (seq-remove #'phony--rule-generated-p)
    (mapcar #'phony--rule-name)))

(defun phony-grammar-modules (grammar)
  "Return an alist of the modules of GRAMMAR to whether they are enabled."
  (mapcar (lambda (module)
            (cons (phony--module-name module) (phony--module-enabled-p module)))
          (phony--modules grammar)))

(defun phony-rule-type (name grammar)
  "Return the type of rule NAME in GRAMMAR.
This is one of `procedure', `dictionary', `open' and `interface'."
  (cl-etypecase (phony-engine--rule name grammar)
    (phony--procedure-rule 'procedure)
    (phony--dictionary 'dictionary)
    (phony--open-rule 'open)
    (phony--interface-rule 'interface)))

(defun phony-rule-documentation (name grammar)
  "Return the documentation string of rule NAME in GRAMMAR."
  (phony--rule-documentation (phony-engine--rule name grammar)))

(defun phony-rule-module (name grammar)
  "Return the module of rule NAME in GRAMMAR, or nil."
  (phony--rule-module (phony-engine--rule name grammar)))

(defun phony-rule-modes (name grammar)
  "Return the modes under which rule NAME in GRAMMAR is active.
The symbol `global' means always."
  (phony--rule-modes (phony-engine--rule name grammar)))

(defun phony-rule-properties (name grammar)
  "Return the properties plist of rule NAME in GRAMMAR.
`phony-rule-property' reads one property without a grammar."
  (phony--rule-properties (phony-engine--rule name grammar)))

(defun phony-rule-interactive-modes (name grammar)
  "Return the modes under which rule NAME in GRAMMAR can be said alone.
Return nil if it is never interactive, which includes rules of disabled
modules."
  (and-let* ((wrapper (phony--interactive-wrapper name grammar)))
    (phony--rule-modes wrapper)))

(defun phony-rule-interactive-p (name grammar)
  "Return non-nil if rule NAME in GRAMMAR can be said alone now."
  (and-let* ((wrapper (phony--interactive-wrapper name grammar)))
    (phony--rule-active-p wrapper)))

(defun phony-rule-anchors (name grammar)
  "Return (BEGINNING . END) for procedure rule NAME in GRAMMAR.
Each is non-nil if the rule must begin or end the utterance."
  (let ((rule (phony-engine--rule name grammar)))
    (cons (phony--procedure-rule-anchor-beginning-p rule)
          (phony--procedure-rule-anchor-end-p rule))))

(defun phony-rule-pattern (name grammar)
  "Return the pattern of procedure rule NAME in GRAMMAR.
It is in the syntax of `phony-defun', as (seq PATTERNS...), with every
argument binding explicit as (ARG PATTERN) and the free-text patterns as
the symbols `phony--builtin-word' and `phony--builtin-phrase'.  String
literals are as defined; `phony-spoken-form' gives how they are said."
  (phony--unparse (phony--procedure-rule-pattern (phony-engine--rule name grammar))))

(defun phony-rule-alternatives (name grammar)
  "Return the names of the alternatives of open rule NAME in GRAMMAR.
These include the rules contributing to it, sorted by name."
  (mapcar #'phony--name
          (phony--open-rule-effective-alternatives-references
           (phony-engine--rule name grammar))))

(defun phony-interface-provider (name grammar)
  "Return the name of the rule providing interface NAME in GRAMMAR, or nil."
  (and-let* ((provider (phony--interface-resolved-provider
                        (phony-engine--rule name grammar))))
    (phony--rule-name provider)))

(defun phony-rule-references (name grammar)
  "Return the names of the rules rule NAME in GRAMMAR may match directly."
  (seq-uniq (mapcar #'phony--name
                    (phony--product-references (phony-engine--rule name grammar)))))

(defun phony-rule-reachable-p (name grammar)
  "Return non-nil if rule NAME can be part of a match in GRAMMAR."
  (phony--rule-reachable-p (phony-engine--rule name grammar)))

(defun phony-rule-active-p (name grammar)
  "Return non-nil if rule NAME in GRAMMAR is active now."
  (phony--rule-active-p (phony-engine--rule name grammar)))

(defun phony-dictionary-entries (name grammar)
  "Return the entries of dictionary NAME in GRAMMAR as an alist.
Keys are the utterances and values their values."
  (copy-sequence (phony--dictionary-mapping (phony-engine--rule name grammar))))

(provide 'phony-engine)
;;; phony-engine.el ends here
