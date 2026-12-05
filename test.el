;;; test.el --- Tests for phony                      -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Erik Präntare

;; This file is part of phony.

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

;;; Code:

(require 'ert)
(require 'phony)
(require 'phony-parser)
(require 'phony-talon)
(require 'phony-experimental)
(require 'phony-engine)

(defmacro phony-test (&rest body)
  "Evaluate BODY in a fresh phony test environment.

In the environment, `phony-mode' is disabled, no rules are bound,
exporters do nothing, and export request debounce is turned off."
  (declare (indent 0))
  `(let ((phony--default-grammar (phony--make-grammar))
         (phony--exported-grammar (phony--make-grammar))
         (phony-export-function #'ignore)
         (phony--dictionary-export-function #'ignore)
         (phony--debounce-export-requests nil)
         (phony--current-grammars nil)
         (phony-mode-was-enabled phony-mode)
         (phony-interactive-mode-was-enabled phony-interactive-mode)
         (phony-parser--literal-normalizer #'identity))
     (unwind-protect
         (progn
           (phony-mode -1)
           ,@body)
       (phony-interactive-mode
        (if phony-interactive-mode-was-enabled 1 -1))
       ;; The export happening in (phony-mode 1) is fine, as it is
       ;; done still in our test environment.
       (phony-mode (if phony-mode-was-enabled 1 -1)))))

(cl-defstruct (phony-test--diagnostic-specification
               (:constructor phony-test--make-diagnostic-specification)
               (:copier nil))
  "A specification for how diagnostics should be reported."
  ( type 'phony--grammar-error
    :type symbol
    :documentation "The diagnostic type.")
  ( cardinality 1
    :type integer
    :documentation "How many times the diagnostic should appear."))

(defmacro phony-test-should-have-diagnostics (&rest diagnostic-specs)
  "Fail if diagnostics of current grammar are not DIAGNOSTIC-SPECS.

DIAGNOSTIC-SPECS is a list of elements (TYPE . ARGS), where TYPE is the
diagnostic type and ARGS is a plist with the following entries:

  :cardinality          How many times the diagnostic should appear.

If an entry is a symbol, :cardinality defaults to 1.

This macro fails the test if the real diagnostics don't match the
specification exactly."
  `(let ((specs (seq-map
                 (lambda (spec-entry)
                   (when (symbolp spec-entry)
                     (setq spec-entry
                           `(,spec-entry :cardinality 1)))
                   (pcase-let* ((`(,type . ,args) spec-entry))
                     (phony-test--make-diagnostic-specification
                      :type type
                      :cardinality (plist-get args :cardinality))))
                 ',diagnostic-specs))
         (diagnostics (phony--grammar-diagnostics
                       (phony--finalize-grammar))))
     (while-let ((diagnostic (pop diagnostics)))
       (let ((spec (seq-find
                    (lambda (spec) (eq (phony--diagnostic-type diagnostic)
                                       (phony-test--diagnostic-specification-type spec)))
                    specs)))
         (unless spec
           (ert-fail
            (format "Got unexpected diagnostic %s"
                    (phony--diagnostic-type diagnostic))))
         (cl-decf (phony-test--diagnostic-specification-cardinality spec))))
     (dolist (spec specs)
       (let ((cardinality (phony-test--diagnostic-specification-cardinality
                           spec)))
         (when (> cardinality 0)
           (ert-fail
            (format "Too few diagnostics of type %s"
                    (phony-test--diagnostic-specification-type spec))))
         (when (< cardinality 0)
           (ert-fail
            (format "Too many diagnostics of type %s"
                    (phony-test--diagnostic-specification-type spec))))))))

(ert-deftest phony-dictionary-get-setf-roundtrip ()
  "Setting a dictionary entry via setf is readable via the getter."
  (phony-test
    (phony-define-dictionary test-dict
      '(("alpha" . 1)))
    (let ((expected 42))
      (setf (phony-dictionary-get "alpha" 'test-dict) expected)
      (should (equal expected (phony-dictionary-get "alpha" 'test-dict))))))

(ert-deftest phony-dictionary-alist-setf-roundtrip ()
  "Setting a dictionary alist via setf is readable via the getter."
  (phony-test
    (phony-define-dictionary test-dict
      '(("alpha" . 1)))
    (let ((expected '(("beta" . 2) ("gamma" . 3))))
      (setf (phony-dictionary-alist 'test-dict) expected)
      (should (equal expected (phony-dictionary-alist 'test-dict))))))

(ert-deftest phony-dictionary-definition-triggers-export ()
  "Defining a dictionary only triggers dictionary export."
  (phony-test
    (let* ((dictionary-export-count 0)
           (rule-export-count 0)
           (phony--dictionary-export-function
            (lambda (_grammar) (cl-incf dictionary-export-count)))
           (phony-export-function
            (lambda (_grammar) (cl-incf rule-export-count))))
      (phony-mode 1)
      (phony-define-dictionary test-dict
        '(("alpha" . 1)))
      (should (= dictionary-export-count 1))
      (should (= rule-export-count 0)))))

(ert-deftest phony-open-rule-definition-triggers-export ()
  "Defining an open rule triggers rule export."
  (phony-test
    (let* ((rule-export-count 0)
           (phony-export-function
            (lambda (_grammar) (cl-incf rule-export-count))))
      (phony-mode 1)
      (phony-define-open-rule test-open-rule)
      (should (= rule-export-count 1)))))

(ert-deftest phony-procedure-rule-definition-triggers-export ()
  "Defining a procedure rule triggers rule export."
  (phony-test
    (let* ((rule-export-count 0)
           (phony-export-function
            (lambda (_grammar) (cl-incf rule-export-count))))
      (phony-mode 1)
      (cl-letf (((symbol-function 'server-running-p) #'always))
        (phony-defun test-procedure-rule "alpha"
          t))
      (should (= rule-export-count 1)))))

(ert-deftest phony-dictionary-modification-triggers-export ()
  "Modifying a dictionary only triggers dictionary export."
  (phony-test
    (phony-mode 1)
    (phony-define-dictionary test-dict
      '(("alpha" . 1)))
    (let* ((dictionary-export-count 0)
           (rule-export-count 0)
           (phony--dictionary-export-function
            (lambda (_grammar) (cl-incf dictionary-export-count)))
           (phony-export-function
            (lambda (_grammar) (cl-incf rule-export-count))))
      (phony-dictionary-put "beta" 'test-dict 2)
      (should (= dictionary-export-count 1))
      (should (= rule-export-count 0))
      (phony-dictionary-remove "beta" 'test-dict)
      (should (= dictionary-export-count 2))
      (should (= rule-export-count 0))
      (phony-set-dictionary-alist 'test-dict '(("gamma" . 3)))
      (should (= dictionary-export-count 3))
      (should (= rule-export-count 0)))))

(defun phony-test--evaluate (sentence)
  "Return the result of parsing and evaluating SENTENCE.

SENTENCE must parse unambiguously into a single command.

If there is no parse, an error is thrown."
  (let ((result (phony-evaluate sentence 'NO-PARSE)))
    (when (eq result 'NO-PARSE)
      (error "No parse available for '%s'" sentence))
    (car result)))

(ert-deftest phony-pattern-literal-value ()
  "Literal patterns evaluate to themselves."
  (phony-test
    (phony-mode 1)
    (phony-defun return-hello ("why" (hello "hello") "there")
      hello)
    (phony--export-all)
    (should (equal (phony-test--evaluate "why hello there") "hello"))))

(ert-deftest phony-pattern-repetition-value ()
  "Repetition patterns evaluate to a list of the contained pattern."
  (phony-test
    (phony-mode 1)
    (phony-defun repeat-single ((x (+ "z")))
      x)
    (phony-defun repeat-sequence ((x (+ "a" "b")))
      x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "z z z") '("z" "z" "z")))
    (should (equal (phony-test--evaluate "a b a b") '(("a" "b") ("a" "b"))))))

(ert-deftest phony-pattern-sequence-value ()
  "Sequence patterns evaluate to a list of the contained patterns."
  (phony-test
    (phony-mode 1)
    (phony-defun sequence ((x (seq "x" (+ "y"))))
      x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "x y y y") '("x" ("y" "y" "y"))))))

(ert-deftest phony-pattern-optional-value ()
  "Optional patterns evaluate to the contained pattern or nil."
  (phony-test
    (phony-mode 1)
    (phony-defun optional1 ("1" (x (? "x")))
      x)
    (phony-defun optional2 ("2" (x (? "x" "y")))
      x)
    (phony-defun optional3 ("3" (x (? (+ "x"))))
      x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "1 x") "x"))
    (should (equal (phony-test--evaluate "1") nil))
    (should (equal (phony-test--evaluate "2 x y") '("x" "y")))
    (should (equal (phony-test--evaluate "2") nil))
    (should (equal (phony-test--evaluate "3 x x x x") '("x" "x" "x" "x")))
    (should (equal (phony-test--evaluate "3") nil))))

(ert-deftest phony-pattern-alternative-value ()
  "Alternation patterns evaluate to the matched alternative."
  (phony-test
    (phony-mode 1)
    (phony-defun alt ((x (| "x" "y" "z")))
      x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "x") "x"))
    (should (equal (phony-test--evaluate "y") "y"))
    (should (equal (phony-test--evaluate "z") "z"))))

(ert-deftest phony-pattern-binding-in-alternative ()
  "Binding in non-matched alternative gets bound to nil."
  (phony-test
    (phony-mode 1)
    (phony-defun alt ((| "x" (x "y")))
      x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "x") nil))
    (should (equal (phony-test--evaluate "y") "y"))))

(ert-deftest phony-dictionary-modification-parses ()
  "Changing a dictionary reflects immediately in the parser."
  (phony-test
    (phony-mode 1)
    (phony-define-dictionary lol
      '(("lol" . 1337)))
    (phony-defun somelol (lol)
      lol)
    (phony--export-all)
    (should (= (phony-test--evaluate "lol") 1337))
    (should-error (phony-test--evaluate "lmao"))
    (setf (phony-dictionary-get "lmao" 'lol) 42)
    (should (= (phony-test--evaluate "lol") 1337))
    (should (= (phony-test--evaluate "lmao") 42))))

(ert-deftest phony-dictionary-removal ()
  "Removing an element from a dictionary reflects in the parser."
  (phony-test
    (phony-mode 1)
    (phony-define-dictionary lol
      '(("lol" . 1337)))
    (phony-defun somelol (lol)
      lol)
    (phony--export-all)
    (should (= (phony-test--evaluate "lol") 1337))
    (phony-dictionary-remove "lol" 'lol)
    (should-error (phony-test--evaluate "lol"))))

(ert-deftest phony-dictionary-replacement ()
  "Replacing contents of a dictionary reflects in the parser."
  (phony-test
    (phony-mode 1)
    (phony-define-dictionary lol
      '(("lol" . 1337)))
    (phony-defun somelol (lol)
      lol)
    (phony--export-all)
    (should (= (phony-test--evaluate "lol") 1337))
    (should-error (phony-test--evaluate "lmao"))
    (phony-set-dictionary-alist 'lol '(("lmao" . 42)))
    (should-error (phony-test--evaluate "lol"))
    (should (= (phony-test--evaluate "lmao") 42))))

(ert-deftest phony-multi-word-literal-in-procedure-rule ()
  "Parser handles multi-word literals in `phony-defun'."
  (phony-test
    (phony-mode 1)
    (phony-defun multi-word ("one two three")
      123)
    (phony-defun multi-word-wild-whitespace ("  wild\nwhite\t\t   space")
      42)
    (phony--export-all)
    (should (= (phony-test--evaluate "one two three") 123))
    (should (= (phony-test--evaluate "wild white space") 42))))

(ert-deftest phony-multi-word-literal-in-dictionary ()
  "Parser handles multi-word literals in `phony-define-dictionary'."
  (phony-test
    (phony-mode 1)
    (phony-define-dictionary some-dictionary
      '(("one" . 1)
        ("one two" . 2)
        ("one two three" . 3)
        ("  wild\nwhite\t\t   space" . 42)))
    (phony-defun some-rule ((v some-dictionary))
      v)
    (phony--export-all)
    (should (= (phony-test--evaluate "one") 1))
    (should (= (phony-test--evaluate "one two") 2))
    (should (= (phony-test--evaluate "one two three") 3))
    (should (= (phony-test--evaluate "wild white space") 42))))

(ert-deftest phony-undefined-rule-in-pattern ()
  "Undefined rules in patterns yield diagnostics."
  (phony-test
    (phony-defun some-rule ("hah" (x undefined-rule))
      x)
    (phony-test-should-have-diagnostics phony--undefined-rule)))

(ert-deftest phony-unreachable-undefined-rule-in-pattern ()
  "Undefined rules in unreachable patterns do not yield diagnostics."
  (phony-test
    (phony-defun some-rule ("hah" (x undefined-rule))
      :interactive nil
      x)
    (phony-test-should-have-diagnostics)))

(ert-deftest phony-undefined-rule-in-alternatives ()
  "Undefined rules in open rule alternatives yield diagnostics."
  (phony-test
    (phony-define-open-rule open-rule
      :alternatives (undefined-rule))
    (phony-defun some-rule ("hah" (x open-rule))
      x)
    (phony-test-should-have-diagnostics phony--undefined-rule)))

(ert-deftest phony-unreachable-undefined-rule-in-alternatives ()
  "Undefined rules in unreachable alternatives do not yield diagnostics."
  (phony-test
    (phony-define-open-rule open-rule
      :alternatives (undefined-rule))
    (phony-defun some-rule ("hah")
      5)
    (phony-test-should-have-diagnostics)))

(ert-deftest phony-multiple-undefined-rule-diagnostics ()
  "References to different undefined rules gets a diagnostic each."
  (phony-test
    (phony-defun some-rule ("hah" (x undefined-rule))
      x)
    (phony-defun some-other-rule ("hah" (x other-undefined-rule))
      x)
    (phony-test-should-have-diagnostics
     (phony--undefined-rule
      :cardinality 2))))

(ert-deftest phony-undefined-rule-diagnostic-deduplication-one-rule ()
  "Multiple references to undefined rule in one rule gets deduplicated."
  (phony-test
    (phony-defun some-rule ("hah" (x undefined-rule) (y undefined-rule))
      (cons x y))
    (phony-test-should-have-diagnostics
     (phony--undefined-rule
      :cardinality 1))))

(ert-deftest phony-undefined-rule-diagnostic-deduplication ()
  "Multiple references to same undefined rule gets deduplicated."
  (ert-skip "Not implemented")
  (phony-test
    (phony-defun some-rule ("hah" (x undefined-rule))
      x)
    (phony-defun some-other-rule ("hah" (x undefined-rule))
      x)
    (phony-test-should-have-diagnostics
     (phony--undefined-rule
      :cardinality 1))))

(ert-deftest phony-open-rule-contribution ()
  "Rule contributions work."
  (phony-test
    (phony-define-open-rule number)
    (phony-defun three "three"
      :contributes-to number
      3)
    (phony-defun five "five"
      :contributes-to number
      5)
    (phony-defun add ("add" (first number) "and" (second number))
      (+ first second))
    (phony--export-all)
    (should (= (phony-test--evaluate "add five and three") 8))
    (should (= (phony-test--evaluate "add five and five") 10))
    (should (= (phony-test--evaluate "add three and three") 6))))

(ert-deftest phony-contribution-to-undefined-rule ()
  "Contribution to undefined rule yields diagnostic."
  (phony-test
    (phony-defun three "three"
      :contributes-to number
      3)
    (phony-defun add ("add" (first three) "and" (second three))
      (+ first second))

    (phony-test-should-have-diagnostics phony--undefined-rule)))

(ert-deftest phony-contribution-to-non-open-rule ()
  "Contribution to non-open rule yields diagnostic."
  (phony-test
    (phony-defun number "five" 5)
    (phony-defun three "three"
      :contributes-to number
      3)
    (phony-defun add ("add" (first number) "and" (second number))
      (+ first second))

    (phony-test-should-have-diagnostics phony--contribution-to-non-open-rule)))

(ert-deftest phony-open-rule-contribution-to-module ()
  "Rule contributions work."
  (phony-test
    (phony-define-module module)
    (phony-define-open-rule number
      :module module)
    (phony-defun three "three"
      :contributes-to number
      3)
    (phony-defun five "five"
      :contributes-to number
      5)
    (phony-defun add ("add" (first number) "and" (second number))
      (+ first second))
    (phony--export-all)
    (should (= (phony-test--evaluate "add five and three") 8))
    (should (= (phony-test--evaluate "add five and five") 10))
    (should (= (phony-test--evaluate "add three and three") 6))))

(ert-deftest phony-open-rule-alternatives ()
  "Given alternatives work."
  (phony-test
    (phony-define-open-rule number
      :alternatives (three))
    (phony-defun three "three"
      3)
    (phony-defun five "five"
      :contributes-to number
      5)
    (phony-defun add ("add" (first number) "and" (second number))
      (+ first second))
    (phony--export-all)
    (should (= (phony-test--evaluate "add five and three") 8))
    (should (= (phony-test--evaluate "add five and five") 10))
    (should (= (phony-test--evaluate "add three and three") 6))))

(ert-deftest phony-interface-uses-provider ()
  "Providers are used in place of interfaces."
  (phony-test
    (phony-define-interface number)
    (phony-defun my-number "three"
      :provides number
      3)
    (phony-defun double ("double" number)
      (* 2 number))
    (phony--export-all)
    (should (= (phony-test--evaluate "double three") 6))))

(ert-deftest phony-interface-honors-mode ()
  "Interfaces honor the mode parameter."
  (phony-test
    (phony-define-interface number
      :mode text-mode)
    (phony-defun my-number "three"
      :provides number
      3)
    (phony-defun double ("double" number)
      (* 2 number))
    (phony--export-all)
    (should-error (phony-test--evaluate "double three"))
    (text-mode)
    (should (= (phony-test--evaluate "double three") 6))))

(ert-deftest phony-nestled-interface-honors-mode ()
  "Nestled interfaces honor the mode parameter."
  (phony-test
    (phony-define-interface number
      :mode (fundamental-mode text-mode))
    (phony-define-interface number-indirection
      :mode (fundamental-mode prog-mode)
      :provides number)
    (phony-defun my-number "three"
      :provides number-indirection
      3)
    (phony-defun double ("double" number)
      (* 2 number))
    (phony--export-all)
    (prog-mode)
    (should-error (phony-test--evaluate "double three"))
    (text-mode)
    (should-error (phony-test--evaluate "double three"))
    (fundamental-mode)
    (should (= (phony-test--evaluate "double three") 6))))

(ert-deftest phony-interface-nestled ()
  "Nestled interfaces resolve."
  (phony-test
   (phony-define-interface number)
   (phony-define-interface real
     :provides number)
   (phony-define-dictionary natural
     :provides real
     '(("elite" . 1337)))
   (phony-defun double ("double" number)
     (* 2 number))
   (phony--export-all)
   (should (= (phony-test--evaluate "double elite") 2674))))

(ert-deftest phony-interface-nestled-without-provider ()
  "Nestled interfaces without a provider yield a diagnostic."
  (phony-test
    (phony-define-interface number)
    (phony-define-interface real
      :provides number)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-test-should-have-diagnostics phony--provider-not-found)))

(ert-deftest phony-interface-cycle-detection ()
  "Cyclic interfaces error."
  (phony-test
    (phony-define-interface number
      :provides number)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-test-should-have-diagnostics phony--interface-cycle)))

(ert-deftest phony-interface-default-cycle-detection ()
  "Cyclic interface defaults error."
  (phony-test
    (phony-define-interface number
      :default number)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-test-should-have-diagnostics phony--interface-cycle)))

(ert-deftest phony-interface-undefined-default ()
  "Undefined defaults error."
  (phony-test
    (phony-define-interface number
      :default some-number)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-test-should-have-diagnostics phony--undefined-interface-default)))

(ert-deftest phony-interface-undefined-default-unreachable ()
  "Undefined defaults do not error when interface is unreachable."
  (phony-test
    (phony-define-interface number
      :default some-number)
    (phony-defun double ("double two")
      (* 2 2))

    (phony-test-should-have-diagnostics)))

(ert-deftest phony-interface-undefined-default-unsued ()
  "Undefined defaults do not error when unused."
  (phony-test
    (phony-define-interface number
      :default some-number)
    (phony-defun three "three"
      :provides number
      3)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-test-should-have-diagnostics)))

(ert-deftest phony-interface-uses-selected-provider ()
  "Only the selected provider is used for interface."
  (phony-test
    (phony-define-module number-module)
    (phony-define-interface number
      :module number-module)
    (phony-define-module three-module)
    (phony-define-module five-module)

    (phony-defun three "three"
      :module three-module
      :provides number
      3)
    (phony-defun five "five"
      :module five-module
      :provides number
      5)
    (phony-defun double ("double" number)
      (* 2 number))

    (phony-provide-from number-module three-module)
    (phony--export-all)
    (should (= (phony-test--evaluate "double three") 6))
    (should-error (phony-test--evaluate "double five"))

    (phony-provide-from number-module five-module)
    (phony--export-all)
    (should-error (phony-test--evaluate "double three"))
    (should (= (phony-test--evaluate "double five") 10))))

(ert-deftest phony-interface-selected-vs-user-provider ()
  "User providers are preferred over module providers."
  (phony-test
   (phony-define-module number-module)
   (phony-define-module some-module)
   (phony-define-interface number
     :module number-module)
   (phony-defun my-number "three"
     :provides number
     3)
   (phony-defun module-number "five"
     :provides number
     :module some-module)
   (phony-defun double ("double" number)
     (* 2 number))

   (phony-provide-from number-module some-module)
   (phony--export-all)
   (should (= (phony-test--evaluate "double three") 6))))

(ert-deftest phony-interface-error-on-multiple-providers ()
  "Interfaces can't resolve on multiple providers."
  (phony-test
   (phony-define-module number-module)
   (phony-define-interface number
     :module number-module)
   (phony-define-module my-numbers)

   (phony-defun three "three"
     :module my-numbers
     :provides number
     3)
   (phony-defun five "five"
     :module my-numbers
     :provides number
     5)
   (phony-defun double ("double" number)
     (* 2 number))

   (phony-provide-from number-module my-numbers)

   (phony-test-should-have-diagnostics phony--ambiguous-interface)))

(ert-deftest phony-interface-error-on-no-selected-provider ()
  "Reachable interfaces must have a selected provider."
  (phony-test
   (phony-define-module number-module)
   (phony-define-interface number
     :module number-module)
   (phony-define-module three-module)
   (phony-define-module five-module)

   (phony-defun three "three"
     :module three-module
     :provides number
     3)
   (phony-defun five "five"
     :module five-module
     :provides number
     5)
   (phony-defun double ("double" number)
     (* 2 number))

   (phony-test-should-have-diagnostics phony--provider-not-found)))

(ert-deftest phony-interface-elide-unused ()
  "Interfaces with more or less than one provider is ok if unreachable."
  (phony-test
   (phony-define-module number-module)
   (phony-define-interface number
     :module number-module)
   (phony-define-module my-numbers)

   (phony-defun three "three"
     :module my-numbers
     :provides number
     3)
   (phony-defun five "five"
     :module my-numbers
     :provides number
     5)
   (phony-defun double ("double" "four")
     (* 2 4))

   (phony--export-all)
   (should (= (phony-test--evaluate "double four") 8))

   (phony-provide-from number-module my-numbers)
   (phony--export-all)
   (should (= (phony-test--evaluate "double four") 8))))

(ert-deftest phony-interface-multiple-consumptions ()
  "Interfaces may be consumed multiple times."
  (phony-test
   (phony-define-interface number)

   (phony-defun three "three"
     :provides number
     3)
   (phony-defun sum ("add" (x number) "and" (y number))
     (+ x y))

   (phony--export-all)
   (should (= (phony-test--evaluate "add three and three") 6))))

(ert-deftest phony-interface-default-provider ()
  "Interface default providers are picked by default."
  (phony-test
   (phony-define-module interface-module)
   (phony-define-module provider-module)
   (phony-define-interface number
     :default three
     :module interface-module)

   (phony-defun three "three"
     :provides number
     :module provider-module
     3)
   (phony-defun five "five"
     :provides number
     :module provider-module
     5)

   (phony-defun double ("double" number)
     (* 2 number))

   (phony--export-all)
   (should (= (phony-test--evaluate "double three") 6))
   (should-error (phony-test--evaluate "double five"))))

(ert-deftest phony-interface-default-provider-vs-selection ()
  "Interface default providers are lower priority than user selections."
  (phony-test
   (phony-define-module interface-module)
   (phony-define-module provider-module)
   (phony-define-interface number
     :default three
     :module interface-module)

   (phony-defun three "three"
     :provides number
     :module interface-module
     3)
   (phony-defun five "five"
     :provides number
     :module provider-module
     5)

   (phony-defun sum ("double" number)
     (* 2 number))

   (phony-provide-from interface-module provider-module)
   (phony--export-all)
   (should (= (phony-test--evaluate "double five") 10))
   (should-error (phony-test--evaluate "double three"))))

(ert-deftest phony-interface-default-provider-vs-user-provider ()
  "Interface default providers are lower priority than user providers."
  (phony-test
    (phony-define-module interface-module)
    (phony-define-interface number
      :default three
      :module interface-module)

    (phony-defun three "three"
      :provides number
      :module interface-module
      3)
    (phony-defun five "five"
      :provides number
      5)

    (phony-defun sum ("double" number)
      (* 2 number))

    (phony--export-all)
    (should (= (phony-test--evaluate "double five") 10))
    (should-error (phony-test--evaluate "double three"))))

(ert-deftest phony-cyclic-dependency-diagnostic ()
  "Cyclic dependencies generate diagnostics."
  (phony-test
    (phony-defun some-word ((word another-word))
      word)
    (phony-defun another-word ((word some-word))
      word)
    (phony-test-should-have-diagnostics phony--dependency-cycle)))

(ert-deftest phony-builtin-word ()
  "Word builtins parse."
  ;; TODO: Check against phony-stdlib-word instead
  (phony-test
    (phony-defun some-word ((word phony--builtin-word))
      word)
    (phony--export-all)
    (should (equal (phony-test--evaluate "cwambabala")
                   "cwambabala"))))

(ert-deftest phony-builtin-phrase ()
  "Phrase builtins parse."
  ;; TODO: Check against phony-stdlib-phrase instead.
  (phony-test
    (phony-defun some-phrase ((phrase phony--builtin-phrase))
      phrase)
    (phony--export-all)
    (should (equal (phony-test--evaluate "abra ha da bruh")
                   "abra ha da bruh"))))

(ert-deftest phony-mode-deactivation ()
  "Rules can be enabled with according to mode."
  (phony-test
    (phony-defun show-phrase ((phrase phony--builtin-phrase))
      :mode text-mode
      phrase)
    (phony--export-all)
    (should-error (phony-test--evaluate "abra ha da bruh"))
    (with-temp-buffer
      (text-mode)
      (should (equal (phony-test--evaluate "abra ha da bruh")
                     "abra ha da bruh")))))

(ert-deftest phony-disabled-rules-no-contribute-externally ()
  "Disabled rules do not contribute to open rules outside module."
  (phony-test
   (phony-define-module x)
   (phony-defun x "x"
     :module x
     :contributes-to z
     5)
   (phony-define-open-rule z)
   (phony-defun y ("y" z)
     (+ z 3))
   (phony-enable-module 'x)
   (phony--export-all)
   (should (equal (phony-test--evaluate "y x") 8))
   (phony-disable-module 'x)
   (phony--export-all)
   (should-error (phony-test--evaluate "y x"))))

(ert-deftest phony-disabled-rules-contribute-internally ()
  "Disabled rules do contribute to open rules inside module."
  (phony-test
   (phony-define-module x)
   (phony-defun x "x"
     :module x
     :contributes-to z
     5)
   (phony-define-open-rule z
     :module x)
   (phony-defun y ("y" z)
     (+ z 3))
   (phony-enable-module 'x)
   (phony--export-all)
   (should (equal (phony-test--evaluate "y x") 8))
   (phony-disable-module 'x)
   (phony--export-all)
   (should (equal (phony-test--evaluate "y x") 8))))

(ert-deftest phony-disabled-rules-may-be-used-explicitly ()
  "Disabled rules can still be used explicitly."
  (phony-test
    (phony-define-module x)
    (phony-defun x "x"
      :module x
      5)
    (phony-defun y ("y" x)
      (+ x 3))
    (phony-disable-module 'x)
    (phony--export-all)
    (should (equal (phony-test--evaluate "y x") 8))))

(ert-deftest phony-disabled-rules-not-interactive ()
  "Disabled rules are not interactive."
  (phony-test
   (phony-define-module x)
   (phony-defun x "x"
     :interactive t
     :module x
     5)
   (phony-disable-module 'x)
   (phony--export-all)
   (should-error (phony-test--evaluate "x"))
   (phony-enable-module 'x)
   (phony--export-all)
   (should (equal (phony-test--evaluate "x") 5))))

(ert-deftest phony-conditional-interactivity ()
  "Procedure rules can be interactive conditional on active modes."
  (phony-test
   (phony-defun almost-always "always"
     :interactive t
     t)
   (phony-defun text "text"
     :interactive text-mode
     t)
   (phony--export-all)
   (should-error (phony-test--evaluate "text"))
   (should (phony-test--evaluate "always"))
   (text-mode)
   (phony-interactive-mode -1)
   (should (phony-test--evaluate "text"))
   (should-error (phony-test--evaluate "always"))))

(ert-deftest phony-conditional-interactivity-multiple-modes ()
  "Procedure rules can be interactive conditional on active modes."
  (phony-test
   (phony-defun t-and-text "test"
     :interactive (text-mode t)
     t)
   (phony--export-all)
   (should (phony-test--evaluate "test"))
   (phony-interactive-mode -1)
   (should-error (phony-test--evaluate "test"))
   (text-mode)
   (should (phony-test--evaluate "test"))))

(ert-deftest phony-anchors ()
  "Anchors limit parses correctly."
  (phony-test
   (phony-defun x "x"
     :anchor-beginning t
     t)
   (phony-defun y "y"
     :anchor-end t
     t)
   (phony-defun z "z"
     :anchor-end t
     :anchor-beginning t
     t)
   (phony-defun w "w"
     t)
   (phony--export-all)
   (should (phony-test--evaluate "x y"))
   (should (phony-test--evaluate "x w w w y"))
   (should (phony-test--evaluate "z"))

   (should-error (phony-test--evaluate "y w"))
   (should-error (phony-test--evaluate "w x"))
   (should-error (phony-test--evaluate "z w"))
   (should-error (phony-test--evaluate "w z"))))

(ert-deftest phony-parser-literal-normalizer ()
  "`phony-experimental-set-parser-literal-normalizer' works as advertised."
  (phony-test
    (phony-experimental-set-parser-literal-normalizer #'length)
    (phony-defun x ("1234" (? "12") "123")
      42)
    (phony--export-all)
    (should (phony-test--evaluate "abcd abc"))
    (should (phony-test--evaluate "abcd ab abc"))

    (should-error (phony-test--evaluate "abc abcd"))
    (should-error (phony-test--evaluate "abcd a abc"))))

(ert-deftest phony-parser-literal-normalizer-dictionary ()
  "`phony-experimental-set-parser-literal-normalizer' for dictionaries."
  (phony-test
    (phony-experimental-set-parser-literal-normalizer #'downcase)
    (phony-define-dictionary four
      '(("AbCd" . 4)))

    (phony-define-dictionary three
      '(("aBc" . 3)))
    (phony-defun x ((_four four) (? "aB") (_three three))
      42)
    (phony--export-all)
    (should (phony-test--evaluate "aBCd Abc"))
    (should (phony-test--evaluate "abcd AB abc"))

    (should-error (phony-test--evaluate "ABc abCd"))
    (should-error (phony-test--evaluate "aBCd A aBC"))))

(ert-deftest phony-parser-literal-normalizer-update ()
  "Using `phony-experimental-set-parser-literal-normalizer' updates parser."
  (phony-test
    (phony-define-dictionary four
      '(("1234" . 4)))

    (phony-define-dictionary three
      '(("123" . 3)))
    (phony-defun x ((_four four) (? "12") (_three three))
      42)
    (phony--export-all)

    (should-error (phony-test--evaluate "abcd abc"))
    (should-error (phony-test--evaluate "abcd ab abc"))

    (phony-experimental-set-parser-literal-normalizer #'length)

    (should (phony-test--evaluate "abcd abc"))
    (should (phony-test--evaluate "abcd ab abc"))

    (should-error (phony-test--evaluate "abc abcd"))
    (should-error (phony-test--evaluate "abcd a abc"))))

(ert-deftest phony-talon-export ()
  "The talon exporter exports with correct syntax."
  (unless (executable-find "python")
    (let ((message "Python is not installed in the environment"))
      (if noninteractive
          (error "%s" message)
        (ert-skip message))))
  (phony-test
    (let* ((directory (make-temp-file "phony-talon-test" t))
           (phony-output-directory directory))
      (unwind-protect
          (progn
            (phony-define-module some-module)
            (phony-enable-module 'some-module)
            (phony-define-open-rule number)
            (phony-defun three "three"
              :contributes-to number
              :module some-module
              3)
            (phony-define-interface additional-number
              :contributes-to number)
            (phony-defun four "four"
              :provides additional-number)
            (phony-defun five "five"
              :contributes-to number
              3)
            (phony-define-dictionary more-numbers
              :contributes-to number
              '(("pi" . 3.14) ("elite" . 1337)))
            (phony-defun yet-more-numbers ((x (| "i" "neggy")))
              :contributes-to number
              (pcase x ("i" (sqrt -1)) ("neggy" -1)))
            (phony-defun double ("double" number)
              (* 2 number))
            (phony-defun insert-word ("insert" (word phony--builtin-word))
              (insert word))
            (phony-defun insert-phrase ("insert" (phrase phony--builtin-phrase))
              (insert phrase))
            (phony--export-all)
            (phony-talon--generate-configuration phony--exported-grammar)
            (with-temp-buffer
              (unless (zerop (call-process "python" nil t nil "-m" "py_compile"
                                           (phony-talon--output-path "rules.py")
                                           (phony-talon--output-path "evaluate_elisp.py")
                                           (phony-talon--output-path "read_dictionaries.py")))
                (error "Syntax error in python: %s" (buffer-string)))))
        (delete-directory directory t)))))

(ert-deftest phony-stdlib-number-parsing ()
  "Numbers parse correctly."
  ;; TODO: Test against utterances instead of number sequences
  (should (equal (phony-stdlib--parse-number '(100 5 1000)) 105000))
  (should (equal (phony-stdlib--parse-number '(1 1000000 5 100 1 1000)) 1501000))
  (should (equal (phony-stdlib--parse-number '(1 1000000 5 100 1 1000 1 100 6)) 1501106))
  (should (equal (phony-stdlib--parse-number '(1 2 3)) 123))
  (should (equal (phony-stdlib--parse-number '(1 23)) 123))
  (should (equal (phony-stdlib--parse-number '(10 4)) 104))
  (should (equal (phony-stdlib--parse-number '(10 60 6)) 1066))
  (should (equal (phony-stdlib--parse-number '(19 0 6)) 1906))
  (should (equal (phony-stdlib--parse-number '(20 0 1)) 2001))
  (should (equal (phony-stdlib--parse-number '(20 20)) 2020))
  (should (equal (phony-stdlib--parse-number '(1 1000 1)) 1001))
  (should (equal (phony-stdlib--parse-number '(1 1000 10)) 1010))
  (should (equal (phony-stdlib--parse-number '(1 100 20 3 1000 4 100 50 6)) 123456))
  (should (equal (phony-stdlib--parse-number '(1 20 3 1000 4 50 6)) 123456)))

;;;; Engines

(defvar phony-test--engine-calls nil
  "Calls the test engine received, newest first.")

(defvar phony-test--engine-diagnostics nil
  "Diagnostics the test engine reports.")

(phony-register-engine 'phony-test-engine)

(cl-defmethod phony-engine-export ((_engine (eql phony-test-engine)) grammar)
  (push (list 'export (phony-grammar-rule-names grammar)) phony-test--engine-calls))

(cl-defmethod phony-engine-write ((_engine (eql phony-test-engine)) grammar path)
  (with-temp-file path
    (prin1 (mapcar (lambda (name)
                     (list name (phony-rule-type name grammar)
                           (phony-rule-interactive-modes name grammar)))
                   (phony-grammar-rule-names grammar))
           (current-buffer))))

(cl-defmethod phony-engine-update-dictionaries ((_engine (eql phony-test-engine)) _grammar dictionaries)
  (push (list 'dictionaries (sort (mapcar #'phony--rule-name dictionaries) #'string<))
        phony-test--engine-calls))

(cl-defmethod phony-engine-sync-active-rules ((_engine (eql phony-test-engine)) _grammar rules)
  (push (list 'active (mapcar #'phony--rule-name rules)) phony-test--engine-calls))

(cl-defmethod phony-engine-diagnostics ((_engine (eql phony-test-engine)) _grammar)
  phony-test--engine-diagnostics)

(defmacro phony-test-with-engine-exports (&rest body)
  "Evaluate BODY as `phony-test' does, with dictionaries sent to the engine."
  (declare (indent 0))
  `(phony-test
     (let ((phony--dictionary-export-function #'phony--engine-export-dictionaries)
           (phony--sent-dictionary-generations (make-hash-table :test 'eq))
           (phony--synced-active-rules 'unsynced))
       ,@body)))

(defmacro phony-test-with-engine (&rest body)
  "Evaluate BODY as `phony-test' does, with the test engine and `phony-mode'."
  (declare (indent 0))
  `(phony-test-with-engine-exports
     (let ((phony-recognition-engine 'phony-test-engine)
           (phony-test--engine-calls nil)
           (phony-test--engine-diagnostics nil))
       (phony-mode 1)
       ,@body)))

(ert-deftest phony-engine-receives-export-and-dictionaries ()
  "A registered engine gets the grammar and then the changed dictionaries."
  (phony-test-with-engine
    (phony-define-dictionary color '(("red" . red)))
    (phony-define-dictionary unused '(("x" . x)))
    (phony-defun paint ("paint" color) (ignore color))
    (should (equal (seq-take phony-test--engine-calls 2)
                   '((dictionaries (color))
                     (export (color unused paint)))))
    (setq phony-test--engine-calls nil)
    (phony-dictionary-put "blue" 'color 'blue)
    (phony-dictionary-put "y" 'unused 'y)
    (should (equal phony-test--engine-calls '((dictionaries (color)))))))

(ert-deftest phony-engine-hears-of-no-dictionaries ()
  "After an export the engine hears about dictionaries even if there are none."
  (phony-test-with-engine
    (phony-defun a "a" t)
    (should (equal (car phony-test--engine-calls) '(dictionaries nil)))))

(ert-deftest phony-engine-unknown-warns-once-per-export ()
  "An unknown engine is reported by the export, not by every sync."
  (phony-test-with-engine
    (let ((phony-recognition-engine 'phony-test-no-such-engine)
          (warnings 0))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (phony-define-dictionary color '(("red" . red)))
        (phony-defun paint ("paint" color) (ignore color))
        (setq warnings 0)
        (phony--export-all)
        (phony--sync-state)
        (phony-dictionary-put "blue" 'color 'blue))
      (should (= warnings 1)))))

(ert-deftest phony-obsolete-export-function-still-writes-files ()
  "With `phony-export-function' and no engine, dictionaries and active rules are written."
  (phony-test-with-engine-exports
    (let* ((phony-output-directory (make-temp-file "phony-output" t))
           (phony-export-function #'ignore)
           (phony-recognition-engine nil))
      (unwind-protect
          (with-suppressed-warnings ((obsolete phony-export-function))
            (setq phony-export-function #'always)
            (phony-mode 1)
            (phony-define-dictionary color '(("red" . red)))
            (phony-defun paint ("paint" color) :mode text-mode (ignore color))
            (with-temp-buffer
              (text-mode)
              (phony--sync-state))
            (should (file-exists-p (phony--output-directory "dictionaries.json")))
            (should (member "phony_paint"
                            (with-temp-buffer
                              (insert-file-contents (phony--output-directory "active-rules"))
                              (split-string (buffer-string))))))
        (phony-mode -1)
        (delete-directory phony-output-directory t)))))

(ert-deftest phony-engine-active-rules-sync-on-change ()
  "The engine hears about active rules only when they change."
  (phony-test-with-engine
    (phony-defun in-text "in text" :mode text-mode t)
    (with-temp-buffer
      (phony--sync-state)
      (phony--sync-state)
      (text-mode)
      (phony--sync-state)
      (phony--sync-state))
    (let ((syncs (seq-keep (lambda (call) (and (eq (car call) 'active) (cadr call)))
                           (reverse phony-test--engine-calls))))
      (should (= (length syncs) 2))
      (should-not (memq 'in-text (car syncs)))
      (should (memq 'in-text (cadr syncs))))))

(ert-deftest phony-engine-diagnostics-block-only-on-error ()
  "Engine warnings are shown; engine errors stop the export."
  (phony-test-with-engine
    (setq phony-test--engine-diagnostics
          (list (phony-make-diagnostic "careful" 'warning)))
    (phony-defun a "a" t)
    (should (assq 'export phony-test--engine-calls))
    (setq phony-test--engine-calls nil
          phony-test--engine-diagnostics
          (list (phony-make-diagnostic "unsupported")))
    (phony-defun b "b" t)
    (should-not (assq 'export phony-test--engine-calls))))

(ert-deftest phony-export-to-writes-without-phony-mode ()
  "`phony-export-to' writes the grammar in definition order without timers."
  (phony-test
    (let ((file (make-temp-file "phony-export"))
          (timers (length timer-idle-list)))
      (unwind-protect
          (progn
            (phony-define-dictionary color '(("red" . red)))
            (phony-defun paint ("paint" color) (ignore color))
            (phony-defun part "part" :interactive nil t)
            (phony-export-to 'phony-test-engine file)
            (should (equal (with-temp-buffer
                             (insert-file-contents file)
                             (read (current-buffer)))
                           '((color dictionary nil)
                             (paint procedure (phony-interactive-mode))
                             (part procedure nil))))
            (should (= timers (length timer-idle-list)))
            (should-not phony-mode))
        (delete-file file)))))

(ert-deftest phony-export-to-refuses-no-engine ()
  "`phony-export-to' needs an engine."
  (phony-test
    (phony-defun a "a" t)
    (should-error (phony-export-to nil (make-temp-name "phony-export")))))

(ert-deftest phony-rules-keep-definition-order-after-removal ()
  "A rule defined after one was removed comes last."
  (phony-test
    (phony-defun a "a" t)
    (phony-defun b "b" t)
    (phony-remove-rule 'a)
    (phony-defun c "c" t)
    (should (equal (phony-grammar-rule-names (phony--finalize-grammar)) '(b c)))))

(ert-deftest phony-export-to-refuses-errors ()
  "`phony-export-to' signals on grammar errors and writes nothing."
  (phony-test
    (let ((file (make-temp-file "phony-export")))
      (unwind-protect
          (progn
            (phony-defun broken ("x" undefined-rule) (ignore undefined-rule))
            (should-error (phony-export-to 'phony-test-engine file)
                          :type 'phony--grammar-error)
            (should (zerop (file-attribute-size (file-attributes file)))))
        (delete-file file)))))

(ert-deftest phony-rule-properties ()
  "Rules keep their properties, readable by name and from an AST."
  (phony-test
    (phony-define-dictionary color :properties (:kind slot) '(("red" . red)))
    (phony-defun paint ("paint" color) :properties (:kind action :undo t) (ignore color))
    (should (eq (phony-rule-property 'color :kind) 'slot))
    (should (eq (phony-rule-property 'paint :kind) 'action))
    (should (phony-rule-property 'paint :undo))
    (phony--export-all)
    (let* ((ast (car (car (phony-parse "paint red"))))
           (rule (phony-ast-rule ast)))
      (should (eq rule 'paint))
      (should (eq (phony-rule-property rule :kind) 'action))
      (should-not (phony-ast-rule ast (phony--make-grammar))))
    (should-error (eval '(phony-defun bad "bad" :properties (:odd) t) t))))

(ert-deftest phony-parse-ties-by-definition-order ()
  "Parses of equal cost come in the order their rules were defined."
  (phony-test
    (phony-defun second-defined-later ("go" phony--builtin-word)
      (ignore phony--builtin-word) 'b)
    (phony-defun first-defined ("go" phony--builtin-word)
      (ignore phony--builtin-word) 'a)
    (phony-defun exact "go home" 'exact)
    (phony--export-all)
    (should (equal (mapcar (lambda (parse) (phony-ast-rule (car parse)))
                           (phony-parse "go home"))
                   '(exact second-defined-later first-defined)))
    (should (equal (mapcar #'cdr (phony-parse-with-costs "go home")) '(0 1 1)))))

(ert-deftest phony-spoken-forms-rename-literals ()
  "`phony-spoken-forms' changes how a literal is said, not its value."
  (phony-test
    (phony-defun greet ((word "hello") "world") word)
    (phony--export-all)
    (should (equal (phony-test--evaluate "hello world") "hello"))
    (let ((phony-spoken-forms '(("hello" . "hi there"))))
      (should (equal (phony-test--evaluate "hi there world") "hello"))
      (should-error (phony-test--evaluate "hello world"))
      (setf (alist-get "hello" phony-spoken-forms nil nil #'equal) "hey")
      (should (equal (phony-test--evaluate "hey world") "hello")))
    (should (equal (phony-test--evaluate "hello world") "hello"))))

(ert-deftest phony-spoken-forms-customized-exports ()
  "Customizing `phony-spoken-forms' exports the grammar again."
  (phony-test
    (let* ((exported nil)
           (phony-export-function (lambda (grammar) (push grammar exported)))
           (phony-spoken-forms nil))
      (phony-defun greet "hello" t)
      (phony-mode 1)
      (setq exported nil)
      (customize-set-variable 'phony-spoken-forms '(("hello" . "hi")))
      (should exported))))

(ert-deftest phony-no-parse-function ()
  "`phony-evaluate-as-event' hands utterances without a parse to the hook."
  (phony-test
    (phony-defun hello "hello" t)
    (phony--export-all)
    (let* ((heard nil)
           (phony-no-parse-function (lambda (utterance) (setq heard utterance))))
      (phony-evaluate-as-event "goodbye")
      (should (equal heard "goodbye")))
    (should-error (phony-evaluate-as-event "goodbye") :type 'user-error)))

(ert-deftest phony-engine-model ()
  "The public model describes rules without internal structures."
  (phony-test
    (phony-define-module sealed)
    (phony-define-dictionary color :properties (:kind slot) '(("red" . red) ("navy blue" . navy)))
    (phony-define-open-rule thing :alternatives (paint))
    (phony-defun paint ("paint" (c color) (? "now")) :interactive (text-mode) (ignore c))
    (phony-defun hidden "hidden" :module sealed t)
    (let ((grammar (phony--finalize-grammar)))
      (should (equal (phony-grammar-rule-names grammar)
                     '(color thing paint hidden)))
      (should (equal (phony-grammar-modules grammar) '((sealed))))
      (should (eq (phony-rule-type 'thing grammar) 'open))
      (should (equal (phony-rule-alternatives 'thing grammar) '(paint)))
      (should (equal (phony-rule-pattern 'paint grammar) '(seq "paint" (c color) (\? "now"))))
      (should (equal (phony-rule-interactive-modes 'paint grammar) '(text-mode)))
      (should-not (phony-rule-interactive-modes 'hidden grammar))
      (should-not (phony-rule-interactive-p 'paint grammar))
      (with-temp-buffer
        (text-mode)
        (should (phony-rule-interactive-p 'paint grammar)))
      (should (equal (phony-rule-references 'paint grammar) '(color)))
      (should (equal (phony-rule-properties 'color grammar) '(:kind slot)))
      (should (equal (phony-dictionary-entries 'color grammar)
                     '(("red" . red) ("navy blue" . navy))))
      (should (phony-rule-reachable-p 'color grammar))
      (should-not (phony-rule-reachable-p 'hidden grammar)))))

(ert-deftest phony-current-grammar-without-phony-mode ()
  "The current grammar parses definitions and dictionary updates, no export needed."
  (phony-test
    (phony-define-module tools)
    (phony-define-dictionary color '(("red" . red)))
    (phony-defun paint ("paint" color) :interactive t :module tools color)
    (should-not (phony-parse "paint red" (phony-current-grammar)))
    (let ((grammar (phony-current-grammar '(tools))))
      (should (equal (phony-evaluate-ast (car (car (phony-parse "paint red" grammar))) grammar)
                     'red))
      (phony-dictionary-put "blue" 'color 'blue)
      (should (phony-parse "paint blue" grammar)))
    (should-error (phony-current-grammar '(no-such-module)))
    (phony-defun wipe "wipe" :interactive t :module tools 'wiped)
    (should (phony-parse "wipe" (phony-current-grammar '(tools))))))

(ert-deftest phony-parse-cache-follows-modes-and-dictionaries ()
  "Parses cached across utterances see mode and dictionary changes."
  (phony-test
    (phony-define-dictionary color '(("red" . red)))
    (phony-defun in-text "in text" :mode text-mode 'in-text)
    (phony-defun paint ("paint" (c color)) c)
    (phony--export-all)
    (should (eq (phony-test--evaluate "paint red") 'red))
    (should-error (phony-test--evaluate "in text"))
    (with-temp-buffer
      (text-mode)
      (should (eq (phony-test--evaluate "in text") 'in-text)))
    (should-error (phony-test--evaluate "in text"))
    (should-error (phony-test--evaluate "paint blue"))
    (phony-dictionary-put "blue" 'color 'blue)
    (should (eq (phony-test--evaluate "paint blue") 'blue))))

(ert-deftest phony-parse-shared-rule-in-many-alternatives ()
  "A rule used by many alternatives still parses in each of them."
  (phony-test
    (phony-define-dictionary color '(("red" . red) ("blue" . blue)))
    (phony-defun a ("alpha" (c color)) (list 'a c))
    (phony-defun b ("bravo" (c color)) (list 'b c))
    (phony-defun c ("charlie" (c color)) (list 'c c))
    (phony-defun d ("delta" (c color)) (list 'd c))
    (phony-defun e ("echo" (c color)) (list 'e c))
    (phony--export-all)
    (should (equal (phony-evaluate "alpha red echo blue delta red")
                   '((a red) (e blue) (d red))))))

(ert-deftest phony-parse-cache-follows-redefined-normalizer ()
  "Redefining the normalizer function takes effect on the next parse."
  (phony-test
    (defalias 'phony-test--normalizer #'identity)
    (phony-experimental-set-parser-literal-normalizer 'phony-test--normalizer)
    (phony-define-dictionary color '(("Red" . red)))
    (phony-defun a "Alpha" 'a)
    (phony-defun paint ("paint" (c color)) c)
    (phony--export-all)
    (should-error (phony-test--evaluate "alpha"))
    (should-error (phony-test--evaluate "paint red"))
    (defalias 'phony-test--normalizer #'downcase)
    (should (eq (phony-test--evaluate "alpha") 'a))
    (should (eq (phony-test--evaluate "paint red") 'red))))

(ert-deftest phony-parse-follows-active-modes ()
  "Parsing the same utterance again sees modes turned on since."
  (phony-test
    (defvar phony-test-extra-mode nil)
    (phony-defun extra "extra" :interactive t :mode phony-test-extra-mode 'extra)
    (let ((grammar (phony-current-grammar)))
      (should-not (phony-parse "extra" grammar))
      (let ((global-minor-modes (cons 'phony-test-extra-mode global-minor-modes)))
        (should (phony-parse "extra" grammar)))
      (should-not (phony-parse "extra" grammar)))))

(ert-deftest phony-parse-normalize-function ()
  "`phony-parse-normalize-function' lets other spellings match."
  (phony-test
    (phony-define-dictionary friend '(("Bob" . "B")))
    (phony-defun greet ("Greet" friend) friend)
    (phony--export-all)
    (should-error (phony-test--evaluate "greet bob"))
    (let ((phony-parse-normalize-function #'downcase))
      (should (equal (phony-test--evaluate "greet bob") "B")))))

(ert-deftest phony-parse-follows-function ()
  "Only the commands the follows function allows chain."
  (phony-test
    (phony-defun word-a "a" :interactive t 'a)
    (phony-defun word-b "b" :interactive t 'b)
    (phony-defun sep "then" :interactive t 'sep)
    (let ((grammar (phony-current-grammar))
          (rules (lambda (parse) (mapcar (lambda (ast) (phony-ast-rule ast (phony-current-grammar))) parse))))
      (should (equal (mapcar rules (phony-parse "a b" grammar)) '((word-a word-b))))
      (let ((phony-parse-follows-function
             (lambda (previous next)
               (pcase previous
                 ('sep (memq next '(word-a word-b)))
                 ('nil (not (eq next 'sep)))
                 (_ (memq next '(sep nil)))))))
        (should-not (phony-parse "a b" grammar))
        (should-not (phony-parse "then a" grammar))
        (should-not (phony-parse "a then" grammar))
        (should (equal (mapcar rules (phony-parse "a then b" grammar))
                       '((word-a sep word-b))))))))

(ert-deftest phony-parse-follows-function-allows-end-anchors ()
  "A command that may not end the utterance may precede an end-anchored one."
  (phony-test
    (phony-defun word-a "a" :interactive t 'a)
    (phony-defun stop "stop" :interactive t :anchor-end t 'stop)
    (let ((grammar (phony-current-grammar))
          (phony-parse-follows-function
           (lambda (previous next) (or (not (eq previous 'word-a)) next))))
      (should-not (phony-parse "a" grammar))
      (should (equal (mapcar (lambda (ast) (phony-ast-rule ast grammar))
                             (car (phony-parse "a stop" grammar)))
                     '(word-a stop))))))

(ert-deftest phony-evaluate-ast-keeps-exports ()
  "An export while evaluating an AST is the grammar parsed against after."
  (phony-test
    (phony-define-module extra)
    (phony-defun enable "enable extra" :interactive t (phony-enable-module 'extra))
    (phony-defun extra-command "extra" :interactive t :module extra 'extra)
    (phony-mode 1)
    (should-not (phony-parse "extra"))
    (phony-evaluate-ast (car (car (phony-parse "enable extra"))) phony--exported-grammar)
    (should (phony-parse "extra"))))

;;; test.el ends here
