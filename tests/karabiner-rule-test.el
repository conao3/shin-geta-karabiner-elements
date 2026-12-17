;;; karabiner-rule-test.el --- Test Karabiner-Elements rule generation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;;; Commentary:

;; Test rule table traversal, generated JSON, and documentation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'checkdoc)
(require 'karabiner-rule)

(defun karabiner-rule-test--read-file (file)
  "Return the UTF-8 contents of FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-string)))

(defun karabiner-rule-test--checkdoc-errors (file)
  "Return Checkdoc diagnostics for FILE."
  (let ((checkdoc-diagnostic-buffer " *karabiner-rule-checkdoc*"))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents file)
            (setq buffer-file-name (expand-file-name file))
            (emacs-lisp-mode)
            (checkdoc-current-buffer t))
          (with-current-buffer checkdoc-diagnostic-buffer
            (cl-remove-if-not
             (lambda (line) (string-match-p ":[0-9]+: " line))
             (split-string (buffer-string) "\n"))))
      (when-let* ((buffer (get-buffer checkdoc-diagnostic-buffer)))
        (kill-buffer buffer)))))

(ert-deftest karabiner-rule-test-checkdoc ()
  "Check documentation for the generator and its tests."
  (dolist (file '("karabiner-rule.el" "tests/karabiner-rule-test.el"))
    (ert-info ((format "Checkdoc: %s" file))
      (should-not (karabiner-rule-test--checkdoc-errors file)))))

(ert-deftest karabiner-rule-test-table-order ()
  "Preserve rule order, prefixes, and empty slots."
  (should (equal
           (karabiner-rule-make-rule-from-table
            '(q w nil) '(k ("a" nil "ignored") ((d (nil "u" "ignored")))))
           '(("kq" . "a") ("kdw" . "u"))))
  (should (equal (karabiner-rule-make-rule-from-table
                  '(q) '(k ("a")) "z")
                 '(("zkq" . "a")))))

(ert-deftest karabiner-rule-test-table-size-mismatch ()
  "Reject a rule table whose size does not match the layout."
  (should-error (karabiner-rule-make-rule-from-table '(q w) '(k ("a")))))

(ert-deftest karabiner-rule-test-golden-shingeta ()
  "Compare generated Shin-Geta JSON with the checked-in layout."
  (should (equal (with-output-to-string
                   (karabiner-rule-print-json shingeta-1 us))
                 (karabiner-rule-test--read-file
                  "json/shingeta-layout-1.json"))))

(ert-deftest karabiner-rule-test-golden-coshigeta ()
  "Compare generated Coshigeta JSON with the checked-in layout."
  (should (equal (with-output-to-string
                   (karabiner-rule-print-json coshigeta-1 us))
                 (karabiner-rule-test--read-file
                  "json/coshigeta-layout-1.json"))))

(provide 'karabiner-rule-test)
;;; karabiner-rule-test.el ends here
