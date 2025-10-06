;;; run-tests.el --- Test runner for quickmarks -*- lexical-binding: t -*-

;;; Commentary:
;; Test runner for quickmarks package

;;; Code:

(require 'ert)

;; Add the parent directory to load path so we can require quickmarks
(add-to-list 'load-path (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name)))))

;; Load the test files
(load (expand-file-name "test-quickmarks.el" (file-name-directory (or load-file-name buffer-file-name))))

;;; run-tests.el ends here