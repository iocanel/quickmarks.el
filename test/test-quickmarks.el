;;; test-quickmarks.el --- Tests for quickmarks -*- lexical-binding: t -*-

;;; Commentary:
;; Tests for the quickmarks package

;;; Code:

(require 'ert)
(require 'quickmarks)

;;; Test Setup

(defvar quickmarks-test-data-dir
  (expand-file-name "data" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory containing test data files.")

(defvar quickmarks-test-entries
  '(("GitHub" "https://github.com" "github-logo.png" "github-avatar.png")
    ("Stack Overflow" "https://stackoverflow.com" nil nil)
    ("Emacs Wiki" "https://www.emacswiki.org" nil nil))
  "Test quickmark entries.")

;;; Helper Functions

(defun quickmarks-test-create-temp-org-file (content)
  "Create a temporary org file with CONTENT and return its path."
  (let ((temp-file (make-temp-file "quickmarks-test" nil ".org")))
    (with-temp-file temp-file
      (insert content))
    temp-file))

(defun quickmarks-test-create-temp-md-file (content)
  "Create a temporary markdown file with CONTENT and return its path."
  (let ((temp-file (make-temp-file "quickmarks-test" nil ".md")))
    (with-temp-file temp-file
      (insert content))
    temp-file))

;;; Tests for Core Functions

(ert-deftest quickmarks-test-entry-by-name ()
  "Test finding quickmark entries by name."
  (let ((quickmarks-all-entries-result quickmarks-test-entries))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result)))
      (should (equal (quickmarks-entry-by-name "GitHub") 
                     '("GitHub" "https://github.com" "github-logo.png" "github-avatar.png")))
      (should (equal (quickmarks-entry-by-name "Stack") 
                     '("Stack Overflow" "https://stackoverflow.com" nil nil)))
      (should (null (quickmarks-entry-by-name "NonExistent"))))))

(ert-deftest quickmarks-test-url-by-name ()
  "Test getting URL by quickmark name."
  (let ((quickmarks-all-entries-result quickmarks-test-entries))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result)))
      (should (string= (quickmarks-url-by-name "GitHub") "https://github.com"))
      (should (string= (quickmarks-url-by-name "Stack Overflow") "https://stackoverflow.com"))
      (should (null (quickmarks-url-by-name "NonExistent"))))))

(ert-deftest quickmarks-test-logo-by-name ()
  "Test getting logo by quickmark name."
  (let ((quickmarks-all-entries-result quickmarks-test-entries))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result)))
      (should (string= (quickmarks-logo-by-name "GitHub") "github-logo.png"))
      (should (null (quickmarks-logo-by-name "Stack Overflow")))
      (should (null (quickmarks-logo-by-name "NonExistent"))))))

(ert-deftest quickmarks-test-avatar-by-name ()
  "Test getting avatar by quickmark name."
  (let ((quickmarks-all-entries-result quickmarks-test-entries))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result)))
      (should (string= (quickmarks-avatar-by-name "GitHub") "github-avatar.png"))
      (should (null (quickmarks-avatar-by-name "Stack Overflow")))
      (should (null (quickmarks-avatar-by-name "NonExistent"))))))

;;; Tests for Link Conversion

(ert-deftest quickmarks-test-link-to-qm ()
  "Test converting org links to quickmark entries."
  (let ((link '(link (:type "https" :path "//example.com") "Example Site")))
    (should (equal (quickmarks--link-to-qm link) 
                   '("Example Site" "https://example.com" nil nil))))
  
  (let ((link '(link (:type "http" :path "//test.org"))))
    (should (null (quickmarks--link-to-qm link)))))

;;; Tests for File Collection

(ert-deftest quickmarks-test-collect-quickmarks-from-org-file ()
  "Test collecting quickmarks from org files."
  (let* ((org-content "* My Org File\n\n[[https://example.com][Example]]\n[[https://test.org][Test Site]]\n")
         (temp-file (quickmarks-test-create-temp-org-file org-content)))
    (unwind-protect
        (let ((result (quickmarks--collect-quickmarks-from-org-file temp-file)))
          (should (= (length result) 2))
          (should (member '("Example" "https://example.com" nil nil) result))
          (should (member '("Test Site" "https://test.org" nil nil) result)))
      (delete-file temp-file))))

(ert-deftest quickmarks-test-collect-quickmarks-from-markdown-file ()
  "Test collecting quickmarks from markdown files."
  (let* ((md-content "# My Markdown File\n\n[Example](https://example.com)\n[Test Site](https://test.org)\n")
         (temp-file (quickmarks-test-create-temp-md-file md-content)))
    (unwind-protect
        (let ((result (quickmarks--collect-quickmarks-from-markdown-file temp-file)))
          (should (= (length result) 2))
          (should (member '("Example" "https://example.com" nil nil) result))
          (should (member '("Test Site" "https://test.org" nil nil) result)))
      (delete-file temp-file))))

(ert-deftest quickmarks-test-collect-quickmarks-from-file ()
  "Test the generic file collection function."
  (let* ((org-content "[[https://example.com][Example]]\n")
         (md-content "[Test](https://test.org)\n")
         (org-file (quickmarks-test-create-temp-org-file org-content))
         (md-file (quickmarks-test-create-temp-md-file md-content))
         (txt-file (make-temp-file "quickmarks-test" nil ".txt")))
    (unwind-protect
        (progn
          (should (quickmarks--collect-quickmarks-from-file org-file))
          (should (quickmarks--collect-quickmarks-from-file md-file))
          (should (null (quickmarks--collect-quickmarks-from-file txt-file))))
      (delete-file org-file)
      (delete-file md-file)
      (delete-file txt-file))))

;;; Tests for Source Directory Detection

(ert-deftest quickmarks-test-find-source-dir ()
  "Test source directory detection."
  (let ((quickmarks-src-dir nil))
    ;; Test with custom quickmarks-src-dir
    (let ((quickmarks-src-dir "/custom/path"))
      (should (string= (quickmarks--find-source-dir) "/custom/path")))
    
    ;; Test default behavior with mock load-file-name
    (let ((load-file-name "/some/path/quickmarks.el"))
      (should (stringp (quickmarks--find-source-dir))))))

;;; Tests for Customization Variables

(ert-deftest quickmarks-test-customization-defaults ()
  "Test that customization variables have expected defaults."
  (should (string= quickmarks-url "QM_URL"))
  (should (string= quickmarks-logo "QM_LOGO"))

  (should (string= quickmarks-tag "quickmark"))
  (should (string= quickmarks-org-capture-key-chord "Q"))
  (should (string= quickmarks-org-capture-heading "Quickmarks")))

;;; Tests for Org-Roam Integration

(ert-deftest quickmarks-test-org-roam-db-collection ()
  "Test collecting quickmarks from org-roam database."
  ;; Mock org-roam database query results
  (let ((mock-db-rows
         '(("GitHub" (("TAGS" . ":quickmark:") ("QM_URL" . "https://github.com") ("QM_LOGO" . "github.png")))
           ("Stack Overflow" (("QM_URL" . "https://stackoverflow.com")))
           ("Regular Note" (("TAGS" . ":note:")))  ; Should be filtered out
           ("URL Only" (("QM_URL" . "https://example.com"))))))  ; Should be included due to URL
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (query)
                 mock-db-rows))
              ((symbol-function 'fboundp)
               (lambda (fn)
                 (eq fn 'org-roam-db-query))))
      (let ((result (quickmarks-all-entries-from-roam-db)))
        ;; Should return 3 entries (GitHub, Stack Overflow, URL Only)
        (should (= (length result) 3))
        ;; Check GitHub entry
        (should (member '("GitHub" "https://github.com" "github.png" nil) result))
        ;; Check Stack Overflow entry  
        (should (member '("Stack Overflow" "https://stackoverflow.com" nil nil) result))
        ;; Check URL Only entry
        (should (member '("URL Only" "https://example.com" nil nil) result))
        ;; Regular Note should be filtered out
        (should-not (member '("Regular Note" nil nil nil) result))))))

(ert-deftest quickmarks-test-org-roam-db-collection-no-roam ()
  "Test org-roam collection when org-roam is not available."
  (cl-letf (((symbol-function 'fboundp)
             (lambda (fn) nil)))  ; org-roam-db-query not available
    (should (null (quickmarks-all-entries-from-roam-db)))))

(ert-deftest quickmarks-test-combined-entries-with-roam ()
  "Test that quickmarks-all-entries combines org-ql and org-roam results."
  (let ((org-ql-entries '(("Org File Entry" "https://org-file.com" nil nil)))
        (roam-entries '(("Roam Entry" "https://roam.com" nil nil))))
    (cl-letf (((symbol-function 'org-ql-query)
               (lambda (&rest _) org-ql-entries))
              ((symbol-function 'quickmarks-all-entries-from-roam-db)
               (lambda () roam-entries))
              ((symbol-function 'org-agenda-files)
               (lambda () '("/fake/file.org")))
              ((symbol-function 'org-roam-list-files)
               (lambda () '("/fake/roam/file.org")))
              ((symbol-function 'fboundp)
               (lambda (fn) t))
              ((symbol-function 'ignore-errors)
               (lambda (body) (eval body)))
              ((symbol-function 'seq-filter)
               (lambda (pred seq) seq)))  ; Simplified for test
      (let ((result (quickmarks-all-entries)))
        (should (= (length result) 2))
        (should (member '("Org File Entry" "https://org-file.com" nil nil) result))
        (should (member '("Roam Entry" "https://roam.com" nil nil) result))))))

;;; Tests for Insert Function

(ert-deftest quickmarks-test-insert-org-link ()
  "Test inserting org links."
  (let ((quickmarks-all-entries-result '(("Test Entry" "https://test.com" nil nil))))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result))
              ((symbol-function 'completing-read) (lambda (&rest _) "Test Entry")))
      (with-temp-buffer
        (quickmarks-insert-org-link)
        (should (string= (buffer-string) "[[https://test.com][Test Entry]]"))))))

(ert-deftest quickmarks-test-insert-org-link-no-url ()
  "Test inserting org links when no URL is found."
  (let ((quickmarks-all-entries-result '(("Test Entry" nil nil nil))))
    (cl-letf (((symbol-function 'quickmarks-all-entries) (lambda () quickmarks-all-entries-result))
              ((symbol-function 'completing-read) (lambda (&rest _) "Test Entry"))
              ((symbol-function 'message) (lambda (&rest _))))
      (with-temp-buffer
        (quickmarks-insert-org-link)
        (should (string= (buffer-string) ""))))))

(provide 'test-quickmarks)
;;; test-quickmarks.el ends here
