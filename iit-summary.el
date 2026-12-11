;;; iit-summary.el --- Markdown summary of Icinga 2 test results -*- lexical-binding: t -*-

;; SPDX-FileCopyrightText: 2026 Icinga GmbH <https://icinga.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Writes the results of a test run as Markdown, for the job summary of GitHub Actions: the test
;; selector and a table of all tests, followed by a section for each with its docstring and, if it
;; didn't pass, the condition it signaled.  iit.el writes it with --summary FILE.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'subr-x)

(defvar iit-summary-file nil
  "File to append a Markdown summary of the test results to, or nil.
For GitHub Actions, this is the file named by $GITHUB_STEP_SUMMARY.")

(defconst iit-summary--directory (file-name-directory (or load-file-name buffer-file-name))
  "The directory of the test files, the root of the repository.")

(defconst iit-summary--outcomes
  '((passed "✅" "passed")
    (passed-unexpectedly "⚠️" "passed unexpectedly")
    (failed "❌" "failed")
    (failed-as-expected "☑️" "failed as expected")
    (skipped "⏭️" "skipped")
    (aborted "❌" "aborted")
    (not-run "⏸️" "not run"))
  "The outcomes of a test as (KEY EMOJI DESCRIPTION).
They are in the order of the counts below the table.")

(defun iit-summary--outcome (test result)
  "Return the key in `iit-summary--outcomes' for TEST's RESULT."
  (cond ((null result) 'not-run)
        ((ert-test-skipped-p result) 'skipped)
        ((ert-test-passed-p result)
         (if (ert-test-result-expected-p test result) 'passed 'passed-unexpectedly))
        ((ert-test-failed-p result)
         (if (ert-test-result-expected-p test result) 'failed-as-expected 'failed))
        (t 'aborted)))

(defun iit-summary--outcome-text (outcome)
  "Return the emoji and description of OUTCOME, a key in `iit-summary--outcomes'."
  (string-join (alist-get outcome iit-summary--outcomes) " "))

(defun iit-summary--totals (counts total)
  "Return the line with the totals below the table.
COUNTS is an alist of keys in `iit-summary--outcomes' and how many tests had
them, TOTAL the number of tests."
  (concat (format "**%d/%d passed**" (alist-get 'passed counts 0) total)
          (mapconcat (pcase-lambda (`(,outcome ,_emoji ,description))
                       (let ((count (alist-get outcome counts 0)))
                         (if (or (eq outcome 'passed) (zerop count))
                             ""
                           (format ", %d %s" count description))))
                     iit-summary--outcomes)))

(defun iit-summary--markdown (string)
  "Turn the `quotes' of a docstring in STRING into Markdown code spans."
  (replace-regexp-in-string "`\\([^`'\n]+\\)'" "`\\1`" string))

(defun iit-summary--anchor (name)
  "Return the anchor GitHub gives a Markdown heading NAME.
GitHub prefixes the IDs of user content with \"user-content-\".  On most pages,
a script makes links without the prefix work, but linking to the actual ID
doesn't depend on that."
  (concat "user-content-"
          (string-replace " " "-" (replace-regexp-in-string
                                   "[^[:alnum:] _-]" "" (downcase name)))))

(defun iit-summary--source-url (test)
  "Return a URL of the definition of TEST on GitHub, or nil if not on GitHub."
  (let ((file (ert-test-file-name test))
        (server (getenv "GITHUB_SERVER_URL"))
        (repository (getenv "GITHUB_REPOSITORY"))
        (commit (getenv "GITHUB_SHA")))
    (when (and file server repository commit (file-in-directory-p file iit-summary--directory))
      (let ((line (with-temp-buffer
                    (insert-file-contents file)
                    (when (re-search-forward
                           (format "^(ert-deftest %s\\_>"
                                   (regexp-quote (symbol-name (ert-test-name test))))
                           nil t)
                      (line-number-at-pos)))))
        (format "%s/%s/blob/%s/%s%s" server repository commit
                (file-relative-name file iit-summary--directory)
                (if line (format "#L%d" line) ""))))))

(defun iit-summary--condition (result)
  "Return the condition of RESULT pretty-printed, shortened if very long."
  (let* ((max-length 20000)
         (text (string-trim-right
                (pp-to-string (ert-test-result-with-condition-condition result)))))
    (if (> (length text) max-length)
        (concat (substring text 0 max-length) "\n[...]")
      text)))

(defun iit-summary-write (stats)
  "Append a Markdown summary of the test run STATS to `iit-summary-file'.
The table of results links to a section for each test, with its full
docstring and, if it didn't pass, the condition it signaled."
  (let ((tests (ert--stats-tests stats))
        (results (ert--stats-test-results stats))
        (counts nil))
    (with-temp-buffer
      (insert "### Test results\n\n"
              (format "Selector: `%S`\n\n" (ert--stats-selector stats))
              "| Test | Result | Duration | Description |\n"
              "|------|--------|---------:|-------------|\n")
      (dotimes (i (length tests))
        (let* ((test (aref tests i))
               (result (aref results i))
               (name (symbol-name (ert-test-name test)))
               (outcome (iit-summary--outcome test result))
               (start (aref (ert--stats-test-start-times stats) i))
               (end (aref (ert--stats-test-end-times stats) i)))
          (cl-incf (alist-get outcome counts 0))
          (insert (format "| [`%s`](#%s) | %s | %s | %s |\n"
                          name (iit-summary--anchor name)
                          (iit-summary--outcome-text outcome)
                          (if (and start end)
                              (format "%.0f s" (float-time (time-subtract end start)))
                            "")
                          (string-replace
                           "|" "\\|"
                           (iit-summary--markdown
                            (car (split-string (or (ert-test-documentation test) "") "\n"))))))))
      (insert (format "| %s | | | |\n\n" (iit-summary--totals counts (length tests))))
      (insert "### Tests\n\n")
      (dotimes (i (length tests))
        (let* ((test (aref tests i))
               (result (aref results i))
               (outcome (iit-summary--outcome test result))
               (url (iit-summary--source-url test)))
          (insert (format "#### %s\n\n" (ert-test-name test))
                  (iit-summary--outcome-text outcome)
                  (if url (format " · [Source](%s)" url) "")
                  "\n\n")
          (when-let* ((doc (ert-test-documentation test)))
            (insert (iit-summary--markdown doc) "\n\n"))
          (when (ert-test-result-with-condition-p result)
            (insert (format "<details%s><summary>Condition</summary>\n\n"
                            (if (memq outcome '(failed aborted)) " open" ""))
                    "```elisp\n" (iit-summary--condition result) "\n```\n\n"
                    "</details>\n\n"))))
      (let ((coding-system-for-write 'utf-8))
        (write-region nil nil iit-summary-file t)))))

(provide 'iit-summary)
;;; iit-summary.el ends here
