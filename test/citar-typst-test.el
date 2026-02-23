;;; citar-typst-test.el --- Tests for citar-typst -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for citar-typst.el

;;; Code:

(require 'ert)
(require 'citar-typst)

;;; Test helpers

(defmacro citar-typst-test-with-temp-buffer (content &rest body)
  "Create a temporary buffer with CONTENT and execute BODY.
Point is placed at the beginning of the buffer before executing BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (goto-char (point-min))
     ,@body))

;;; Tests for citar-typst-key-at-point

(ert-deftest citar-typst-test-key-at-point-simple ()
  "Test extracting a simple @key citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931 dolor sit amet."
    (goto-char 13) ; somewhere in "@Goedel1931"
    (should (equal (citar-typst-key-at-point) "Goedel1931"))))

(ert-deftest citar-typst-test-key-at-point-with-supplement ()
  "Test extracting a citation key with supplement."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931[p. 22] dolor sit amet."
    (goto-char 13)
    (should (equal (citar-typst-key-at-point) "Goedel1931"))))

(ert-deftest citar-typst-test-key-at-point-cite-label ()
  "Test extracting a #cite(<key>) citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum #cite(<Goedel1931>) dolor sit amet."
    (goto-char 20)
    (should (equal (citar-typst-key-at-point) "Goedel1931"))))

(ert-deftest citar-typst-test-key-at-point-cite-label-string ()
  "Test extracting a #cite(label(\"key\")) citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum #cite(label(\"Goedel1931\")) dolor."
    (goto-char 25)
    (should (equal (citar-typst-key-at-point) "Goedel1931"))))

(ert-deftest citar-typst-test-key-at-point-none ()
  "Test that nil is returned when not on a citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum dolor sit amet."
    (goto-char 5)
    (should (null (citar-typst-key-at-point)))))

(ert-deftest citar-typst-test-key-at-point-with-underscores ()
  "Test citation keys with underscores."
  (citar-typst-test-with-temp-buffer
      "See @some_key_2024 for details."
    (goto-char 5)
    (should (equal (citar-typst-key-at-point) "some_key_2024"))))

(ert-deftest citar-typst-test-key-at-point-with-hyphens ()
  "Test citation keys with hyphens."
  (citar-typst-test-with-temp-buffer
      "See @some-key-2024 for details."
    (goto-char 5)
    (should (equal (citar-typst-key-at-point) "some-key-2024"))))

;;; Tests for citar-typst-citation-at-point

(ert-deftest citar-typst-test-citation-at-point-simple ()
  "Test citation-at-point returns key and bounds."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931 dolor sit amet."
    (goto-char 13)
    (let ((result (citar-typst-citation-at-point)))
      (should (equal (car result) "Goedel1931"))
      (should (equal (cadr result) 13))
      (should (equal (cddr result) 24)))))

(ert-deftest citar-typst-test-citation-at-point-with-supplement ()
  "Test citation-at-point with supplement includes bounds correctly."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931[p. 22] dolor sit amet."
    (goto-char 13)
    (let ((result (citar-typst-citation-at-point)))
      (should (equal (car result) "Goedel1931"))
      (should (equal (cadr result) 13))
      (should (equal (cddr result) 31)))))

(ert-deftest citar-typst-test-citation-at-point-cite-format ()
  "Test citation-at-point with #cite(<key>) format."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum #cite(<Goedel1931>) dolor sit amet."
    (goto-char 20)
    (let ((result (citar-typst-citation-at-point)))
      (should (equal (car result) "Goedel1931"))
      (should (equal (cadr result) 13))
      (should (equal (cddr result) 32)))))

(ert-deftest citar-typst-test-citation-at-point-none ()
  "Test citation-at-point returns nil when not on citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum dolor sit amet."
    (goto-char 5)
    (should (null (citar-typst-citation-at-point)))))

;;; Tests for citar-typst-list-keys

(ert-deftest citar-typst-test-list-keys-single ()
  "Test listing a single citation key."
  (citar-typst-test-with-temp-buffer
      "This is my typst file!\n\nHere haz a ref @samuelsonChoreographicQuickChanges2025\n\n#bibliography(\"refs.bib\")"
    (should (equal (citar-typst-list-keys)
                   '("samuelsonChoreographicQuickChanges2025")))))

(ert-deftest citar-typst-test-list-keys-multiple ()
  "Test listing multiple citation keys."
  (citar-typst-test-with-temp-buffer
      "See @Goedel1931 and @Einstein1905 for details."
    (should (equal (citar-typst-list-keys)
                   '("Goedel1931" "Einstein1905")))))

(ert-deftest citar-typst-test-list-keys-duplicates ()
  "Test that duplicate keys are listed only once."
  (citar-typst-test-with-temp-buffer
      "See @Goedel1931 and also @Goedel1931 again."
    (should (equal (citar-typst-list-keys)
                   '("Goedel1931")))))

(ert-deftest citar-typst-test-list-keys-mixed-formats ()
  "Test listing keys in different citation formats."
  (citar-typst-test-with-temp-buffer
      "See @Goedel1931 and #cite(<Einstein1905>) and #cite(label(\"Feynman1963\"))."
    (should (equal (citar-typst-list-keys)
                   '("Goedel1931" "Einstein1905" "Feynman1963")))))

(ert-deftest citar-typst-test-list-keys-with-supplements ()
  "Test listing keys with supplements."
  (citar-typst-test-with-temp-buffer
      "See @Goedel1931[p. 22] and @Einstein1905[ch. 3]."
    (should (equal (citar-typst-list-keys)
                   '("Goedel1931" "Einstein1905")))))

(ert-deftest citar-typst-test-list-keys-none ()
  "Test that empty list is returned when no citations present."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum dolor sit amet."
    (should (null (citar-typst-list-keys)))))

;;; Insertion function tests

;;; Tests for citar-typst-insert-keys

(ert-deftest citar-typst-test-insert-keys-single ()
  "Test inserting a single citation key."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13) ; between the two spaces
    (citar-typst-insert-keys '("Goedel1931"))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-keys-multiple ()
  "Test inserting multiple citation keys."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (citar-typst-insert-keys '("Goedel1931" "Einstein1905"))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 @Einstein1905 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-keys-empty-list ()
  "Test inserting empty list of keys."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum dolor sit amet."
    (goto-char 13)
    (citar-typst-insert-keys '())
    (should (equal (buffer-string) "Lorem ipsum dolor sit amet."))))

;;; Tests for citar-typst-insert-citation

(ert-deftest citar-typst-test-insert-citation-simple ()
  "Test inserting a citation without extra arguments."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Goedel1931")))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-multiple ()
  "Test inserting multiple citations without extra arguments."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Goedel1931" "Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 @Einstein1905 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-with-supplement ()
  "Test inserting citation with supplement."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt &optional _ _ _ _)
                 (pcase prompt
                   ("Supplement: " "p. 22")
                   ("Style: " "")
                   (_ ""))))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "")))
      (let ((citar-typst-prompt-for-extra-arguments t))
        (citar-typst-insert-citation '("Goedel1931"))))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931[p. 22] dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-with-form ()
  "Test inserting citation with form argument."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt &optional _ _ _ _)
                 (pcase prompt
                   ("Supplement: " "")
                   ("Style: " "")
                   (_ ""))))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "prose")))
      (let ((citar-typst-prompt-for-extra-arguments t))
        (citar-typst-insert-citation '("Goedel1931"))))
    (should (equal (buffer-string) "Lorem ipsum #cite(<Goedel1931>, form: \"prose\") dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-with-style ()
  "Test inserting citation with style argument."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt &optional _ _ _ _)
                 (pcase prompt
                   ("Supplement: " "")
                   ("Style: " "apa")
                   (_ ""))))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "")))
      (let ((citar-typst-prompt-for-extra-arguments t))
        (citar-typst-insert-citation '("Goedel1931"))))
    (should (equal (buffer-string) "Lorem ipsum #cite(<Goedel1931>, style: \"apa\") dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-with-all-args ()
  "Test inserting citation with supplement, form, and style."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum  dolor sit amet."
    (goto-char 13)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt &optional _ _ _ _)
                 (pcase prompt
                   ("Supplement: " "p. 22")
                   ("Style: " "apa")
                   (_ ""))))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "prose")))
      (let ((citar-typst-prompt-for-extra-arguments t))
        (citar-typst-insert-citation '("Goedel1931"))))
    (should (equal (buffer-string) "Lorem ipsum #cite(<Goedel1931>, supplement: \"p. 22\", form: \"prose\", style: \"apa\") dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-inside-existing ()
  "Test inserting citation inside an existing citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931 dolor sit amet."
    (goto-char 20) ; inside the citation key
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 @Einstein1905 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-at-end-of-existing ()
  "Test inserting citation at the end boundary of an existing citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931 dolor sit amet."
    (goto-char 23) ; right after the citation
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931 @Einstein1905 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-at-start-of-existing ()
  "Test inserting citation at the start boundary of an existing citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931 dolor sit amet."
    (goto-char 13) ; right before the @
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum @Einstein1905@Goedel1931 dolor sit amet."))))

;; FIXME: banish duplicate keys!
;; (ert-deftest citar-typst-test-insert-citation-duplicate-key ()
;;   "Test that inserting a duplicate key inside existing citation is skipped."
;;   (citar-typst-test-with-temp-buffer
;;       "Lorem ipsum @Goedel1931 dolor sit amet."
;;     (goto-char 20)
;;     (let ((citar-typst-prompt-for-extra-arguments nil))
;;       (citar-typst-insert-citation '("Goedel1931")))
;;     ;; Should not insert duplicate
;;     (should (equal (buffer-string) "Lorem ipsum @Goedel1931 dolor sit amet."))))

;; (ert-deftest citar-typst-test-insert-citation-partial-duplicate ()
;;   "Test inserting mix of new and duplicate keys."
;;   (citar-typst-test-with-temp-buffer
;;       "Lorem ipsum @Goedel1931 dolor sit amet."
;;     (goto-char 20)
;;     (let ((citar-typst-prompt-for-extra-arguments nil))
;;       (citar-typst-insert-citation '("Goedel1931" "Einstein1905" "Feynman1963")))
;;     ;; Should only insert the new keys
;;     (should (equal (buffer-string) "Lorem ipsum @Goedel1931 @Einstein1905 @Feynman1963 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-with-supplement-existing ()
  "Test inserting into existing citation with supplement."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum @Goedel1931[p. 22] dolor sit amet."
    (goto-char 20)
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum @Goedel1931[p. 22] @Einstein1905 dolor sit amet."))))

(ert-deftest citar-typst-test-insert-citation-cite-format-existing ()
  "Test inserting into existing #cite() format citation."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum #cite(<Goedel1931>) dolor sit amet."
    (goto-char 25)
    (let ((citar-typst-prompt-for-extra-arguments nil))
      (citar-typst-insert-citation '("Einstein1905")))
    (should (equal (buffer-string) "Lorem ipsum #cite(<Goedel1931>) @Einstein1905 dolor sit amet."))))

;;; Tests for citar-typst--format-citation (helper function)

(ert-deftest citar-typst-test-format-citation-simple ()
  "Test formatting a simple citation."
  (should (equal (citar-typst--format-citation "Goedel1931" nil nil nil)
                 "@Goedel1931")))

(ert-deftest citar-typst-test-format-citation-with-supplement ()
  "Test formatting a citation with supplement."
  (should (equal (citar-typst--format-citation "Goedel1931" "p. 22" nil nil)
                 "@Goedel1931[p. 22]")))

(ert-deftest citar-typst-test-format-citation-with-form ()
  "Test formatting a citation with form."
  (should (equal (citar-typst--format-citation "Goedel1931" nil "prose" nil)
                 "#cite(<Goedel1931>, form: \"prose\")")))

(ert-deftest citar-typst-test-format-citation-with-style ()
  "Test formatting a citation with style."
  (should (equal (citar-typst--format-citation "Goedel1931" nil nil "apa")
                 "#cite(<Goedel1931>, style: \"apa\")")))

(ert-deftest citar-typst-test-format-citation-empty-supplement ()
  "Test that empty supplement string uses simple format."
  (should (equal (citar-typst--format-citation "Goedel1931" "" nil nil)
                 "@Goedel1931")))

(ert-deftest citar-typst-test-format-citation-empty-form ()
  "Test that empty form string is ignored."
  (should (equal (citar-typst--format-citation "Goedel1931" "p. 22" "" nil)
                 "@Goedel1931[p. 22]")))

;;; Tests for citar-typst-local-bib-files

(ert-deftest citar-typst-test-local-bib-files-single ()
  "Test extracting a single bibliography file path."
  (citar-typst-test-with-temp-buffer
      "#bibliography(\"refs.bib\")"
    (cl-letf* ((fake-node-text "\"refs.bib\"")
               ((symbol-function 'treesit-buffer-root-node)
                (lambda () 'fake-root))
               ((symbol-function 'treesit-query-capture)
                (lambda (&rest _)
                  (list (cons 'bib-file 'fake-bib-node))))
               ((symbol-function 'treesit-node-text)
                (lambda (node) fake-node-text)))
      (should (equal (citar-typst-local-bib-files) "refs.bib")))))

(ert-deftest citar-typst-test-local-bib-files-with-path ()
  "Test extracting bibliography file with directory path."
  (citar-typst-test-with-temp-buffer
      "#bibliography(\"citations/refs.bib\")"
    (cl-letf* ((fake-node-text "\"citations/refs.bib\"")
               ((symbol-function 'treesit-buffer-root-node)
                (lambda () 'fake-root))
               ((symbol-function 'treesit-query-capture)
                (lambda (&rest _)
                  (list (cons 'bib-file 'fake-bib-node))))
               ((symbol-function 'treesit-node-text)
                (lambda (node) fake-node-text)))
      (should (equal (citar-typst-local-bib-files) "citations/refs.bib")))))

(ert-deftest citar-typst-test-local-bib-files-none ()
  "Test when no bibliography is present."
  (citar-typst-test-with-temp-buffer
      "Lorem ipsum dolor sit amet."
    (cl-letf (((symbol-function 'treesit-buffer-root-node)
               (lambda () 'fake-root))
              ((symbol-function 'treesit-query-capture)
               (lambda (&rest _) nil)))
      (should (null (citar-typst-local-bib-files))))))

(ert-deftest citar-typst-test-local-bib-files-not-string-literal ()
  "Test that nil is returned when bibliography arg is not a string literal."
  (citar-typst-test-with-temp-buffer
      "#bibliography(my_refs)"
    (cl-letf* ((fake-node-text "my_refs") ; no quotes
               ((symbol-function 'treesit-buffer-root-node)
                (lambda () 'fake-root))
               ((symbol-function 'treesit-query-capture)
                (lambda (&rest _)
                  (list (cons 'bib-file 'fake-bib-node))))
               ((symbol-function 'treesit-node-text)
                (lambda (node) fake-node-text)))
      (should (null (citar-typst-local-bib-files))))))

(provide 'citar-typst-test)

;;; citar-typst-test.el ends here

