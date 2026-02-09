;;; citar-typst.el --- Typst support for citar -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.
;;
;;; Commentary:

;; This is a small package to make citar usable for Typst documents.

;;; Code:

(require 'citar)
(require 'treesit)

(defcustom citar-typst-prompt-for-extra-arguments t
  "Whether to prompt for additional arguments when inserting a citation."
  :group 'citar-typst
  :type 'boolean)

;; FIXME: make this match the #cite(...) syntax as well
(defconst citar-typst-citation-key-regexp
  "@\\([-_[:alnum:]]+\\)"
  "Regular expression to match a Typst citation key.")

;;;###autoload
(defun citar-typst-local-bib-files ()
  (let ((query (treesit-query-compile
                'typst
                '((call
                   item: (_) @fn
                   (group (_) @bib-file)
                   (:equal @fn "bibliography"))))))
    (when-let* ((local-bib
                 (treesit-node-text
                  (cdr (assoc 'bib-file
                              (treesit-query-capture (treesit-buffer-root-node) query))))))
      (substring-no-properties local-bib 1 -1))))

;; this one looks good
;;;###autoload
(defun citar-typst-insert-keys (keys)
  "Insert space-separated and @-prefixed KEYS in a Typst buffer."
  (insert (mapconcat (lambda (k) (concat "@" k)) keys " ")))

;; this one needs work
;;;###autoload
(defun citar-typst-insert-citation (keys &optional invert-prompt command)
  "Insert a citation consisting of KEYS."
  (let* ((citation (citar-typst-citation-at-point))
         (keys (if citation (seq-difference keys (car citation)) keys))
         (keyconcat (mapconcat (lambda (k) (concat "@" k)) keys " "))
         (prompt (xor invert-prompt citar-typst-prompt-for-extra-arguments)))
    (when keys
      (if (or (not citation)
              (= (point) (cadr citation))
              (= (point) (cddr citation)))
          (let* ((sup (when prompt (read-from-minibuffer "Supplement: "))))
            (insert (if sup
                        ;; FIXME: keyconcat is probably the wrong thing!
                        (format "#cite(%s, supplement: %s)" keyconcat sup)
                      (citar-typst-insert-keys keys))))
        (if (= (point) (1+ (cadr citation)))
            (save-excursion (insert "@" keyconcat " "))
          (skip-chars-forward " " (cddr citation))
          (insert " @" keyconcat))))))

;; probably correct, once citar-typst-insert-citation improved
;;;###autoload
(defun citar-typst-insert-edit (&optional _arg)
  "Prompt for keys and call `citar-typst-insert-citation."
  (citar-typst-insert-citation (citar-select-refs)))

;;;###autoload
(defun citar-typst-key-at-point ()
  (save-excursion
    (backward-word)
    (when (re-search-forward citar-typst-citation-key-regexp nil 'noerror)
      (match-string-no-properties 1))))

;;;###autoload
(defun citar-typst-citation-at-point ()
  "Return citation key at point (with its bounds) for Typst citations.
Returns (KEY . BOUNDS), where KEY is the citation key at point and
BOUNDS is a pair of buffer positions. Citation keys are found using
`citar-typst-citation-key-regexp'. Returns nil if there is no key at
point."
  (interactive)
  (when (thing-at-point-looking-at citar-typst-citation-key-regexp)
    (cons (match-string-no-properties 1)
          (cons (match-beginning 0) (match-end 0)))))

;;;###autoload
(defun citar-typst-list-keys ()
  (save-excursion
    (let (matches)
      (goto-char (point-min))
      (while (re-search-forward citar-typst-citation-key-regexp nil t)
        (push (match-string-no-properties 1) matches))
      (delete-dups (nreverse matches)))))

(provide 'citar-typst)
