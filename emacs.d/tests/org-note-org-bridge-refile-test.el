;;; org-note-org-bridge-refile-test.el --- Phase 4 refile tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'org)
(require 'org-note)
(require 'gsmlg-org-note-org)

(ert-deftest gsmlg-org-note-org-refile-moves-subtree-with-marker-target ()
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t)
        (response '((document_revisions . (("doc-1" . 2)))))
        (sent nil))
    (with-temp-buffer
      (org-note-document-mode)
      (setq-local org-note-document-id "doc-1"
                  org-note-document-workspace-id "ws-1"
                  org-note-document-path "inbox.org"
                  org-note-document-revision 1)
      (insert "* Source\nsource body\n* Target\n** Existing\n")
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (search-forward "Source")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Target"))
                ((symbol-function 'org-note-operation--dispatch-frozen)
                 (lambda (frozen)
                   (setq sent frozen)
                   response))
                ((symbol-function 'org-note-operation-lease-proofs)
                 (lambda (_workspace-id _) nil)))
        (gsmlg-org-note-org--around-refile #'ignore)
        (should sent)
        (should (= org-note-document-revision 2))
        (should (equal (buffer-string)
                       "* Target\n** Existing\n* Source\nsource body\n"))))))

(ert-deftest gsmlg-org-note-org-refile-keeps-hidden-subtrees ()
  "Refiling within a narrow view preserves the rest of the document."
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t)
        (expected "* Parent\n** Target\n** Source\n* Hidden\n")
        sent)
    (with-temp-buffer
      (org-note-document-mode)
      (setq-local org-note-document-id "doc"
                  org-note-document-workspace-id "w"
                  org-note-document-path "one.org"
                  org-note-document-revision 1)
      (insert "* Parent\n** Source\n** Target\n* Hidden\n")
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (org-narrow-to-subtree)
      (search-forward "Source")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Target"))
                ((symbol-function 'org-note-client-request-raw)
                 (lambda (&rest args)
                   (setq sent (gethash "source" (json-parse-string
                                                (plist-get args :body))))
                   '((document_revisions . ((doc . 2)))))))
        (gsmlg-org-note-org--around-refile #'ignore))
      (should (equal sent expected))
      (should (equal (org-note-document--source) expected))
      (should (buffer-narrowed-p))
      (should-not (string-match-p "Hidden" (buffer-string))))))

(ert-deftest gsmlg-org-note-org-refile-respects-recovery-block ()
  "Do not send a refile PUT while mutation recovery is blocked."
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t)
        (gsmlg-org-note-org--noncapture-recovery-required '(:blocked "unsafe")))
    (with-temp-buffer
      (org-note-document-mode)
      (setq-local org-note-document-id "doc-1"
                  org-note-document-workspace-id "ws-1"
                  org-note-document-path "inbox.org"
                  org-note-document-revision 1)
      (insert "* Source\n* Target\n")
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Target"))
                ((symbol-function 'org-note-operation--dispatch-frozen)
                 (lambda (_) (ert-fail "Blocked refile dispatched"))))
        (should-error (gsmlg-org-note-org--around-refile #'ignore)
                      :type 'user-error)))))

(ert-deftest gsmlg-org-note-org-refile-refuses-dirty-buffer ()
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t))
    (with-temp-buffer
      (org-note-document-mode)
      (setq-local org-note-document-id "doc-1"
                  org-note-document-workspace-id "ws-1"
                  org-note-document-path "inbox.org"
                  org-note-document-revision 1)
      (insert "* Source\n* Target\n")
      (should (buffer-modified-p))
      (should-error (gsmlg-org-note-org--around-refile #'ignore)
                    :type 'user-error))))

(ert-deftest gsmlg-org-note-org-refile-ambiguous-put-survives-restart ()
  "Keep the refile marker until the original request succeeds."
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t)
        (gsmlg-org-note-org--noncapture-recovery-required nil)
        (gsmlg-org-note-org--document-ambiguities (make-hash-table :test #'equal))
        (gsmlg-state-directory (make-temp-file "org-note-refile-" t)))
    (unwind-protect
        (with-temp-buffer
          (org-note-document-mode)
          (setq-local org-note-document-id "doc-1"
                      org-note-document-workspace-id "ws-1"
                      org-note-document-path "inbox.org"
                      org-note-document-revision 1)
          (insert "* Source\n* Target\n")
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Target"))
                    ((symbol-function 'org-note-operation--dispatch-frozen)
                     (lambda (_) (signal 'org-note-transport-error nil))))
            (should-error (gsmlg-org-note-org--around-refile #'ignore)
                          :type 'org-note-transport-error))
          (let ((markers (gsmlg-org-note-org-check-noncapture-recovery)))
            (should (equal (alist-get 'document_id (car markers)) "doc-1"))
            (should (equal (alist-get 'state (car markers)) "ambiguous")))
          (cl-letf (((symbol-function 'org-note-operation--dispatch-frozen)
                     (lambda (_) '((document_revisions . ((doc-1 . 2)))))))
            (gsmlg-org-note-org-retry-ambiguous-document-todo "doc-1"))
          (should-not (gsmlg-org-note-org-check-noncapture-recovery)))
      (delete-directory gsmlg-state-directory t))))

(ert-deftest gsmlg-org-note-org-refile-409-is-definitive-noncommit ()
  (let ((gsmlg-org-note-org-enable t)
        (gsmlg-org-note-org--activated t)
        (gsmlg-org-note-org--document-ambiguities (make-hash-table :test #'equal)))
    (with-temp-buffer
      (org-note-document-mode)
      (setq-local org-note-document-id "doc-1"
                  org-note-document-workspace-id "ws-1"
                  org-note-document-path "inbox.org"
                  org-note-document-revision 1)
      (insert "* Source\n* Target\n")
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (search-forward "Source")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Target"))
                ((symbol-function 'org-note-operation--dispatch-frozen)
                 (lambda (_frozen)
                   (signal 'org-note-http-error
                           '((:status 409 :code "stale_revision")))))
                ((symbol-function 'org-note-operation-lease-proofs)
                 (lambda (_workspace-id _) nil)))
        (should-error (gsmlg-org-note-org--around-refile #'ignore)
                      :type 'org-note-http-error)
        (should-not (gethash "doc-1" gsmlg-org-note-org--document-ambiguities))
        (should-not (buffer-modified-p))))))

(provide 'org-note-org-bridge-refile-test)
;;; org-note-org-bridge-refile-test.el ends here
