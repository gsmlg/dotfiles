;;; org-note-org-bridge-mutation-recovery-test.el --- Marker tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gsmlg-paths)
(require 'gsmlg-org-note-org)

;;; Code:

(ert-deftest gsmlg-org-note-noncapture-marker-roundtrip-and-secret-rejection ()
  (let ((gsmlg-state-directory (make-temp-file "org-note-state-" t)))
    (unwind-protect
        (let* ((op "op-test-1")
               (record (list :operation-kind "transition" :purpose "todo"
                             :state "prepared" :operation-id op
                             :endpoint "https://agent-note.gsmlg.net"
                             :workspace-id "w" :item-id "i"
                             :expected-revision 1 :target-state "DONE"))
               (file (gsmlg-org-note-org--noncapture-marker-write record)))
          (should (file-exists-p file))
          (should (= (logand (file-modes file) #o077) 0))
          (should (equal "prepared"
                         (alist-get 'state
                                    (gsmlg-org-note-org--noncapture-marker-read file))))
          (should-error
           (gsmlg-org-note-org--noncapture-marker-write
            (append record '(:source "secret")))
           :type 'user-error)
          (gsmlg-org-note-org-cancel-noncapture-mutation op)
          (should-not (file-exists-p file)))
      (delete-directory gsmlg-state-directory t))))

(ert-deftest gsmlg-org-note-noncapture-recovery-blocks-only-affected-resources ()
  "A restarted bridge must find a pending mutation and protect its resources."
  (let ((gsmlg-state-directory (make-temp-file "org-note-state-" t))
        (gsmlg-org-note-org--noncapture-recovery-required nil)
        (endpoint "https://example.org"))
    (unwind-protect
        (progn
          (gsmlg-org-note-org--noncapture-marker-write
           (list :operation-kind "transition" :state "ambiguous"
                 :operation-id "op-restart" :endpoint endpoint
                 :workspace-id "w" :document-id "doc" :item-id "item"))
          (should (gsmlg-org-note-org-check-noncapture-recovery))
          (dolist (id '("doc" "item"))
            (should-error (gsmlg-org-note-org--noncapture-blocked-p endpoint id)
                          :type 'user-error))
          (should-not (gsmlg-org-note-org--noncapture-blocked-p endpoint "other"))
          (should-not (gsmlg-org-note-org--noncapture-blocked-p endpoint "doc" "w2"))
          (should-not (gsmlg-org-note-org--noncapture-blocked-p
                       "https://other.example.org" "doc"))
          (gsmlg-org-note-org-ack-noncapture-mutation "op-restart")
          (should-not (gsmlg-org-note-org--noncapture-blocked-p endpoint "doc")))
      (delete-directory gsmlg-state-directory t))))

(ert-deftest gsmlg-org-note-noncapture-recovery-blocks-quarantined-state ()
  "Unreadable markers block writes both immediately and on subsequent scans."
  (let ((gsmlg-state-directory (make-temp-file "org-note-state-" t))
        (gsmlg-org-note-org--noncapture-recovery-required nil))
    (unwind-protect
        (let ((file (gsmlg-org-note-org--noncapture-marker-file "broken" t)))
          (with-temp-file file (insert "bad json"))
          (dotimes (_ 2)
            (should (eq (car (gsmlg-org-note-org-check-noncapture-recovery))
                        :blocked))
            (should (file-exists-p (concat file ".quarantine")))
            (should-error (gsmlg-org-note-org--noncapture-blocked-p
                           "https://example.org" "doc")
                          :type 'user-error)))
      (delete-directory gsmlg-state-directory t))))

(ert-deftest gsmlg-org-note-noncapture-first-keeps-recovery-directory-private ()
  "A normal mutation before the first Capture must leave a safe journal root."
  (let ((gsmlg-state-directory (make-temp-file "org-note-state-" t)))
    (unwind-protect
        (progn
          (gsmlg-org-note-org--noncapture-marker-file "first" t)
          (should (gsmlg-org-note-org--capture-journal-safe-directory)))
      (delete-directory gsmlg-state-directory t))))

(ert-deftest gsmlg-org-note-noncapture-marker-corruption-quarantines ()
  (let ((gsmlg-state-directory (make-temp-file "org-note-state-" t)))
    (unwind-protect
        (let* ((file (gsmlg-org-note-org--noncapture-marker-file "bad-1" t)))
          (with-temp-file file (insert "{}"))
          (should-error (gsmlg-org-note-org--noncapture-marker-read file))
          (should (file-exists-p (concat file ".quarantine"))))
      (delete-directory gsmlg-state-directory t))))

(provide 'org-note-org-bridge-mutation-recovery-test)
;;; org-note-org-bridge-mutation-recovery-test.el ends here
