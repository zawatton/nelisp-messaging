;;; nl-schedule-test.el --- Tests for nl-schedule  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-schedule)

;; 2026-12-17T18:45:00+09:00
(defconst nl-schedule-test--epoch 1797500700000)
(defconst nl-schedule-test--minute 60000)
(defconst nl-schedule-test--day 86400000)

(defun nl-schedule-test--remove (path)
  (if (eq (car (file-attributes path)) t)
      (progn
        (dolist (name (directory-files path))
          (unless (member name '("." ".."))
            (nl-schedule-test--remove (concat path "/" name))))
        (delete-directory path))
    (delete-file path)))

(defvar nl-schedule-test--time 0)
(defvar nl-schedule-test--timers nil "Alist of (HANDLE DELAY FUNCTION).")
(defvar nl-schedule-test--serial 0)
(defvar nl-schedule-test--sent nil)
(defvar nl-schedule-test--notices nil)
(defvar nl-schedule-test--errors nil)

(defmacro nl-schedule-test--with (file &rest body)
  (declare (indent 1))
  `(let* ((dir (make-temp-file "nl-schedule" t))
          (,file (concat dir "/state"))
          (nl-schedule-test--time nl-schedule-test--epoch)
          (nl-schedule-test--timers nil)
          (nl-schedule-test--sent nil)
          (nl-schedule-test--notices nil)
          (nl-schedule-test--errors nil))
     (unwind-protect (progn ,@body)
       (nl-schedule-test--remove dir))))

(defun nl-schedule-test--make (file &rest options)
  "Return a started scheduler on FILE; OPTIONS override the fakes."
  (let ((s (apply #'nl-schedule-make
                  (append
                   options
                   (list :file file
                         :now (lambda () nl-schedule-test--time)
                         :set-timer (lambda (delay fn)
                                      (let ((handle (cl-incf nl-schedule-test--serial)))
                                        (push (list handle delay fn) nl-schedule-test--timers)
                                        handle))
                         :cancel-timer (lambda (handle)
                                         (setq nl-schedule-test--timers
                                               (assq-delete-all handle nl-schedule-test--timers)))
                         :dispatch (lambda (job done)
                                     (push (plist-get job :id) nl-schedule-test--sent)
                                     (funcall done 'sent))
                         :notify (lambda (job)
                                   (push (list (plist-get job :id) (plist-get job :state)
                                               (plist-get job :reason))
                                         nl-schedule-test--notices))
                         :on-error (lambda (err) (push err nl-schedule-test--errors)))))))
    (nl-schedule-start s)
    s))

(defun nl-schedule-test--states (s)
  (mapcar (lambda (job) (plist-get job :state)) (nl-schedule-list s)))

(defun nl-schedule-test--delays ()
  (mapcar #'cadr nl-schedule-test--timers))

(defun nl-schedule-test--file-string (file)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-string)))

(defun nl-schedule-test--fails (job done)
  (funcall done (if (equal (plist-get job :payload) "error") 'failed 'sent)))

(ert-deftest nl-schedule-test-restart-and-prune ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file :dispatch #'nl-schedule-test--fails))
           (soon (+ nl-schedule-test--epoch nl-schedule-test--minute))
           (sent (nl-schedule-create s "a" soon))
           (cancelled (nl-schedule-create s "b" soon))
           (failed (nl-schedule-create s "error" soon))
           (missed (nl-schedule-create s "d" soon))
           (pending (nl-schedule-create s "e" (+ nl-schedule-test--epoch
                                                 (* 30 nl-schedule-test--day))))
           (states '(sent cancelled failed missed pending)))
      (nl-schedule-send-now s (plist-get sent :id))
      (nl-schedule-cancel s (plist-get cancelled :id))
      (nl-schedule-send-now s (plist-get failed :id))
      (cl-incf nl-schedule-test--time nl-schedule-test--day)
      (nl-schedule-check s)
      (should (equal (nl-schedule-test--states s) states))
      (should (equal (reverse nl-schedule-test--notices)
                     (list (list (plist-get failed :id) 'failed 'send-failed)
                           (list (plist-get missed :id) 'missed 'late))))
      (nl-schedule-stop s)
      (should-not nl-schedule-test--timers)
      (setq nl-schedule-test--time (+ nl-schedule-test--epoch
                                      (* 7 nl-schedule-test--day) -1))
      (let ((again (nl-schedule-test--make file)))
        (should (equal (nl-schedule-test--states again) states))
        (cl-incf nl-schedule-test--time)
        (nl-schedule-check again)
        (should (equal (mapcar (lambda (j) (plist-get j :id)) (nl-schedule-list again))
                       (list (plist-get missed :id) (plist-get pending :id))))
        (should (= (file-modes file) #o600))
        (should (equal (directory-files (file-name-directory file) nil "\\`state")
                       '("state")))))))

(ert-deftest nl-schedule-test-timer ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file :wake (* 40 nl-schedule-test--day)))
           (far (+ nl-schedule-test--epoch (* 35 nl-schedule-test--day)))
           (early nil))
      (should-not nl-schedule-test--timers)
      (nl-schedule-create s 1 far)
      (should (equal (nl-schedule-test--delays) (list (* 35 nl-schedule-test--day))))
      (setq early (nl-schedule-create s 2 (+ nl-schedule-test--epoch
                                             (* 2 nl-schedule-test--minute))))
      (should (equal (nl-schedule-test--delays) (list (* 2 nl-schedule-test--minute))))
      (nl-schedule-update s (plist-get early :id)
                          :due (+ nl-schedule-test--epoch nl-schedule-test--minute))
      (should (equal (nl-schedule-test--delays) (list nl-schedule-test--minute)))
      (nl-schedule-cancel s (plist-get early :id))
      (should (equal (nl-schedule-test--delays) (list (* 35 nl-schedule-test--day))))
      (nl-schedule-stop s)
      (should-not nl-schedule-test--timers))))

(ert-deftest nl-schedule-test-timer-is-capped-and-fires ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch
                                             nl-schedule-test--minute))))
      (should (equal (nl-schedule-test--delays) '(30000)))
      (cl-incf nl-schedule-test--time nl-schedule-test--minute)
      (funcall (nth 2 (car nl-schedule-test--timers)))
      (should (equal nl-schedule-test--sent (list (plist-get job :id)))))))

(ert-deftest nl-schedule-test-grace ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (due (+ nl-schedule-test--epoch nl-schedule-test--minute))
           (missed (nl-schedule-create s "m" due))
           (in-grace (nl-schedule-create s "g" (1+ due))))
      (setq nl-schedule-test--time (+ due nl-schedule-grace 1))
      (nl-schedule-check s)
      (should (equal nl-schedule-test--sent (list (plist-get in-grace :id))))
      (should (equal nl-schedule-test--notices
                     (list (list (plist-get missed :id) 'missed 'late))))
      (should (eq (plist-get (nl-schedule-send-now s (plist-get missed :id)) :state)
                  'sent))
      (should (= (length nl-schedule-test--sent) 2)))))

(ert-deftest nl-schedule-test-stopped-past-due-is-never-sent-late ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch
                                             nl-schedule-test--minute))))
      (nl-schedule-stop s)
      (setq nl-schedule-test--time (+ (plist-get job :due) nl-schedule-grace 1))
      (let ((again (nl-schedule-test--make file)))
        (should-not nl-schedule-test--sent)
        (should (equal (nl-schedule-test--states again) '(missed)))))))

(ert-deftest nl-schedule-test-blocked ()
  (nl-schedule-test--with file
    (let* ((read-only t)
           (s (nl-schedule-test--make
               file :blocked (lambda (job)
                               (cond ((equal (plist-get job :payload) "phone") 'offline)
                                     (read-only 'read-only)))))
           (due (+ nl-schedule-test--epoch nl-schedule-test--minute))
           (recover (nl-schedule-create s "a" due))
           (phone (nl-schedule-create s "phone" due))
           (stale (nl-schedule-create s "b" (+ due nl-schedule-test--minute))))
      (setq nl-schedule-test--time due)
      (nl-schedule-check s)
      (should-not nl-schedule-test--sent)
      (setq read-only nil)
      (nl-schedule-check s)
      (setq read-only t
            nl-schedule-test--time (+ due nl-schedule-test--minute))
      (nl-schedule-check s)
      (setq read-only nil
            nl-schedule-test--time (+ due nl-schedule-grace nl-schedule-test--minute 1))
      (nl-schedule-check s)
      (should (equal nl-schedule-test--sent (list (plist-get recover :id))))
      (should (equal (reverse nl-schedule-test--notices)
                     (list (list (plist-get phone :id) 'missed 'offline)
                           (list (plist-get stale :id) 'missed 'read-only))))
      (should-error (nl-schedule-send-now s (plist-get phone :id))
                    :type 'nl-schedule-blocked))))

(ert-deftest nl-schedule-test-begun-is-written-before-delivery ()
  (nl-schedule-test--with file
    (let* ((seen nil)
           (s (nl-schedule-test--make
               file :dispatch (lambda (_job done)
                                (setq seen (nl-schedule-test--file-string file))
                                (funcall done 'sent)))))
      (nl-schedule-send-now s (plist-get (nl-schedule-create
                                          s "x" (+ nl-schedule-test--epoch 1000))
                                         :id))
      (should (string-match-p ":state sending" seen)))))

(ert-deftest nl-schedule-test-in-flight-is-uncertain-after-restart ()
  (nl-schedule-test--with file
    (let* ((calls 0)
           (late nil)
           (hang (lambda (_job done) (cl-incf calls) (setq late done)))
           (s (nl-schedule-test--make file :dispatch hang))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch
                                             nl-schedule-test--minute))))
      (cl-incf nl-schedule-test--time nl-schedule-test--minute)
      (nl-schedule-check s)
      (nl-schedule-check s)
      (should (equal (nl-schedule-test--states s) '(sending)))
      (nl-schedule-stop s)
      (let ((again (nl-schedule-test--make file :dispatch hang)))
        (cl-incf nl-schedule-test--time nl-schedule-test--minute)
        (nl-schedule-check again)
        (should-error (nl-schedule-send-now again (plist-get job :id))
                      :type 'nl-schedule-not-editable)
        (should (equal nl-schedule-test--notices
                       (list (list (plist-get job :id) 'failed 'uncertain))))
        ;; The old instance must not overwrite what the new one stored.
        (funcall late 'sent)
        (should (string-match-p ":reason uncertain" (nl-schedule-test--file-string file)))
        (should (= calls 1))))))

(ert-deftest nl-schedule-test-repeated-and-late-report ()
  (nl-schedule-test--with file
    (let* ((done-1 nil)
           (s (nl-schedule-test--make
               file :dispatch (lambda (_job done) (setq done-1 done))))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch 1000))))
      (nl-schedule-send-now s (plist-get job :id))
      (funcall done-1 'sent)
      (funcall done-1 'failed)
      (should (equal (nl-schedule-test--states s) '(sent)))
      (should-not nl-schedule-test--notices)
      ;; A report of an earlier attempt does not settle a later one.
      (let ((first nil) (current nil))
        (nl-schedule-stop s)
        (setq s (nl-schedule-test--make
                 file :dispatch (lambda (_job done) (setq current done))))
        (setq job (nl-schedule-create s "y" (+ nl-schedule-test--epoch 1000)))
        (nl-schedule-send-now s (plist-get job :id))
        (setq first current)
        (funcall first 'failed)
        (nl-schedule-update s (plist-get job :id))
        (nl-schedule-send-now s (plist-get job :id))
        (funcall first 'sent)
        (should (eq (plist-get (nl-schedule-get s (plist-get job :id)) :state)
                    'sending))))))

(ert-deftest nl-schedule-test-sender-signals ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file :dispatch (lambda (_j _d) (error "boom"))))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch 1000))))
      (should (equal (plist-get (nl-schedule-send-now s (plist-get job :id)) :reason)
                     'uncertain))
      (should (= (length nl-schedule-test--errors) 1)))))

(ert-deftest nl-schedule-test-failed-write-sends-nothing ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s "x" (+ nl-schedule-test--epoch 1000))))
      (delete-file file)
      (make-directory file)
      (should-error (nl-schedule-send-now s (plist-get job :id)))
      (should-not nl-schedule-test--sent)
      (should (equal (nl-schedule-test--states s) '(pending)))
      (delete-directory file))))

(ert-deftest nl-schedule-test-edit-and-cancel ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s '(:text "old") (+ nl-schedule-test--epoch
                                                        nl-schedule-test--minute)))
           (id (plist-get job :id)))
      (should-error (nl-schedule-update s id :due nl-schedule-test--epoch)
                    :type 'nl-schedule-invalid-due)
      (should (equal (plist-get (nl-schedule-update
                                 s id :payload '(:text "新")
                                 :due (+ nl-schedule-test--epoch
                                         (* 2 nl-schedule-test--minute)))
                                :payload)
                     '(:text "新")))
      (cl-incf nl-schedule-test--time nl-schedule-test--minute)
      (nl-schedule-check s)
      (nl-schedule-cancel s id)
      (cl-incf nl-schedule-test--time nl-schedule-test--minute)
      (nl-schedule-check s)
      (should-not nl-schedule-test--sent)
      (should (equal (nl-schedule-test--states s) '(cancelled))))))

(ert-deftest nl-schedule-test-one-year-limit ()
  (nl-schedule-test--with file
    (let ((s (nl-schedule-test--make file :utc-offset 32400))
          (year (+ nl-schedule-test--epoch (* 365 nl-schedule-test--day))))
      (should-error (nl-schedule-create s 1 nl-schedule-test--epoch)
                    :type 'nl-schedule-invalid-due)
      (should (nl-schedule-create s 1 year))
      (should-error (nl-schedule-create s 1 (1+ year)) :type 'nl-schedule-invalid-due))
    ;; 2028-02-29T00:00:00Z: a year later is the end of February 2029.
    (let ((start 1835395200000))
      (should (= (nl-schedule--year-later start) (+ start (* 365 nl-schedule-test--day)))))))

(ert-deftest nl-schedule-test-payload-round-trip ()
  (nl-schedule-test--with file
    (let* ((payload (list :text "日本語\n\"q\"\\" :n -1.5 :v (vector 'a nil) :c '(1 . 2)))
           (s (nl-schedule-test--make file)))
      (nl-schedule-create s payload (+ nl-schedule-test--epoch 1000))
      (nl-schedule-stop s)
      (should (equal (plist-get (car (nl-schedule-list (nl-schedule-test--make file)))
                                :payload)
                     payload))
      (let ((loop (list 1 2)))
        (setcdr (cdr loop) loop)
        (dolist (bad (list loop (current-buffer) (make-hash-table)))
          (should-error (nl-schedule--copy-data bad)
                        :type 'nl-schedule-invalid-data))))))

(ert-deftest nl-schedule-test-damaged-file-is-kept ()
  (dolist (text '("(nl-schedule-1 (:id" "" "(other)" "(nl-schedule-1 (:id 3))"
                  "(nl-schedule-1) x"))
    (nl-schedule-test--with file
      (write-region text nil file nil 'silent)
      (let ((s (nl-schedule-test--make file)))
        (should-not (nl-schedule-list s))
        (should-not (file-exists-p file))
        (should (eq (car (car nl-schedule-test--errors)) 'nl-schedule-damaged))
        (should (equal (nl-schedule-test--file-string
                        (nth 2 (car nl-schedule-test--errors)))
                       text))))))

;;;; A process that is really killed

(defun nl-schedule-test--child (file log)
  "Return the program of a process that dies while delivering a job."
  `(progn
     (require 'nl-schedule)
     (let* ((time ,nl-schedule-test--epoch)
            (s (nl-schedule-make
                :file ,file
                :now (lambda () time)
                :set-timer (lambda (_delay _fn) 1)
                :cancel-timer #'ignore
                :dispatch (lambda (_job _done)
                            (write-region "call\n" nil ,log t 'silent)
                            (call-process "/bin/sh" nil nil nil "-c"
                                          (format "kill -9 %d" (emacs-pid)))
                            (write-region "survived\n" nil ,log t 'silent)))))
       (nl-schedule-start s)
       (nl-schedule-send-now
        s (plist-get (nl-schedule-create s "x" (+ time 60000)) :id)))))

(ert-deftest nl-schedule-test-killed-during-delivery ()
  (skip-unless (file-executable-p "/bin/sh"))
  (nl-schedule-test--with file
    (let ((program (concat file ".child.el"))
          (log (concat file ".log")))
      (write-region (prin1-to-string (nl-schedule-test--child file log))
                    nil program nil 'silent)
      (let ((status (call-process (expand-file-name invocation-name invocation-directory)
                                  nil nil nil "-Q" "--batch" "-L"
                                  (directory-file-name
                                   (file-name-directory (locate-library "nl-schedule")))
                                  "-l" program)))
        (should-not (equal status 0)))
      (should (equal (nl-schedule-test--file-string log) "call\n"))
      (should (string-match-p ":state sending" (nl-schedule-test--file-string file)))
      (dotimes (_ 2)
        (let ((s (nl-schedule-test--make
                  file :dispatch (lambda (_job done)
                                   (write-region "call\n" nil log t 'silent)
                                   (funcall done 'sent)))))
          (cl-incf nl-schedule-test--time (* 2 nl-schedule-test--minute))
          (nl-schedule-check s)
          (should (equal (nl-schedule-test--states s) '(failed)))
          (should (eq (plist-get (car (nl-schedule-list s)) :reason) 'uncertain))
          (nl-schedule-stop s)))
      (should (equal (nl-schedule-test--file-string log) "call\n")))))

(ert-deftest nl-schedule-test-payload-and-own-id ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s "a" (+ nl-schedule-test--time 1000) "own")))
      (should (equal (plist-get job :id) "own"))
      (should-error (nl-schedule-create s "b" (+ nl-schedule-test--time 1000) "own")
                    :type 'nl-schedule-invalid-data)
      (nl-schedule-cancel s "own")
      (let ((next (nl-schedule-set-payload s "own" "c")))
        (should (eq (plist-get next :state) 'cancelled))
        (should (equal (plist-get next :payload) "c"))
        (should (equal (plist-get next :updated) (plist-get job :updated))))
      (should-error (nl-schedule-set-payload s "none" "c")
                    :type 'nl-schedule-not-editable)
      (nl-schedule-stop s))))

(ert-deftest nl-schedule-test-import-and-export ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (now nl-schedule-test--time))
      (should-error (nl-schedule-import s nil) :type 'nl-schedule-error)
      (nl-schedule-stop s)
      (nl-schedule-import
       s (list (list :id "a" :due now :created now :updated now :state 'sending
                     :reason nil :waiting nil :payload "p")))
      (should (eq (plist-get (car (nl-schedule-export s)) :state) 'sending))
      (nl-schedule-start s)
      (should (equal (nl-schedule-test--states s) '(failed)))
      (should-not nl-schedule-test--sent)
      (nl-schedule-stop s)
      (delete-file file)
      (should-error (nl-schedule-export s) :type 'nl-schedule-damaged))))

(ert-deftest nl-schedule-test-a-failed-flush-fails-the-save ()
  (nl-schedule-test--with file
    (let* ((s (nl-schedule-test--make file))
           (job (nl-schedule-create s "a" (+ nl-schedule-test--time 1000)))
           (flushed nil))
      (let ((nl-schedule-sync-function
             (lambda (path) (push path flushed) nil)))
        (should-error (nl-schedule-send-now s (plist-get job :id))
                      :type 'file-error))
      (should flushed)
      (should-not nl-schedule-test--sent)
      (should (equal (nl-schedule-test--states s) '(pending)))
      (nl-schedule-stop s))))

(provide 'nl-schedule-test)
;;; nl-schedule-test.el ends here
