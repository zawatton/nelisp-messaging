;;; nl-outbox-test.el --- Tests for nl-outbox  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-outbox)

(defvar nl-outbox-test--time 0)
(defvar nl-outbox-test--timer nil "(DELAY . FUNCTION) or nil.")
(defvar nl-outbox-test--calls nil "List of (PAYLOAD . DONE), newest first.")
(defvar nl-outbox-test--ended nil)

(defmacro nl-outbox-test--with (outbox &rest body)
  (declare (indent 1))
  `(let* ((nl-outbox-test--time 1000)
          (nl-outbox-test--timer nil)
          (nl-outbox-test--calls nil)
          (nl-outbox-test--ended nil)
          (,outbox (nl-outbox-test--make)))
     ,@body))

(defun nl-outbox-test--make (&rest options)
  (apply #'nl-outbox-make
         (append options
                 (list :send (lambda (entry done)
                               (push (cons (nl-outbox-entry-payload entry) done)
                                     nl-outbox-test--calls))
                       :now (lambda () nl-outbox-test--time)
                       :set-timer (lambda (delay fn)
                                    (setq nl-outbox-test--timer (cons delay fn)))
                       :cancel-timer (lambda (_) (setq nl-outbox-test--timer nil))))))

(defun nl-outbox-test--add (o key payload &rest options)
  (apply #'nl-outbox-enqueue o key payload
         :done (lambda (entry)
                 (push (list (nl-outbox-entry-payload entry) (nl-outbox-entry-state entry)
                             (nl-outbox-entry-reason entry))
                       nl-outbox-test--ended))
         options))

(defun nl-outbox-test--sent ()
  (mapcar #'car (reverse nl-outbox-test--calls)))

(defun nl-outbox-test--report (payload &rest args)
  (apply (cdr (assoc payload nl-outbox-test--calls)) args))

(defun nl-outbox-test--fire ()
  "Run the one shot timer."
  (let ((fn (cdr nl-outbox-test--timer)))
    (setq nl-outbox-test--timer nil)
    (funcall fn)))

(ert-deftest nl-outbox-test-order-per-conversation ()
  (nl-outbox-test--with o
    (let ((a (nl-outbox-test--add o "k" "a"))
          (b (nl-outbox-test--add o "k" "b")))
      (nl-outbox-test--add o "other" "c")
      (should (equal (nl-outbox-test--sent) '("a" "c")))
      (should (eq (nl-outbox-entry-state a) 'sending))
      (should (eq (nl-outbox-entry-state b) 'queued))
      (should (nl-outbox-busy o "k"))
      (nl-outbox-test--report "a" 'sent "receipt-1")
      (should (equal (nl-outbox-entry-receipt a) "receipt-1"))
      (should (equal (nl-outbox-test--sent) '("a" "c" "b")))
      (nl-outbox-test--report "b" 'uncertain)
      (should (equal (mapcar #'nl-outbox-entry-state (nl-outbox-entries o "k"))
                     '(uncertain)))
      (should-not (nl-outbox-busy o "k")))))

(ert-deftest nl-outbox-test-report-counts-once ()
  (nl-outbox-test--with o
    (let ((a (nl-outbox-test--add o "k" "a"))
          (b (nl-outbox-test--add o "k" "b")))
      (nl-outbox-test--report "a" 'sent)
      (nl-outbox-test--report "a" 'failed)
      (should (eq (nl-outbox-entry-state a) 'sent))
      (should (eq (nl-outbox-entry-state b) 'sending))
      (should (equal nl-outbox-test--ended '(("a" sent nil))))
      (should (equal (nl-outbox-test--sent) '("a" "b"))))))

(ert-deftest nl-outbox-test-failure-and-signal ()
  (let ((o (nl-outbox-make :send (lambda (entry done)
                                   (if (equal (nl-outbox-entry-payload entry) "boom")
                                       (error "boom")
                                     (funcall done 'other)))
                           :now (lambda () 0)
                           :on-error #'ignore)))
    (should (eq (nl-outbox-entry-state (nl-outbox-enqueue o "k" "boom")) 'uncertain))
    (should (eq (nl-outbox-entry-state (nl-outbox-enqueue o "k" "x")) 'failed))
    ;; The earlier failed entry is forgotten by the next item.
    (should (= (length (nl-outbox-entries o "k")) 1))))

(ert-deftest nl-outbox-test-synchronous-sender-does-not-recurse ()
  (let* ((hold t)
         (first nil)
         (count 0)
         (o (nl-outbox-make :send (lambda (_entry done)
                                    (cl-incf count)
                                    (if hold (setq first done) (funcall done 'sent)))
                            :now (lambda () 0))))
    (dotimes (i 500)
      (nl-outbox-enqueue o "k" i))
    (setq hold nil)
    (funcall first 'sent)
    (should (= count 500))
    (should-not (nl-outbox-entries o "k"))))

(ert-deftest nl-outbox-test-cancel-queued-only ()
  (nl-outbox-test--with o
    (let ((a (nl-outbox-test--add o "k" "a"))
          (b (nl-outbox-test--add o "k" "b")))
      (should-not (nl-outbox-cancel o (nl-outbox-entry-id a)))
      (should (nl-outbox-cancel o (nl-outbox-entry-id b)))
      (should-not (nl-outbox-cancel o (nl-outbox-entry-id b)))
      (nl-outbox-test--report "a" 'sent)
      (should (equal (nl-outbox-test--sent) '("a")))
      (should (eq (nl-outbox-entry-state b) 'cancelled)))))

(ert-deftest nl-outbox-test-deadlines ()
  (nl-outbox-test--with o
    (let ((a (nl-outbox-test--add o "k" "a" :deadline 5000))
          (b (nl-outbox-test--add o "k" "b" :deadline 3000)))
      (nl-outbox-test--add o "k" "c")
      (should (= (car nl-outbox-test--timer) 2000))
      (setq nl-outbox-test--time 3000)
      (nl-outbox-test--fire)
      (should (eq (nl-outbox-entry-state b) 'failed))
      (should (eq (nl-outbox-entry-state a) 'sending))
      (setq nl-outbox-test--time 5000)
      (nl-outbox-test--fire)
      (should (eq (nl-outbox-entry-state a) 'uncertain))
      (should (equal (nl-outbox-test--sent) '("a" "c")))
      (nl-outbox-test--report "a" 'sent)
      (should (eq (nl-outbox-entry-state a) 'uncertain))
      (should (equal (reverse nl-outbox-test--ended)
                     '(("b" failed expired) ("a" uncertain timeout))))
      (should-not nl-outbox-test--timer))))

(ert-deftest nl-outbox-test-expired-item-is-not-sent ()
  (nl-outbox-test--with o
    (nl-outbox-test--add o "k" "a")
    (let ((b (nl-outbox-test--add o "k" "b" :deadline 2000)))
      ;; The timer is late: the deadline is applied before handing over.
      (setq nl-outbox-test--time 2000)
      (nl-outbox-test--report "a" 'sent)
      (should (eq (nl-outbox-entry-reason b) 'expired))
      (should (equal (nl-outbox-test--sent) '("a"))))))

(provide 'nl-outbox-test)
;;; nl-outbox-test.el ends here
