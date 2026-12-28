;;; nl-schedule.el --- Durable store of future jobs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nelisp-messaging contributors
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Jobs with an opaque payload and a due time.  The clock, the timer and the
;; delivery function belong to the caller.  "sending" is written to disk before
;; delivery begins, so a job that may have been delivered before a crash is
;; reported as failed with reason `uncertain' and is never sent again by itself.
;; Times are integers in milliseconds since the epoch.

;;; Code:

(require 'cl-lib)

(define-error 'nl-schedule-error "Schedule error")
(define-error 'nl-schedule-unavailable "Scheduler is not running" 'nl-schedule-error)
(define-error 'nl-schedule-not-editable "Job cannot be changed" 'nl-schedule-error)
(define-error 'nl-schedule-invalid-due "Due time is not acceptable" 'nl-schedule-error)
(define-error 'nl-schedule-invalid-data "Payload cannot be stored" 'nl-schedule-error)
(define-error 'nl-schedule-blocked "Delivery is blocked" 'nl-schedule-error)
(define-error 'nl-schedule-damaged "State file is damaged" 'nl-schedule-error)

(defconst nl-schedule-grace (* 10 60 1000)
  "Default milliseconds after the due time within which a job is still sent.")
(defconst nl-schedule-retention (* 7 24 60 60 1000)
  "Default milliseconds a sent, cancelled or failed job is kept.")

(defconst nl-schedule--day (* 24 60 60 1000))
(defconst nl-schedule--states '(pending missed sending sent cancelled failed))

(cl-defstruct (nl-schedule (:constructor nl-schedule--new) (:copier nil))
  file now set-timer cancel-timer dispatch blocked notify changed removed
  on-error grace retention wake utc-offset
  items running timer (inflight (make-hash-table :test 'equal)) (serial 0))

(cl-defun nl-schedule-make (&key file now set-timer cancel-timer dispatch blocked
                                 notify changed removed on-error
                                 (grace nl-schedule-grace)
                                 (retention nl-schedule-retention)
                                 (wake 30000) (utc-offset 0))
  "Return a stopped scheduler keeping its jobs in FILE.
NOW returns the time in milliseconds.  SET-TIMER takes a delay in
milliseconds and a function and returns a handle for CANCEL-TIMER.
DISPATCH takes a job and a function to call once with `sent',
`uncertain' or anything else for a failure.  BLOCKED returns why a job
cannot be sent now, or nil.  NOTIFY receives jobs that became missed or
failed, CHANGED is called after every write, REMOVED receives pruned
jobs, ON-ERROR receives an error object.  GRACE, RETENTION and WAKE (the
longest timer delay) are milliseconds.  UTC-OFFSET, in seconds, sets the
calendar of the one year limit."
  (unless (and file now set-timer cancel-timer dispatch)
    (signal 'nl-schedule-error (list "file, clock, timer and dispatch are required")))
  (nl-schedule--new :file (expand-file-name file) :now now :set-timer set-timer
                    :cancel-timer cancel-timer :dispatch dispatch
                    :blocked blocked :notify notify :changed changed
                    :removed removed :on-error on-error :grace grace
                    :retention retention :wake wake :utc-offset utc-offset))

(defun nl-schedule--report (s err)
  (if (nl-schedule-on-error s)
      (funcall (nl-schedule-on-error s) err)
    (message "nl-schedule: %S" err)))

(defun nl-schedule--call (s fn &rest args)
  "Call the observer FN, reporting instead of passing on its errors."
  (when fn
    (condition-case err
        (apply fn args)
      (error (nl-schedule--report s err)))))

;;;; Due times

(defun nl-schedule--days (year month day)
  "Days from 1970-01-01 to YEAR-MONTH-DAY."
  (let* ((y (if (<= month 2) (1- year) year))
         (era (/ y 400))
         (yoe (- y (* era 400)))
         (doy (+ (/ (+ (* 153 (if (> month 2) (- month 3) (+ month 9))) 2) 5) (1- day)))
         (doe (+ (* yoe 365) (/ yoe 4) (- (/ yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun nl-schedule--civil (days)
  "Return (YEAR MONTH DAY) of DAYS after 1970-01-01."
  (let* ((z (+ days 719468))
         (era (/ z 146097))
         (doe (- z (* era 146097)))
         (yoe (/ (- doe (/ doe 1460) (- (/ doe 36524)) (/ doe 146096)) 365))
         (doy (- doe (- (+ (* 365 yoe) (/ yoe 4)) (/ yoe 100))))
         (mp (/ (+ (* 5 doy) 2) 153))
         (day (1+ (- doy (/ (+ (* 153 mp) 2) 5))))
         (month (if (< mp 10) (+ mp 3) (- mp 9))))
    (list (+ yoe (* era 400) (if (<= month 2) 1 0)) month day)))

(defun nl-schedule--year-later (time)
  "Return TIME, in milliseconds, one calendar year later."
  (let* ((days (/ time nl-schedule--day))
         (date (nl-schedule--civil days))
         (year (1+ (nth 0 date)))
         (month (nth 1 date))
         (next (if (= month 12)
                   (nl-schedule--days (1+ year) 1 1)
                 (nl-schedule--days year (1+ month) 1)))
         (length (- next (nl-schedule--days year month 1))))
    (+ (* (nl-schedule--days year month (min (nth 2 date) length)) nl-schedule--day)
       (% time nl-schedule--day))))

(defun nl-schedule--check-due (s due now)
  (let ((offset (* 1000 (nl-schedule-utc-offset s))))
    (unless (and (integerp due) (> due now)
                 (<= (+ due offset) (nl-schedule--year-later (+ now offset))))
      (signal 'nl-schedule-invalid-due (list due)))))

;;;; Storage

(defun nl-schedule--data-p (value depth)
  "Non-nil if VALUE is plain data; DEPTH bounds nesting and cycles."
  (cond ((< depth 0) nil)
        ((or (symbolp value) (numberp value)) t)
        ((stringp value)
         (or (multibyte-string-p value) (not (string-match-p "[^\000-\177]" value))))
        ((consp value)
         (let ((n 0))
           (while (and (consp value) (< n 100000)
                       (nl-schedule--data-p (car value) (1- depth)))
             (setq value (cdr value) n (1+ n)))
           (and (not (consp value)) (nl-schedule--data-p value (1- depth)))))
        ((vectorp value)
         (let ((ok t) (i 0))
           (while (and ok (< i (length value)))
             (setq ok (nl-schedule--data-p (aref value i) (1- depth)) i (1+ i)))
           ok))))

(defun nl-schedule--print (value)
  (let ((print-length nil)
        (print-level nil)
        (print-escape-newlines t))
    (prin1-to-string value)))

(defun nl-schedule--copy-data (value)
  "Return a copy of VALUE as it will read back, or signal."
  (let ((copy (and (nl-schedule--data-p value 100)
                   (condition-case nil
                       (car (read-from-string (nl-schedule--print value)))
                     (error nil)))))
    (unless (equal copy value)
      (signal 'nl-schedule-invalid-data nil))
    copy))

;;;; Durable writes

;; NeLisp's `write-region' opens, writes and closes without fsync, so the
;; calls are made here.  The numbers are those of Linux on x86_64.
(defun nl-schedule--syscall-fsync (path)
  "Flush the file or directory PATH to disk; non-nil on success."
  (let ((fd (nelisp--syscall-path-int 2 (expand-file-name path) 0))) ; open
    (and (>= fd 0)
         (unwind-protect (eql (syscall-direct 74 fd 0 0 0 0 0) 0) ; fsync
           (syscall-direct 3 fd 0 0 0 0 0)))))                    ; close

(defvar nl-schedule-sync-function
  (and (eq system-type 'gnu/linux)
       (fboundp 'nelisp--syscall-path-int)
       (fboundp 'syscall-direct)
       (string-prefix-p "x86_64" system-configuration)
       #'nl-schedule--syscall-fsync)
  "Function flushing a file or directory name to disk, or nil if none.
It returns non-nil on success.  It is nil on GNU Emacs, where
`write-region' flushes the file itself and a directory cannot be flushed.")

(defun nl-schedule-durable-p ()
  "Non-nil if a save flushes both the state file and its directory."
  (and nl-schedule-sync-function t))

(defun nl-schedule--sync (path)
  (when (and nl-schedule-sync-function
             (not (funcall nl-schedule-sync-function path)))
    (signal 'file-error (list "Cannot flush to disk" path))))

(defun nl-schedule--make-directory (dir)
  "Create DIR and missing parents, flushing each parent that gained an entry."
  (let ((missing nil)
        (next (directory-file-name dir)))
    (while (not (file-directory-p next))
      (push next missing)
      (setq next (directory-file-name (file-name-directory next))))
    (with-file-modes #o700 (make-directory dir t))
    (dolist (new missing)
      (nl-schedule--sync (file-name-directory new)))))

(defun nl-schedule--write (file items)
  "Replace FILE by ITEMS: a new file of mode 600, then rename.
The new file is flushed before the rename and the directory after it.
An error means the items may not be on disk."
  (let ((dir (file-name-directory file))
        (scratch (format "%s.%d-%06x.tmp" file (emacs-pid) (random #x1000000)))
        (done nil))
    (unless (file-directory-p dir)
      (nl-schedule--make-directory dir))
    (unwind-protect
        (let ((coding-system-for-write 'utf-8-unix)
              (write-region-inhibit-fsync nil))
          (with-file-modes #o600
            (write-region (concat (nl-schedule--print (cons 'nl-schedule-1 items)) "\n")
                          nil scratch nil 'silent nil 'excl))
          (set-file-modes scratch #o600)
          (nl-schedule--sync scratch)
          (rename-file scratch file t)
          (setq done t)
          (nl-schedule--sync dir))
      (unless done
        (condition-case nil (delete-file scratch) (file-error nil))))))

(defun nl-schedule--item-p (item)
  (and (consp item)
       (stringp (plist-get item :id))
       (integerp (plist-get item :due))
       (integerp (plist-get item :updated))
       (memq (plist-get item :state) nl-schedule--states)))

(defun nl-schedule--parse (text)
  "Return (ITEMS) for the file contents TEXT, or nil if it is damaged."
  (condition-case nil
      (let* ((read (read-from-string text))
             (form (car read))
             (ok (and (eq (car-safe form) 'nl-schedule-1)
                      (string-match-p "\\`[ \t\n]*\\'" (substring text (cdr read))))))
        (dolist (item (and ok (cdr form)))
          (unless (nl-schedule--item-p item)
            (setq ok nil)))
        (and ok (list (cdr form))))
    (error nil)))

(defun nl-schedule--load (s)
  "Return the stored jobs.  A damaged file is moved aside and reported."
  (let ((file (nl-schedule-file s)))
    (when (file-exists-p file)
      (let ((parsed (nl-schedule--parse
                     (with-temp-buffer
                       (let ((coding-system-for-read 'utf-8-unix))
                         (insert-file-contents file))
                       (buffer-string)))))
        (if parsed
            (car parsed)
          (let* ((base (format "%s.damaged-%d" file (funcall (nl-schedule-now s))))
                 (aside base)
                 (n 0))
            (while (file-exists-p aside)
              (setq n (1+ n) aside (format "%s-%d" base n)))
            (rename-file file aside)
            (set-file-modes aside #o600)
            (nl-schedule--report s (list 'nl-schedule-damaged file aside))
            nil))))))

;;;; Transitions

(defun nl-schedule--with (item &rest pairs)
  "Return a copy of ITEM with the properties PAIRS."
  (let ((copy (copy-sequence item)))
    (while pairs
      (setq copy (plist-put copy (pop pairs) (pop pairs))))
    copy))

(defun nl-schedule--result (item state now reason)
  (nl-schedule--with item :state state :reason reason :updated now :waiting nil))

(defun nl-schedule--find (s id)
  (cl-find id (nl-schedule-items s)
           :key (lambda (i) (plist-get i :id)) :test #'equal))

(defun nl-schedule--public (item)
  (and item (copy-tree item t)))

(defun nl-schedule--disarm (s)
  (when (nl-schedule-timer s)
    (funcall (nl-schedule-cancel-timer s) (nl-schedule-timer s))
    (setf (nl-schedule-timer s) nil)))

(defun nl-schedule--set-timer (s delay)
  (setf (nl-schedule-timer s)
        (funcall (nl-schedule-set-timer s) delay
                 (lambda ()
                   (setf (nl-schedule-timer s) nil)
                   (nl-schedule-check s)))))

(defun nl-schedule--arm (s)
  "Keep one timer: the earliest due job, at most `wake' away."
  (nl-schedule--disarm s)
  (when (and (nl-schedule-running s) (nl-schedule-items s))
    (let ((now (funcall (nl-schedule-now s)))
          (next nil))
      (dolist (item (nl-schedule-items s))
        (when (eq (plist-get item :state) 'pending)
          (let ((due (plist-get item :due)))
            (when (and (<= due now) (nl-schedule-blocked s)
                       (funcall (nl-schedule-blocked s) (nl-schedule--public item)))
              (setq due (+ due (nl-schedule-grace s) 1)))
            (setq next (if next (min next due) due)))))
      (nl-schedule--set-timer
       s (if next
             (max 0 (min (nl-schedule-wake s) (- next now)))
           (nl-schedule-wake s))))))

(defun nl-schedule--save (s items)
  "Write ITEMS; only then adopt them."
  (nl-schedule--write (nl-schedule-file s) items)
  (setf (nl-schedule-items s) items)
  (nl-schedule--arm s)
  (nl-schedule--call s (nl-schedule-changed s)))

(defun nl-schedule--replace (s item next &optional notice)
  (nl-schedule--save s (mapcar (lambda (i) (if (eq i item) next i))
                               (nl-schedule-items s)))
  (when notice
    (nl-schedule--call s (nl-schedule-notify s) (nl-schedule--public next)))
  next)

(defun nl-schedule--finish (s id token outcome)
  "Record OUTCOME of the delivery TOKEN of job ID, once."
  (when (and (nl-schedule-running s)
             (eq (gethash id (nl-schedule-inflight s)) token))
    (remhash id (nl-schedule-inflight s))
    (condition-case err
        (let ((item (nl-schedule--find s id))
              (sent (eq outcome 'sent)))
          (when (eq (plist-get item :state) 'sending)
            (nl-schedule--replace
             s item
             (nl-schedule--result item (if sent 'sent 'failed)
                                  (funcall (nl-schedule-now s))
                                  (cond (sent nil)
                                        ((eq outcome 'uncertain) 'uncertain)
                                        (t 'send-failed)))
             (not sent))))
      (error (nl-schedule--report s err)))))

(defun nl-schedule--fire (s item)
  (let* ((id (plist-get item :id))
         (sending (nl-schedule--result item 'sending (funcall (nl-schedule-now s)) nil))
         (token (list id)))
    ;; The write comes first: if it fails nothing is sent.
    (nl-schedule--replace s item sending)
    (puthash id token (nl-schedule-inflight s))
    (let ((done (lambda (outcome) (nl-schedule--finish s id token outcome))))
      (condition-case err
          (funcall (nl-schedule-dispatch s) (nl-schedule--public sending) done)
        (error
         (nl-schedule--report s err)
         (funcall done 'uncertain))))))

(defun nl-schedule--prune (s now)
  (let ((expired (cl-remove-if-not
                  (lambda (i)
                    (and (memq (plist-get i :state) '(sent cancelled failed))
                         (>= (- now (plist-get i :updated)) (nl-schedule-retention s))))
                  (nl-schedule-items s))))
    (when expired
      (nl-schedule--save s (cl-remove-if (lambda (i) (memq i expired))
                                         (nl-schedule-items s)))
      (dolist (item expired)
        (nl-schedule--call s (nl-schedule-removed s) (nl-schedule--public item))))))

(defun nl-schedule-check (s)
  "Send what is due and mark what is too late.  Called by the timer.
A caller may also call it after the machine wakes up."
  (when (nl-schedule-running s)
    (condition-case err
        (let ((now (funcall (nl-schedule-now s))))
          (nl-schedule--prune s now)
          (dolist (item (sort (cl-remove-if-not
                               (lambda (i) (and (eq (plist-get i :state) 'pending)
                                                (<= (plist-get i :due) now)))
                               (nl-schedule-items s))
                              (lambda (a b) (< (plist-get a :due) (plist-get b :due)))))
            ;; A callback may have changed or removed the job meanwhile.
            (when (memq item (nl-schedule-items s))
              (let ((reason (and (nl-schedule-blocked s)
                                 (funcall (nl-schedule-blocked s)
                                          (nl-schedule--public item)))))
                (cond
                 ((> (- now (plist-get item :due)) (nl-schedule-grace s))
                  (nl-schedule--replace
                   s item
                   (nl-schedule--result item 'missed now
                                        (or reason (plist-get item :waiting) 'late))
                   t))
                 ((not reason) (nl-schedule--fire s item))
                 ((not (equal (plist-get item :waiting) reason))
                  (nl-schedule--replace
                   s item (nl-schedule--with item :waiting reason)))))))
          (nl-schedule--arm s))
      (error
       (nl-schedule--disarm s)
       (nl-schedule--set-timer s (nl-schedule-wake s))
       (nl-schedule--report s err)))))

;;;; Public operations

(defun nl-schedule-start (s)
  "Load the jobs, settle interrupted deliveries and begin to send."
  (unless (nl-schedule-running s)
    (let* ((now (funcall (nl-schedule-now s)))
           (uncertain nil)
           (items (mapcar (lambda (item)
                            (if (not (eq (plist-get item :state) 'sending))
                                item
                              (let ((next (nl-schedule--result item 'failed now 'uncertain)))
                                (push next uncertain)
                                next)))
                          (nl-schedule--load s))))
      (when uncertain
        (nl-schedule--write (nl-schedule-file s) items))
      (clrhash (nl-schedule-inflight s))
      (setf (nl-schedule-items s) items
            (nl-schedule-running s) t)
      (nl-schedule--call s (nl-schedule-changed s))
      (dolist (item (nreverse uncertain))
        (nl-schedule--call s (nl-schedule-notify s) (nl-schedule--public item)))
      (nl-schedule-check s))))

(defun nl-schedule-stop (s)
  "Stop sending.  Outcomes reported afterwards are not recorded."
  (setf (nl-schedule-running s) nil)
  (nl-schedule--disarm s))

(defun nl-schedule-list (s)
  "Return the jobs of S, earliest due first."
  (mapcar #'nl-schedule--public
          (sort (copy-sequence (nl-schedule-items s))
                (lambda (a b) (< (plist-get a :due) (plist-get b :due))))))

(defun nl-schedule-get (s id)
  "Return the job ID of S, or nil."
  (nl-schedule--public (nl-schedule--find s id)))

(defun nl-schedule-create (s payload due &optional id)
  "Store a job sending PAYLOAD at DUE and return it.
ID, when given, is a string not used by another job."
  (unless (nl-schedule-running s)
    (signal 'nl-schedule-unavailable nil))
  (let ((now (funcall (nl-schedule-now s))))
    (when (and id (or (not (stringp id)) (nl-schedule--find s id)))
      (signal 'nl-schedule-invalid-data (list id)))
    (nl-schedule--check-due s due now)
    (while (or (not id) (nl-schedule--find s id))
      (cl-incf (nl-schedule-serial s))
      (setq id (format "%x-%x-%06x" now (nl-schedule-serial s) (random #x1000000))))
    (let ((item (list :id id :due due :created now :updated now :state 'pending
                      :reason nil :waiting nil
                      :payload (nl-schedule--copy-data payload))))
      (nl-schedule--save s (append (nl-schedule-items s) (list item)))
      (nl-schedule--public item))))

(defun nl-schedule--editable (s id states)
  (unless (nl-schedule-running s)
    (signal 'nl-schedule-unavailable nil))
  (let ((item (nl-schedule--find s id)))
    (unless (memq (plist-get item :state) states)
      (signal 'nl-schedule-not-editable (list id)))
    item))

(defun nl-schedule-update (s id &rest changes)
  "Change :payload or :due (CHANGES) of job ID and make it pending again."
  (let* ((item (nl-schedule--editable s id '(pending missed failed)))
         (now (funcall (nl-schedule-now s)))
         (due (or (plist-get changes :due) (plist-get item :due)))
         (payload (if (plist-member changes :payload)
                      (nl-schedule--copy-data (plist-get changes :payload))
                    (plist-get item :payload))))
    (nl-schedule--check-due s due now)
    (nl-schedule--public
     (nl-schedule--replace
      s item (nl-schedule--with (nl-schedule--result item 'pending now nil)
                                :due due :payload payload)))))

(defun nl-schedule-set-payload (s id payload)
  "Replace the payload of job ID without changing its state or times."
  (unless (nl-schedule-running s)
    (signal 'nl-schedule-unavailable nil))
  (let ((item (nl-schedule--find s id)))
    (unless item
      (signal 'nl-schedule-not-editable (list id)))
    (nl-schedule--public
     (nl-schedule--replace
      s item (nl-schedule--with item :payload (nl-schedule--copy-data payload))))))

(defun nl-schedule-import (s jobs)
  "Write JOBS, taken over from another store, to the file of stopped S.
Any jobs already in the file are replaced.  A job is a plist as returned
by `nl-schedule-list'.  A `sending' job is kept as such, so that
`nl-schedule-start' reports it as uncertain."
  (when (nl-schedule-running s)
    (signal 'nl-schedule-error (list "stop the scheduler before an import")))
  (let ((items (mapcar (lambda (job)
                         (unless (nl-schedule--item-p job)
                           (signal 'nl-schedule-invalid-data nil))
                         (nl-schedule--copy-data job))
                       jobs))
        (ids (make-hash-table :test 'equal)))
    (dolist (item items)
      (when (gethash (plist-get item :id) ids)
        (signal 'nl-schedule-invalid-data (list (plist-get item :id))))
      (puthash (plist-get item :id) t ids))
    (nl-schedule--write (nl-schedule-file s) items)
    (setf (nl-schedule-items s) nil)
    (length items)))

(defun nl-schedule-export (s)
  "Return the jobs in the file of S without starting or changing anything.
A missing or damaged file signals an error."
  (let ((file (nl-schedule-file s)))
    (unless (file-exists-p file)
      (signal 'nl-schedule-damaged (list file)))
    (let ((parsed (nl-schedule--parse
                   (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8-unix))
                       (insert-file-contents file))
                     (buffer-string)))))
      (unless parsed
        (signal 'nl-schedule-damaged (list file)))
      (car parsed))))

(defun nl-schedule-cancel (s id)
  "Cancel the pending or missed job ID."
  (let ((item (nl-schedule--editable s id '(pending missed))))
    (nl-schedule--public
     (nl-schedule--replace
      s item (nl-schedule--result item 'cancelled (funcall (nl-schedule-now s)) nil)))))

(defun nl-schedule-send-now (s id)
  "Deliver the pending or missed job ID now, unless it is blocked."
  (let* ((item (nl-schedule--editable s id '(pending missed)))
         (reason (and (nl-schedule-blocked s)
                      (funcall (nl-schedule-blocked s) (nl-schedule--public item)))))
    (when reason
      (signal 'nl-schedule-blocked (list reason)))
    (nl-schedule--fire s item)
    (nl-schedule-get s id)))

(provide 'nl-schedule)
;;; nl-schedule.el ends here
