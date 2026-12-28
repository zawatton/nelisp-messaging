;;; nl-outbox.el --- Ordered outbox per conversation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nelisp-messaging contributors
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Items of one conversation are handed to the caller's sender one at a time,
;; in order, each at most once.  States: queued, sending, sent, failed,
;; uncertain, cancelled.  Nothing is stored on disk and nothing is retried.

;;; Code:

(require 'cl-lib)

(define-error 'nl-outbox-error "Outbox error")

(cl-defstruct (nl-outbox-entry (:constructor nl-outbox--entry-new) (:copier nil))
  id key payload deadline created state receipt reason done-function token)

(cl-defstruct (nl-outbox (:constructor nl-outbox--new) (:copier nil))
  send now set-timer cancel-timer changed on-error
  (table (make-hash-table :test 'equal))
  (pumping (make-hash-table :test 'equal))
  (serial 0) timer)

(cl-defun nl-outbox-make (&key send now set-timer cancel-timer changed on-error)
  "Return an empty outbox.
SEND takes an entry and a function to call once with `sent',
`uncertain' or anything else for a failure, and optionally a receipt.
NOW returns milliseconds.  SET-TIMER takes a delay in milliseconds and a
function and returns a handle for CANCEL-TIMER; both are needed only
for deadlines.  CHANGED receives the key and the entry after a change of
state, ON-ERROR an error object."
  (unless (and send now)
    (signal 'nl-outbox-error (list "sender and clock are required")))
  (nl-outbox--new :send send :now now :set-timer set-timer
                  :cancel-timer cancel-timer :changed changed :on-error on-error))

(defun nl-outbox--report (o err)
  (if (nl-outbox-on-error o)
      (funcall (nl-outbox-on-error o) err)
    (message "nl-outbox: %S" err)))

(defun nl-outbox--call (o fn &rest args)
  (when fn
    (condition-case err
        (apply fn args)
      (error (nl-outbox--report o err)))))

;;;; Lists

(defun nl-outbox-entries (o key)
  "Return the entries of conversation KEY that are kept, in send order."
  (copy-sequence (gethash key (nl-outbox-table o))))

(defun nl-outbox--live-p (entry)
  (memq (nl-outbox-entry-state entry) '(queued sending)))

(defun nl-outbox-busy (o key)
  "Non-nil if conversation KEY has an item queued or sending."
  (and (cl-some #'nl-outbox--live-p (gethash key (nl-outbox-table o))) t))

(defun nl-outbox--all-live (o)
  (let ((out nil))
    (maphash (lambda (_ list)
               (dolist (entry list)
                 (when (nl-outbox--live-p entry)
                   (push entry out))))
             (nl-outbox-table o))
    out))

(defun nl-outbox--remove (o entry)
  (let* ((key (nl-outbox-entry-key entry))
         (rest (remq entry (gethash key (nl-outbox-table o)))))
    (if rest
        (puthash key rest (nl-outbox-table o))
      (remhash key (nl-outbox-table o)))))

;;;; Transitions

(defun nl-outbox--changed (o entry)
  (nl-outbox--call o (nl-outbox-changed o) (nl-outbox-entry-key entry) entry))

(defun nl-outbox--end (o entry state reason &optional receipt)
  "Give ENTRY its final STATE.  Sent and cancelled entries are dropped."
  (setf (nl-outbox-entry-state entry) state
        (nl-outbox-entry-reason entry) reason
        (nl-outbox-entry-receipt entry) receipt
        (nl-outbox-entry-token entry) nil)
  (when (memq state '(sent cancelled))
    (nl-outbox--remove o entry))
  (nl-outbox--changed o entry)
  (nl-outbox--call o (nl-outbox-entry-done-function entry) entry))

(defun nl-outbox--expired-p (o entry)
  (let ((deadline (nl-outbox-entry-deadline entry)))
    (and deadline (>= (funcall (nl-outbox-now o)) deadline))))

(defun nl-outbox--arm (o)
  "Keep one timer for the earliest deadline."
  (when (nl-outbox-timer o)
    (funcall (nl-outbox-cancel-timer o) (nl-outbox-timer o))
    (setf (nl-outbox-timer o) nil))
  (let ((next nil))
    (dolist (entry (nl-outbox--all-live o))
      (let ((deadline (nl-outbox-entry-deadline entry)))
        (when (and deadline (or (not next) (< deadline next)))
          (setq next deadline))))
    (when next
      (setf (nl-outbox-timer o)
            (funcall (nl-outbox-set-timer o)
                     (max 0 (- next (funcall (nl-outbox-now o))))
                     (lambda ()
                       (setf (nl-outbox-timer o) nil)
                       (nl-outbox-check o)))))))

(defun nl-outbox--finish (o entry token outcome receipt)
  "Take the report of the sender for the attempt TOKEN, once."
  (when (and (eq (nl-outbox-entry-state entry) 'sending)
             (eq (nl-outbox-entry-token entry) token))
    (cond
     ((eq outcome 'sent) (nl-outbox--end o entry 'sent nil receipt))
     ((eq outcome 'uncertain) (nl-outbox--end o entry 'uncertain 'uncertain receipt))
     (t (nl-outbox--end o entry 'failed 'send-failed receipt)))
    (nl-outbox--pump o (nl-outbox-entry-key entry))
    (nl-outbox--arm o)))

(defun nl-outbox--start (o entry)
  (let ((token (list (nl-outbox-entry-id entry))))
    (setf (nl-outbox-entry-state entry) 'sending
          (nl-outbox-entry-token entry) token)
    (nl-outbox--changed o entry)
    (let ((done (lambda (outcome &optional receipt)
                  (nl-outbox--finish o entry token outcome receipt))))
      (condition-case err
          (funcall (nl-outbox-send o) entry done)
        (error
         ;; The error may have come after the item left.
         (nl-outbox--report o err)
         (funcall done 'uncertain))))))

(defun nl-outbox--pump (o key)
  "Hand over items of KEY while none is being sent.
A sender that reports at once returns into this loop, not into itself."
  (unless (gethash key (nl-outbox-pumping o))
    (puthash key t (nl-outbox-pumping o))
    (unwind-protect
        (let (entry)
          (while (and (not (cl-some (lambda (e) (eq (nl-outbox-entry-state e) 'sending))
                                    (gethash key (nl-outbox-table o))))
                      (setq entry (cl-find 'queued (gethash key (nl-outbox-table o))
                                           :key #'nl-outbox-entry-state)))
            (if (nl-outbox--expired-p o entry)
                (nl-outbox--end o entry 'failed 'expired)
              (nl-outbox--start o entry))))
      (remhash key (nl-outbox-pumping o)))))

(defun nl-outbox-check (o)
  "Apply passed deadlines: queued items fail, items being sent are uncertain."
  (let ((keys nil))
    (dolist (entry (nl-outbox--all-live o))
      (when (and (nl-outbox--live-p entry) (nl-outbox--expired-p o entry))
        (cl-pushnew (nl-outbox-entry-key entry) keys :test #'equal)
        (if (eq (nl-outbox-entry-state entry) 'queued)
            (nl-outbox--end o entry 'failed 'expired)
          (nl-outbox--end o entry 'uncertain 'timeout))))
    (dolist (key keys)
      (nl-outbox--pump o key))
    (nl-outbox--arm o)))

;;;; Public operations

(cl-defun nl-outbox-enqueue (o key payload &key deadline done)
  "Queue PAYLOAD for conversation KEY and return its entry.
It is handed to the sender at once when nothing else of KEY is.
DEADLINE, in milliseconds since the epoch, ends the wait: an item still
queued then fails, one being sent becomes uncertain.  DONE is called
once with the entry when its state is final.  Failed and uncertain
entries of KEY are forgotten."
  (when (and deadline (not (and (nl-outbox-set-timer o) (nl-outbox-cancel-timer o))))
    (signal 'nl-outbox-error (list "a deadline needs a timer")))
  (cl-incf (nl-outbox-serial o))
  (let ((entry (nl-outbox--entry-new
                :id (nl-outbox-serial o) :key key :payload payload
                :deadline deadline :created (funcall (nl-outbox-now o))
                :state 'queued :done-function done)))
    (puthash key
             (append (cl-remove-if-not #'nl-outbox--live-p
                                       (gethash key (nl-outbox-table o)))
                     (list entry))
             (nl-outbox-table o))
    (nl-outbox--changed o entry)
    (nl-outbox--pump o key)
    (nl-outbox--arm o)
    entry))

(defun nl-outbox-cancel (o id)
  "Cancel the queued item ID.  Return nil if it is not queued."
  (let ((entry (cl-find id (nl-outbox--all-live o) :key #'nl-outbox-entry-id)))
    (when (and entry (eq (nl-outbox-entry-state entry) 'queued))
      (nl-outbox--end o entry 'cancelled nil)
      (nl-outbox--arm o)
      t)))

(provide 'nl-outbox)
;;; nl-outbox.el ends here
