;;; nl-js-async.el --- generators, promises and async functions -*- lexical-binding: t; -*-

;; A generator state is [NEXT RECEIVED MODE HANDLERS YIELDED VALUE AWAIT
;; RUNNING DONE].  NEXT is the continuation to run, HANDLERS a stack of
;; (CATCH . FINALLY) entries of the enclosing try statements.

;;; Code:

(require 'nl-js-rt)
(require 'nl-js-def)
(require 'nl-js-lib)

(defvar nl-js--microtasks nil "FIFO of pending jobs, as (HEAD . TAIL).")
(defvar nl-js--generator-proto nil)
(defvar nl-js--async-generator-proto nil)
(defvar nl-js--promise-proto nil)

(defun nl-js--gen-state () (vector nil :undefined 'next nil nil :undefined nil nil nil nil))

(defun nl-js--gen-yield (gs value continuation await)
  (aset gs 0 continuation)
  (aset gs 4 t)
  (aset gs 5 value)
  (aset gs 6 await))

(defun nl-js--gen-received (gs)
  "Value sent into a resumed generator, or unwind for throw and return."
  (let ((mode (aref gs 2)) (v (aref gs 1)))
    (aset gs 2 'next)
    (cond ((eq mode 'next) v)
          ((eq mode 'throw) (nl-js--throw v))
          (t (nl-js--gen-return gs v) (throw 'nl-js--abort nil)))))

(defun nl-js--gen-finish (gs value)
  (aset gs 0 nil)
  (aset gs 3 nil)
  (aset gs 5 value)
  (aset gs 8 t))

(defun nl-js--gen-jump (gs depth target)
  "Leave handlers down to DEPTH, running finalizers, then continue at TARGET."
  (let ((done nil))
    (while (and (not done) (> (length (aref gs 3)) depth))
      (let ((entry (pop (aref gs 3))))
        (when (cdr entry)
          (setq done t)
          (aset gs 0 (lambda () (funcall (cdr entry) (lambda () (nl-js--gen-jump gs depth target))))))))
    (unless done (aset gs 0 target))))

(defun nl-js--gen-return (gs value)
  (nl-js--gen-jump gs 0 (lambda () (nl-js--gen-finish gs value))))

(defun nl-js--gen-raise (gs value)
  "Route the exception VALUE to the innermost handler; re-signal without one."
  (let ((entry (pop (aref gs 3))))
    (cond ((not entry) (nl-js--gen-finish gs :undefined) (nl-js--throw value))
          ((car entry) (aset gs 0 (lambda () (funcall (car entry) value))))
          (t (aset gs 0 (lambda () (funcall (cdr entry) (lambda () (nl-js--gen-raise gs value)))))))))

(defun nl-js--absent-method-p (method)
  "Non-nil if METHOD is nullish; signal TypeError if it cannot be called."
  (cond ((memq method '(nil :undefined :null)) t)
        ((nl-js--functionp method) nil)
        (t (nl-js--type-error "iterator method is not a function"))))

(defun nl-js--gen-delegate (gs value async done)
  "yield* over VALUE, then call DONE with the value the inner iterator returns.
ASYNC says the delegating generator is asynchronous."
  (let* ((method (and async (not (memq value '(:undefined :null)))
                      (nl-js--get value nl-js--sym-async-iterator)))
         (from-sync (and async (nl-js--absent-method-p method)))
         (plain (and (nl-js--array-iterable-p value) (or (not async) from-sync)))
         (it nil) (next nil) (step nil) (handle nil) (suspend nil) (await nil))
    (if plain
        (setq next (car (nl-js--iterator value)))
      (when (or (not async) from-sync)
        (setq method (and (not (memq value '(:undefined :null)))
                          (nl-js--get value nl-js--sym-iterator))))
      (unless (nl-js--functionp method) (nl-js--type-error "value is not iterable"))
      (setq it (funcall (nl-js--fnof method) value))
      (unless (nl-js--objectp it) (nl-js--type-error "iterator is not an object"))
      (setq next (nl-js--get it "next")))
    ;; Suspend for an await inside the delegation, then call K with the value.
    (setq await (lambda (v k)
                  (nl-js--gen-yield gs v (lambda () (funcall k (nl-js--gen-received gs))) t)))
    (setq suspend (lambda (v)
                    (nl-js--gen-yield
                     gs v
                     (lambda ()
                       (let ((mode (aref gs 2)) (sent (aref gs 1)))
                         (aset gs 2 'next)
                         (funcall step mode sent)))
                     nil)))
    (setq handle
          (lambda (mode r)
            (unless (nl-js--objectp r) (nl-js--type-error "iterator result is not an object"))
            (let ((finished (nl-js--truthy (nl-js--get r "done")))
                  (v (nl-js--get r "value")))
              (let ((go (lambda (v)
                          (cond ((not finished) (funcall suspend v))
                                ((eq mode 'return) (nl-js--gen-return gs v))
                                (t (funcall done v))))))
                (if from-sync (funcall await v go) (funcall go v))))))
    (setq step
          (lambda (mode sent)
            (cond
             (plain
              (cond ((eq mode 'return) (nl-js--gen-return gs sent))
                    ((eq mode 'throw) (nl-js--type-error "iterator has no throw method"))
                    (t (let ((v (funcall next)))
                         (cond ((eq v nl-js--done) (funcall done :undefined))
                               (from-sync (funcall await v suspend))
                               (t (funcall suspend v)))))))
             (t
              (let ((fn (cond ((eq mode 'next) next)
                              ((eq mode 'throw) (nl-js--get it "throw"))
                              (t (nl-js--get it "return")))))
                (cond
                 ((nl-js--functionp fn)
                  (let ((r (funcall (nl-js--fnof fn) it sent)))
                    (if (and async (not from-sync))
                        (funcall await r (lambda (r) (funcall handle mode r)))
                      (funcall handle mode r))))
                 ((eq mode 'return) (nl-js--gen-return gs sent))
                 (t (let ((ret (nl-js--get it "return")))
                      (when (nl-js--functionp ret) (funcall (nl-js--fnof ret) it))
                      (nl-js--type-error "iterator has no throw method")))))))))
    (funcall step 'next :undefined)))

(defun nl-js--gen-run (gs mode value)
  "Resume GS until it yields or finishes."
  (when (aref gs 7) (nl-js--type-error "Generator is already running"))
  (aset gs 1 value)
  (aset gs 2 mode)
  (aset gs 4 nil)
  (aset gs 7 t)
  (unwind-protect
      (while (and (aref gs 0) (not (aref gs 4)))
        (let ((k (aref gs 0)))
          (aset gs 0 nil)
          (condition-case err
              (catch 'nl-js--abort (funcall k))
            ((nl-js-error error) (nl-js--gen-raise gs (nl-js--exception err))))))
    (aset gs 7 nil)))

(defun nl-js--gen-resume (gs mode value)
  "One next, throw or return call; return (VALUE . DONE)."
  (cond
   ((or (aref gs 8) (and (not (eq mode 'next)) (not (aref gs 9))))
    (aset gs 8 t)
    (cond ((eq mode 'throw) (nl-js--throw value))
          ((eq mode 'return) (cons value t))
          (t (cons :undefined t))))
   (t
    (aset gs 9 t)
    (nl-js--gen-run gs mode value)
    (cond ((aref gs 4) (cons (aref gs 5) nil))
          (t (aset gs 8 t) (cons (aref gs 5) t))))))

(defun nl-js--async-function (f)
  "Give the async function F its prototype."
  (aset f 2 (aref nl-js--function-kinds 1))
  f)

(defun nl-js--generator-function (body name length async)
  "A generator function.  BODY returns a new generator state."
  (let* ((f nil)
         (fn (lambda (this &rest args)
               (let ((gs (apply body this args))
                     (proto (nl-js--get f "prototype")))
                 (nl-js--generator-object gs async (if (nl-js--objectp proto) proto
                                                     (if async nl-js--async-generator-proto nl-js--generator-proto)))))))
    (setq f (nl-js--closure fn name length))
    (aset f 2 (aref nl-js--function-kinds (if async 2 0)))
    (nl-js--define f "prototype"
                   (nl-js--make (if async nl-js--async-generator-proto nl-js--generator-proto) 'Object)
                   t nil nil)
    f))

(defun nl-js--generator-object (gs async proto)
  (let ((o (nl-js--make proto 'Generator)))
    (aset o 6 (if async (vector gs nil nil) gs))
    o))

;;;; Microtasks

(defun nl-js--enqueue (job)
  (let ((cell (list job)))
    (if (car nl-js--microtasks)
        (progn (setcdr (cdr nl-js--microtasks) cell) (setcdr nl-js--microtasks cell))
      (setcar nl-js--microtasks cell)
      (setcdr nl-js--microtasks cell))))

(defun nl-js--run-microtasks ()
  (while (car nl-js--microtasks)
    (let ((job (car (car nl-js--microtasks))))
      (setcar nl-js--microtasks (cdr (car nl-js--microtasks)))
      (nl-js--tick)
      (funcall job))))

;;;; Promises

;; The DATA slot of a promise is [STATE VALUE REACTIONS].
(defun nl-js--new-promise (&optional proto)
  (let ((p (nl-js--make (or proto nl-js--promise-proto) 'Promise)))
    (aset p 6 (vector 'pending :undefined nil))
    p))

(defun nl-js--promisep (v) (and (nl-js--objectp v) (eq (aref v 3) 'Promise) (vectorp (aref v 6))))

(defun nl-js--settle (p state value)
  (let ((d (aref p 6)))
    (when (eq (aref d 0) 'pending)
      (aset d 0 state)
      (aset d 1 value)
      (dolist (r (nreverse (aref d 2)))
        (nl-js--enqueue (lambda () (funcall r state value))))
      (aset d 2 nil))))

(defun nl-js--reaction (p fn)
  "Call FN with STATE and VALUE once promise P settles."
  (let ((d (aref p 6)))
    (if (eq (aref d 0) 'pending) (push fn (aref d 2))
      (let ((state (aref d 0)) (value (aref d 1)))
        (nl-js--enqueue (lambda () (funcall fn state value)))))))

(defun nl-js--resolvers (p)
  "Return (RESOLVE . REJECT) Lisp functions for promise P."
  (let ((used nil))
    (cons (lambda (v)
            (unless used
              (setq used t)
              (cond
               ((eq v p) (nl-js--settle p 'rejected (nl-js--make-error "TypeError" "Chaining cycle detected for promise")))
               ((not (nl-js--objectp v)) (nl-js--settle p 'fulfilled v))
               (t (condition-case err
                      (let ((then (nl-js--get v "then")))
                        (if (not (nl-js--functionp then)) (nl-js--settle p 'fulfilled v)
                          (nl-js--enqueue
                           (lambda ()
                             (let ((r (nl-js--resolvers p)))
                               (condition-case err
                                   (funcall (aref then 4) v
                                            (nl-js--closure (nl-js--lambda (_ x) (funcall (car r) x)) "" 1)
                                            (nl-js--closure (nl-js--lambda (_ x) (funcall (cdr r) x)) "" 1))
                                 ((nl-js-error error) (funcall (cdr r) (nl-js--exception err)))))))))
                    ((nl-js-error error) (nl-js--settle p 'rejected (nl-js--exception err))))))))
          (lambda (v)
            (unless used
              (setq used t)
              (nl-js--settle p 'rejected v))))))

(defun nl-js--resolved (v)
  "A promise resolved with V."
  (if (nl-js--promisep v) v
    (let ((p (nl-js--new-promise)))
      (funcall (car (nl-js--resolvers p)) v)
      p)))

(defun nl-js--then (p on-ok on-fail)
  "Chain Lisp or nil handlers onto promise P and return the derived promise."
  (let* ((q (nl-js--new-promise))
         (r (nl-js--resolvers q)))
    (nl-js--reaction
     p (lambda (state value)
         (let ((h (if (eq state 'fulfilled) on-ok on-fail)))
           (if h
               (condition-case err
                   (funcall (car r) (funcall h value))
                 ((nl-js-error error) (funcall (cdr r) (nl-js--exception err))))
             (funcall (if (eq state 'fulfilled) (car r) (cdr r)) value)))))
    q))

(defun nl-js--js-handler (f)
  (and (nl-js--functionp f) (lambda (v) (funcall (aref f 4) :undefined v))))

(defun nl-js--async-run (body)
  "Start an async function whose BODY returns a generator state."
  (let* ((p (nl-js--new-promise))
         (r (nl-js--resolvers p)))
    (condition-case err
        (let ((gs (funcall body)))
          (nl-js--async-step gs 'next :undefined r))
      ((nl-js-error error) (funcall (cdr r) (nl-js--exception err))))
    p))

(defun nl-js--async-step (gs mode value resolvers)
  (condition-case err
      (progn
        (nl-js--gen-run gs mode value)
        (if (aref gs 4)
            (let ((awaited (nl-js--resolved (aref gs 5))))
              (nl-js--reaction awaited
                               (lambda (state v)
                                 (nl-js--async-step gs (if (eq state 'fulfilled) 'next 'throw) v resolvers))))
          (funcall (car resolvers) (aref gs 5))))
    ((nl-js-error error) (funcall (cdr resolvers) (nl-js--exception err)))))

;;;; Async generators

;; DATA is [STATE QUEUE BUSY].
(defun nl-js--agen-request (o mode value)
  (let* ((p (nl-js--new-promise))
         (d (aref o 6)))
    (aset d 1 (nconc (aref d 1) (list (list mode value (nl-js--resolvers p)))))
    (unless (aref d 2) (nl-js--agen-next d))
    p))

(defun nl-js--agen-next (d)
  (when (aref d 1)
    (aset d 2 t)
    (pcase-let* ((`(,mode ,value ,r) (car (aref d 1)))
                 (gs (aref d 0)))
      (if (or (aref gs 8) (and (not (eq mode 'next)) (not (aref gs 9))))
          (progn (aset gs 8 t)
                 (nl-js--agen-settle d r (if (eq mode 'throw) 'throw 'done) (if (eq mode 'next) :undefined value)))
        (aset gs 9 t)
        (nl-js--agen-step d mode value r)))))

(defun nl-js--agen-step (d mode value r)
  (let ((gs (aref d 0)))
    (condition-case err
        (progn
          (nl-js--gen-run gs mode value)
          (cond ((not (aref gs 4)) (aset gs 8 t) (nl-js--agen-settle d r 'done (aref gs 5)))
                ((aref gs 6)
                 (nl-js--reaction (nl-js--resolved (aref gs 5))
                                  (lambda (state v) (nl-js--agen-step d (if (eq state 'fulfilled) 'next 'throw) v r))))
                ((and (nl-js--objectp (aref gs 5)) (nl-js--functionp (nl-js--get (aref gs 5) "then")))
                 ;; `yield' in an async generator awaits its operand.
                 (nl-js--reaction (nl-js--resolved (aref gs 5))
                                  (lambda (state v)
                                    (if (eq state 'fulfilled) (nl-js--agen-settle d r 'yield v)
                                      (nl-js--agen-step d 'throw v r)))))
                (t (nl-js--agen-settle d r 'yield (aref gs 5)))))
      ((nl-js-error error) (aset gs 8 t) (nl-js--agen-settle d r 'throw (nl-js--exception err))))))

(defun nl-js--agen-settle (d r kind value)
  (if (eq kind 'throw) (funcall (cdr r) value)
    (funcall (car r) (nl-js--iter-result value (eq kind 'done))))
  (aset d 1 (cdr (aref d 1)))
  (aset d 2 nil)
  (nl-js--agen-next d))

;;;; Installation

(defun nl-js--init-generators ()
  (setq nl-js--generator-proto (nl-js--make nl-js--iterator-proto 'Object)
        nl-js--async-generator-proto (nl-js--new-object))
  (dolist (spec '(("next" next) ("return" return) ("throw" throw)))
    (pcase-let ((`(,name ,mode) spec))
      (nl-js--builtin
       nl-js--generator-proto name
       (nl-js--lambda (this v)
         (unless (and (nl-js--objectp this) (eq (aref this 3) 'Generator) (vectorp (aref this 6)))
           (nl-js--type-error "not a generator"))
         (let ((r (nl-js--gen-resume (aref this 6) mode v)))
           (nl-js--iter-result (car r) (cdr r))))
       1)
      (nl-js--builtin nl-js--async-generator-proto name
                      (nl-js--lambda (this v) (nl-js--agen-request this mode v))
                      1)))
  (nl-js--builtin nl-js--async-generator-proto nl-js--sym-async-iterator
                  (nl-js--lambda (this) this) 0))

(defun nl-js--init-promise (g)
  (setq nl-js--promise-proto (nl-js--new-object))
  (let* ((pp nl-js--promise-proto)
         (construct
          (lambda (nt &optional executor &rest _)
            (unless (nl-js--functionp executor) (nl-js--type-error "Promise resolver is not a function"))
            (let* ((p (nl-js--new-promise (nl-js--proto-for nt pp)))
                   (r (nl-js--resolvers p)))
              (condition-case err
                  (funcall (aref executor 4) :undefined
                           (nl-js--closure (nl-js--lambda (_ v) (funcall (car r) v)) "" 1)
                           (nl-js--closure (nl-js--lambda (_ v) (funcall (cdr r) v)) "" 1))
                ((nl-js-error error) (funcall (cdr r) (nl-js--exception err))))
              p)))
         (ctor (nl-js--constructor g "Promise" 1 pp
                                   (lambda (&rest _) (nl-js--type-error "Promise constructor cannot be invoked without 'new'"))
                                   construct)))
    (nl-js--defn pp "then" 2 (this ok fail)
      (unless (nl-js--promisep this) (nl-js--type-error "then called on a non-promise"))
      (nl-js--then this (nl-js--js-handler ok) (nl-js--js-handler fail)))
    (nl-js--defn pp "catch" 1 (this fail)
      (funcall (nl-js--method this "then") this :undefined fail))
    (nl-js--defn pp "finally" 1 (this f)
      (if (not (nl-js--functionp f))
          (funcall (nl-js--method this "then") this f f)
        (nl-js--then this
                     (lambda (v) (nl-js--then (nl-js--resolved (funcall (aref f 4) :undefined)) (lambda (_) v) nil))
                     (lambda (e) (nl-js--then (nl-js--resolved (funcall (aref f 4) :undefined)) (lambda (_) (nl-js--throw e)) nil)))))
    (nl-js--defn ctor "resolve" 1 (_ v) (nl-js--resolved v))
    (nl-js--defn ctor "reject" 1 (_ v)
      (let ((p (nl-js--new-promise))) (nl-js--settle p 'rejected v) p))
    (dolist (kind '("all" "allSettled" "any" "race"))
      (nl-js--builtin ctor kind (nl-js--lambda (_ items) (nl-js--combine kind items)) 1))))

(defun nl-js--combine-one (kind r values left index finish)
  "The reaction of element INDEX in a promise combinator of KIND."
  (lambda (state v)
    (let ((ok (eq state 'fulfilled)) (store :undefined) (count t))
      (cond ((equal kind "race") (setq count nil) (funcall (if ok (car r) (cdr r)) v))
            ((equal kind "all") (if ok (setq store v) (setq count nil) (funcall (cdr r) v)))
            ((equal kind "any") (if ok (progn (setq count nil) (funcall (car r) v)) (setq store v)))
            (t (setq store (nl-js--obj "status" (symbol-name state) (if ok "value" "reason") v))))
      (when count
        (aset values index store)
        (aset left 0 (1- (aref left 0)))
        (when (= (aref left 0) 0) (funcall finish))))))

(defun nl-js--combine-finish (kind r values)
  (lambda ()
    (cond ((equal kind "any")
           (let ((e (nl-js--make-error "AggregateError" "All promises were rejected")))
             (nl-js--define e "errors" (nl-js--array (append values nil)) t nil t)
             (funcall (cdr r) e)))
          ((not (equal kind "race")) (funcall (car r) (nl-js--array (append values nil)))))))

(defun nl-js--combine (kind items)
  (let* ((p (nl-js--new-promise))
         (r (nl-js--resolvers p)))
    (condition-case err
        (let* ((list (nl-js--iterate-list items))
               (count (length list))
               ;; Shared with the reactions in cells: the byte compiler of
               ;; NeLisp loses a captured variable that one of them assigns.
               (left (vector count))
               (values (make-vector count :undefined))
               (finish (nl-js--combine-finish kind r values))
               (i 0))
          (when (= count 0) (funcall finish))
          (dolist (item list)
            (nl-js--reaction (nl-js--resolved item)
                             (nl-js--combine-one kind r values left i finish))
            (setq i (1+ i))))
      ((nl-js-error error) (funcall (cdr r) (nl-js--exception err))))
    p))

(defun nl-js--iter-done-p (result)
  (unless (nl-js--objectp result) (nl-js--type-error "iterator result is not an object"))
  (nl-js--truthy (nl-js--get result "done")))

(defun nl-js--async-iterator (v)
  "The function returning what `for await' awaits for each step over V."
  (let ((m (and (not (memq v '(:undefined :null))) (nl-js--get v nl-js--sym-async-iterator))))
    (if (not (nl-js--absent-method-p m))
        (let* ((it (funcall (aref m 4) v))
               (next (progn (unless (nl-js--objectp it) (nl-js--type-error "iterator is not an object"))
                            (nl-js--get it "next"))))
          (lambda () (funcall (nl-js--fnof next) it)))
      (let ((next (car (nl-js--iterator v))))
        (lambda ()
          (let ((value (funcall next)))
            (if (eq value nl-js--done) (nl-js--iter-result :undefined t)
              (let* ((p (nl-js--new-promise))
                     (r (nl-js--resolvers p)))
                (nl-js--reaction (nl-js--resolved value) (nl-js--async-wrap r))
                p))))))))

(defun nl-js--async-wrap (r)
  (lambda (state v)
    (if (eq state 'fulfilled) (funcall (car r) (nl-js--iter-result v nil))
      (funcall (cdr r) v))))

(provide 'nl-js-async)
;;; nl-js-async.el ends here
