;;; -*- Mode: LISP; Package: :cl-user; BASE: 10; Syntax: ANSI-Common-Lisp; -*-
;;;
;;;   Time-stamp: <>
;;;   Touched: Fri May 23 14:30:13 2025 +0530 <enometh@net.meer>
;;;   Bugs-To: enometh@net.meer
;;;   Status: Experimental.  Do not redistribute
;;;   Copyright (C) 2025 Madhu.  All Rights Reserved.
;;;
;;; integrate GFICL-APP with Bordeaux Threads.

;;; mixin GFICL-APP:THREADED-EXECUTOR-MIXIN into your subclass of
;;; GFICL-APP:BASE-APP and you can use GFICL-APP:APPLY-IN-THREAD to
;;; schedule lisp thunks to run in the same thread that %glfw:init was
;;; called during the next GFICL-APP:UPDATE step.
;;;
;;; use GFICL-APP:LAUNCH to start the app in it's own thread and the
;;; macro GFICL-APP:IN-THREAD to schedule execution of forms within
;;; the current app's main thread., or use GFICL-APP:BASE-APP-BT which
;;; already does this for you.

(in-package "GFICL")

#+nil
(require 'bordeaux-threads)

(eval-when (:load-toplevel :compile-toplevel :execute)
  (mapcar (lambda (x)
	    (export (intern x "GFICL-APP") "GFICL-APP"))
	  '("THREADED-EXECUTOR-MIXIN"
	    "APPLY-IN-THREAD"
	    "LAUNCH"
	    "IN-THREAD"
	    "RESTART-PIPELINE"
	    "SHUTDOWN"
	    "BASE-APP-BT")))

(defclass gficl-app:threaded-executor-mixin ()
  ((main-thread :initform nil)
   (task-queue :initform nil)
   (task-queue-lock :initform (bt:make-lock))))

(defmethod gficl-app:start :before ((app gficl-app:threaded-executor-mixin)
				    &key &allow-other-keys)
  (with-slots (main-thread) app
    (setq main-thread (bt:current-thread))))

(defmethod gficl-app:update-fn :before ((app gficl-app:threaded-executor-mixin))
  (with-slots (task-queue-lock task-queue) app
    (bt:with-lock-held (task-queue-lock)
      (loop for thunk = (pop task-queue)
	    while thunk do
	    (restart-case (funcall thunk)
	      (cont ()
		;; XXX if you ABORT and don't exit via this CONT
		;; RESTART I *guarantee* your lisp will be hosed.
		:report "ignore the error encountered when executing task")
	      (blow-queue ()
		:test (lambda (c) (declare (ignore c)) (> (length task-queue) 0))
		:report "ignore the error encountered when executing task and clear the current task queue"
		(setq task-queue nil)))))))

(defmethod gficl-app:apply-in-thread ((app gficl-app:threaded-executor-mixin) func &rest args)
  (with-slots (main-thread) app
    (assert (bt:thread-alive-p main-thread)))
  (with-slots (task-queue-lock task-queue) app
    (bt:with-lock-held (task-queue-lock)
      (push (lambda () (apply func args)) task-queue))
    :scheduled))

(defmethod gficl-app:launch ((app gficl-app:threaded-executor-mixin) &rest args &key &allow-other-keys)
  (with-slots (main-thread) app
    (when (bt:threadp main-thread)
      (assert (not (bt:thread-alive-p main-thread)) nil
	  "gficl main-runner is running")))
  (let ((bt:*default-special-bindings*
	 `((gficl::*state* . ,gficl::*state*)
	   (gficl::*active-objects* . ,gficl::*active-objects*)
	   (gficl::*shader-warnings* . ,gficl::*shader-warnings*)
	   (gficl::*vao* . ,gficl::*vao*)
	   (cl-glfw3:*window* . ,cl-glfw3:*window*)
	   (gficl::*max-msaa-samples* . ,gficl::*max-msaa-samples*))))
    (bt:make-thread (lambda ()
		      (apply #'gficl-app:start app args))
		    :name (format nil "gficl-main-runner for ~A" app))))

;; ;madhu 251214 changed in-thread signature to always use the app
(defmacro gficl-app:in-thread (app &body body)
  (let ((app-var (gensym)))
    `(let ((,app-var ,app))
       (check-type ,app-var gficl-app:threaded-executor-mixin)
       (with-slots (main-thread) ,app-var
	 (assert (bt:thread-alive-p main-thread)))
       (gficl-app:apply-in-thread ,app-var (lambda () ,@body)))))

(defun gficl-app:shutdown (app)
  (gficl-app:in-thread app  (signal 'gficl-app:quit)))

(defun gficl-app:restart-pipeline (app)
  (gficl-app:in-thread app (signal 'gficl-app:restart-pipeline)))


(defclass gficl-app:base-app-bt
    (gficl-app:base-app gficl-app:threaded-executor-mixin)
  ())

(eval-when (:load-toplevel :compile-toplevel :execute)
  (export '(gficl-app::call-in-thread-sync
	    gficl-app::in-thread-sync
	    gficl-app::*call-in-thread-sync-timeout*
	    gficl-app::*call-in-thread-sync-break-on-errors*)
	  "GFICL-APP"))

;; ad-hoc mailbox implementation (after lem-project/lem-mailbox)
(defstruct (mailbox (:copier nil))
  (lock (bt:make-recursive-lock "Mailbox lock") :type 'bt:lock)
  (semaphore (bt:make-semaphore :name "Mailbox sem") :type 'bt:semaphore)
  (queue nil :type list))

(defun mailbox-send-message (mailbox message)
  (bt:with-recursive-lock-held ((mailbox-lock mailbox))
    (setf (mailbox-queue mailbox)
	  (nconc (mailbox-queue mailbox) (list message))))
  (bt:signal-semaphore (mailbox-semaphore mailbox)))

(defun mailbox-receive-message (mailbox &key timeout)
  (tagbody
     (or
      (bt:wait-on-semaphore (mailbox-semaphore mailbox) :timeout timeout)
      (return-from mailbox-receive-message (values nil nil)))
     (bt:with-recursive-lock-held ((mailbox-lock mailbox))
       (if (mailbox-queue mailbox)
	   (return-from mailbox-receive-message
	     (values (pop (mailbox-queue mailbox)) t))
	   (go :error)))
   :error
     (error "Mailbox ~S empty after WAIT-ON-SEMAPHORE."
	    mailbox)))

(defvar gficl-app:*call-in-thread-sync-break-on-errors* nil)
(defvar gficl-app:*call-in-thread-sync-timeout* 6)
(defun gficl-app:call-in-thread-sync (app func)
  (let ((mailbox (make-mailbox)))
    (gficl-app:in-thread app
      (let (result errorp error)
	 (unwind-protect
	      (prog nil
		 (handler-bind ((error (lambda (e)
					 (setq errorp t error e)
					 (if gficl-app:*call-in-thread-sync-break-on-errors*
					     nil
					     (go done)))))
		   (setq result (multiple-value-list (funcall func))))
		 done)
	   (mailbox-send-message mailbox (list result errorp error)))))
    (multiple-value-bind (result-values successp)
	(mailbox-receive-message mailbox :timeout gficl-app:*call-in-thread-sync-timeout*)
      (cond (successp (destructuring-bind (result-values errorp error) result-values
			(cond (errorp (error "CALL-IN-THREAD-SYNC failed with ~S ~A" error error))
			      (t (values-list result-values)))))
	    (t (error "CALL-IN-THREAD-SYNC timed out"))))))

(defmacro gficl-app:in-thread-sync (app &body body)
  `(gficl-app:call-in-thread-sync ,app (lambda () ,@body)))