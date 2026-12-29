;;;; definitions.lisp

(in-package :apprentice)


;;;; Standard Agent Loop


(defun standard-loop (prompt &rest options
		      &key (model *model*)
			(system-prompt *standard-prompt*)
			(tools *standard-tools*)
			(max-turns 50)
			(history nil)
			(on-tool-call nil)
			(on-token nil)
			(on-turn nil)
		      &allow-other-keys)
  (let ((opts (model-options options))
	(msgs (seed-messages system-prompt prompt history)))
    (loop repeat max-turns do
      (let ((turn (call-model-for-loop model msgs tools on-token opts)))
	(when (eq (turn-stop turn) :error)
	  (return (list (turn-text turn) msgs)))
	(setf msgs (append msgs (list turn)))
	(when on-turn
	  (ignore-errors (funcall on-turn turn msgs)))
	(if (turn-calls turn)
	    (setf msgs (append msgs (list (make-turn
					   :role :tool-results
					   :results (run-calls (turn-calls turn) tools on-tool-call)))))
	    (return (list (turn-text turn) msgs))))
	  finally (return (apply #'force-final-answer
				 model msgs max-turns :on-token on-token :on-turn on-turn opts)))))


;;;; Little Coder Agent Loop
;;;;
;;;; NOTE: Implementation based on https://github.com/itayinbarr/little-coder


(defun little-coder-loop (prompt &rest options
			  &key (model *model*)
			    (system *little-coder-prompt*)
			    (tools *little-coder-tools*)
			    (max-turns 20)
			    (history nil)
			    (on-tool-call nil)
			    (on-token nil)
			    (on-turn nil)
			  &allow-other-keys)
  (let ((opts (model-options options :thinking))
	(msgs (seed-messages system prompt history)))
    (loop repeat max-turns do
      (let ((turn (call-model-for-loop model msgs tools on-token (list* :thinking t opts))))
	(when (eq (turn-stop turn) :error)
	  (return (list (turn-text turn) msgs)))
	(setf msgs (append msgs (list turn)))
	(when on-turn
	  (ignore-errors (funcall on-turn turn msgs)))
	(cond
	  ;; Retry with thinking off, keeping the partial trace in
	  ;; context: the model keeps its work but must now commit.
	  ((eq (turn-stop turn) :overflow)
	   (format t "~&⋯ deliberation overflowed, retrying with thinking disabled~%")
	   (let ((retry (call-model-for-loop model msgs tools on-token (list* :thinking nil opts))))
	     (when (eq (turn-stop retry) :error)
	       (return (list (turn-text retry) msgs)))
	     (setf msgs (append msgs (list retry)))
	     (when on-turn
	       (ignore-errors (funcall on-turn retry msgs)))
	     (if (turn-calls retry)
		 (setf msgs (append msgs (list (make-turn
						:role :tool-results
						:results (run-calls (turn-calls retry) tools on-tool-call)))))
		 (return (list (turn-text retry) msgs)))))
	  ((turn-calls turn)
	   (setf msgs (append msgs (list (make-turn
					  :role :tool-results
					  :results (run-calls (turn-calls turn) tools on-tool-call))))))
	  (t (return (list (turn-text turn) msgs)))))
	  finally (return (apply #'force-final-answer
				 model msgs max-turns :thinking nil :on-token on-token :on-turn on-turn opts)))))


;;;; Apprentice Agent Loop
;;;;
;;;; The primary model cannot read or write files. It locates things with
;;;; search tools and delegates investigation and every change to
;;;; subagents, relying on their reports.


(defparameter *escalate-after* 10)

(defun apprentice-loop (prompt &rest options
			&key (model *model*)
			  (system-prompt *apprentice-prompt*)
			  (tools *apprentice-tools*)
			  (max-turns 50)
			  (history nil)
			  (max-parallel-calls 3)
			  (escalate-after *escalate-after*)
			  (on-tool-call nil)
			  (on-token nil)
			  (on-turn nil)
			&allow-other-keys)
  "The standard loop with one addition: once ESCALATE-AFTER subagent
   tasks have run, the primary is handed the standard tool kit."
  (let ((*max-parallel-calls* max-parallel-calls)
	(opts      (model-options options))
	(msgs      (seed-messages system-prompt prompt history))
	(escalated nil))
    (setf *subagent-calls* 0)
    (loop repeat max-turns do
      (let* ((escalate (>= *subagent-calls* escalate-after))
	     (kit      (if escalate *standard-tools* tools)))
	(when (and escalate (not escalated))
	  (setf escalated t)
	  (format t "~&⇧ ~a subagent tasks run: the standard tool kit is now available~%"
		  *subagent-calls*))
	(let ((turn (call-model-for-loop model msgs kit on-token opts)))
	  (when (eq (turn-stop turn) :error)
	    (return (list (turn-text turn) msgs)))
	  (setf msgs (append msgs (list turn)))
	  (when on-turn
	    (ignore-errors (funcall on-turn turn msgs)))
	  (if (turn-calls turn)
	      (setf msgs (append msgs (list (make-turn
					     :role :tool-results
					     :results (run-calls (turn-calls turn) kit on-tool-call)))))
	      (return (list (turn-text turn) msgs)))))
	  finally (return (apply #'force-final-answer
				 model msgs max-turns :on-token on-token :on-turn on-turn opts)))))
