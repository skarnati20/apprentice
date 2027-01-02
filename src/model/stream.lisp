;;;; stream.lisp
;;;;
;;;; Streaming HTTP/SSE transport and shared turn accumulator.
;;;; Provider decoders (MODEL-EVENT-FN) stay pure and callback-free: they map
;;;; (EVENT DATA) -> list of normalized events, while STREAM-MODEL owns the
;;;; curl subprocess, SSE framing, accumulation, and optional ON-EVENT delivery.

(in-package :apprentice)


;;;; Active Stream Cancellation


(defvar *active-stream-lock* (bt:make-lock "active-stream-lock"))
(defvar *active-stream-processes* nil
  "List of currently running streaming curl process-infos.")
(defvar *active-stream-process* nil
  "Most recently launched streaming curl process-info, if any.")
(defvar *on-stream-process-fn* nil
  "Optional dynamic callback (lambda (proc-or-nil)) invoked when STREAM-MODEL starts/stops a subprocess.")

(defun terminate-stream-process (proc)
  "Terminate a single streaming curl subprocess cleanly."
  (when proc
    (bt:with-lock-held (*active-stream-lock*)
      (setf *active-stream-processes* (remove proc *active-stream-processes* :test #'eq))
      (when (eq *active-stream-process* proc)
        (setf *active-stream-process* (first *active-stream-processes*))))
    (ignore-errors (uiop:terminate-process proc :urgent t))
    (ignore-errors (close (uiop:process-info-output proc)))
    (ignore-errors (close (uiop:process-info-error-output proc)))))

(defun close-active-stream ()
  "Terminate all active streaming curl subprocesses cleanly."
  (let ((procs nil))
    (bt:with-lock-held (*active-stream-lock*)
      (setf procs *active-stream-processes*
            *active-stream-processes* nil
            *active-stream-process* nil))
    (dolist (proc procs)
      (terminate-stream-process proc))))


;;;; Low-Level HTTP / SSE Reading


(defun read-stream-to-string (stream)
  "Drain all remaining characters from STREAM into a string."
  (with-output-to-string (out)
    (loop for line = (read-line stream nil nil)
	  while line
	  do (write-line (string-right-trim '(#\Return) line) out))))

(defun read-http-response-status (stream)
  "Consume HTTP status line and response headers from `curl -i` output on STREAM,
   skipping any 1xx interim responses. Returns integer HTTP status or NIL on EOF."
  (loop
    (let ((status-line (read-line stream nil nil)))
      (unless status-line
	(return nil))
      (let* ((trimmed (string-right-trim '(#\Return) status-line))
	     (sp1 (position #\Space trimmed))
	     (code (when sp1
		     (parse-integer trimmed :start (1+ sp1) :junk-allowed t))))
	(loop for hline = (read-line stream nil nil)
	      while hline
	      until (string= (string-right-trim '(#\Return) hline) ""))
	(unless (and code (<= 100 code 199))
	  (return code))))))

(defun strip-sse-value (line colon-pos)
  "Extract the field value after COLON-POS in an SSE line, stripping one optional leading space."
  (let ((start (1+ colon-pos)))
    (if (and (< start (length line)) (char= (char line start) #\Space))
	(subseq line (1+ start))
	(subseq line start))))

(defun read-sse-events (stream on-frame &key on-non-sse)
  "Read SSE frames from STREAM until EOF, invoking (ON-FRAME event-type payload)
   for each complete event and (ON-NON-SSE line) for non-SSE lines."
  (let ((event-type nil)
	(data-lines nil))
    (flet ((dispatch ()
	     (when data-lines
	       (funcall on-frame
			(or event-type "message")
			(format nil "~{~a~^~%~}" (nreverse data-lines))))
	     (setf event-type nil
		   data-lines nil)))
      (loop for raw-line = (read-line stream nil nil)
	    while raw-line
	    do (let ((line (string-right-trim '(#\Return) raw-line)))
		 (cond
		   ((string= line "")
		    (dispatch))
		   ((char= (char line 0) #\:)
		    nil)
		   (t
		    (let ((colon (position #\: line)))
		      (if colon
			  (let ((field (subseq line 0 colon))
				(val (strip-sse-value line colon)))
			    (cond
			      ((string= field "event") (setf event-type val))
			      ((string= field "data")  (push val data-lines))
			      ((or (string= field "id") (string= field "retry")) nil)
			      (t (when on-non-sse (funcall on-non-sse line)))))
			  (when on-non-sse (funcall on-non-sse line)))))))
	    finally (dispatch)))))

(defun decode-http-error-body (status body)
  (let* ((raw-decoded (decode-response body))
	 (decoded (if (and (consp raw-decoded)
			   (consp (first raw-decoded))
			   (consp (car (first raw-decoded))))
		      (first raw-decoded)
		      raw-decoded))
	 (err (s decoded "error"))
	 (msg (if err
		  (error-message err)
		  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) body)))
		    (if (plusp (length trimmed))
			trimmed
			(format nil "HTTP ~a" status))))))
    (make-turn :role :assistant :stop :error
	       :text (format nil "API error (~a): ~a" status msg))))


;;;; Normalized Event Helpers & Turn Accumulation


(defun usage-event-from-fields (&key input output cached reasoning)
  (when (or input output cached reasoning)
    (list :usage :input input :output output :cached cached :reasoning reasoning)))

(defun decode-tool-args-string (args-str)
  "Decode an accumulated JSON tool-argument string. Empty string decodes to NIL; invalid JSON to :MALFORMED."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or args-str ""))))
    (if (string= trimmed "")
	nil
	(handler-case (json:decode-json-from-string trimmed)
	  (error () :malformed)))))

(defun merge-usage (usage &key input output cached reasoning)
  "Merge non-NIL token counts into USAGE (creating one if NIL). Supports split usage events like Anthropic."
  (if (or input output cached reasoning)
      (let ((u (or usage (make-usage))))
	(when (numberp input)     (setf (usage-input-tokens u) input))
	(when (numberp output)    (setf (usage-output-tokens u) output))
	(when (numberp cached)    (setf (usage-cached-tokens u) cached))
	(when (numberp reasoning) (setf (usage-reasoning-tokens u) reasoning))
	u)
      usage))

(defun build-stream-raw-steps (thought-sigs text calls-with-sigs)
  "Reconstruct Gemini-compatible raw steps when thought/call signatures were streamed
   (Gemini Interactions omits STEPS from its final interaction.completed event)."
  (let ((has-sigs (or (plusp (hash-table-count thought-sigs))
		      (some #'cdr calls-with-sigs))))
    (when has-sigs
      (let ((steps nil))
	(dolist (idx (sort (loop for k being the hash-keys of thought-sigs
				 collect k)
			   #'<))
	  (push (j "type" "thought"
		   "signature" (gethash idx thought-sigs))
		steps))
	(when (and text (plusp (length text)))
	  (push (j "type" "model_output"
		   "content" (list (j "type" "text" "text" text)))
		steps))
	(dolist (pair calls-with-sigs)
	  (let ((call (car pair))
		(sig (cdr pair)))
	    (push (append (j "type" "function_call"
			     "id" (tool-call-id call)
			     "name" (tool-call-name call)
			     "arguments" (tool-call-args call))
			  (when sig (j "signature" sig)))
		  steps)))
	(nreverse steps)))))

(defun consume-sse-stream (model stream &key on-event)
  "Read SSE frames from STREAM, decode them with MODEL's EVENT-FN, notify ON-EVENT
   for each visible normalized event, and return the finalized TURN."
  (let ((text-buf (make-string-output-stream))
	(thinking-buf (make-string-output-stream))
	(tool-map (make-hash-table :test #'eql))
	(thought-sigs (make-hash-table :test #'eql))
	(usage nil)
	(raw-turn nil)
	(error-turn nil)
	(stop-hint nil)
	(saw-event nil)
	(event-count 0)
	(non-sse nil))
    (labels
	((emit (ev)
	   (when on-event
	     (funcall on-event ev)))
	 (ensure-tool-slot (idx)
	   (or (gethash idx tool-map)
	       (setf (gethash idx tool-map)
		     (list :id nil
			   :name ""
			   :args-buf (make-string-output-stream)
			   :args-json nil
			   :init-args nil
			   :signature nil))))
	 (record-event (ev)
	   (case (first ev)
	     (:seen
	      (setf saw-event t))
	     (:text
	      (let ((txt (second ev)))
		(when (and (stringp txt) (plusp (length txt)))
		  (setf saw-event t)
		  (write-string txt text-buf)
		  (emit ev))))
	     (:thinking
	      (let ((th (second ev)))
		(when (and (stringp th) (plusp (length th)))
		  (setf saw-event t)
		  (write-string th thinking-buf)
		  (emit ev))))
	     (:usage
	      (destructuring-bind (&key input output cached reasoning) (rest ev)
		(when (or input output cached reasoning)
		  (setf usage (merge-usage usage
					   :input input :output output
					   :cached cached :reasoning reasoning)
			saw-event t)
		  (emit ev))))
	     (:tool-call
	      (destructuring-bind (&key (index 0) id name name-delta args-delta args-json args signature)
		  (rest ev)
		(setf saw-event t)
		(let ((slot (ensure-tool-slot index)))
		  (when (and (stringp id) (plusp (length id)))
		    (setf (getf slot :id) id))
		  (when (and (stringp name) (plusp (length name)))
		    (setf (getf slot :name) name))
		  (when (and (stringp name-delta) (plusp (length name-delta)))
		    (setf (getf slot :name) (concatenate 'string (getf slot :name) name-delta)))
		  (when (and (stringp args-delta) (plusp (length args-delta)))
		    (write-string args-delta (getf slot :args-buf)))
		  (when (stringp args-json)
		    (setf (getf slot :args-json) args-json))
		  (when args
		    (setf (getf slot :init-args) args))
		  (when signature
		    (setf (getf slot :signature) signature))))
	      (emit ev))
	     (:thought-signature
	      (destructuring-bind (&key (index 0) signature) (rest ev)
		(when signature
		  (setf saw-event t
			(gethash index thought-sigs) signature))))
	     (:stop
	      (setf saw-event t
		    stop-hint (second ev))
	      (emit ev))
	     (:raw-turn
	      (let ((rt (second ev)))
		(setf saw-event t
		      raw-turn rt)
		(when (and rt (turn-usage rt))
		  (let ((u (turn-usage rt)))
		    (setf usage (merge-usage usage
					     :input (usage-input-tokens u)
					     :output (usage-output-tokens u)
					     :cached (usage-cached-tokens u)
					     :reasoning (usage-reasoning-tokens u)))))))
	     (:error
	      (setf error-turn
		    (make-turn :role :assistant :stop :error
			       :text (format nil "API error: ~a" (second ev))))
	      (emit ev))
	     (otherwise
	      (emit ev)))))
      (read-sse-events
       stream
       (lambda (ev-type payload)
	 (incf event-count)
	 (unless (or (string= payload "[DONE]") (string= payload ""))
	   (let ((decoded (handler-case (json:decode-json-from-string payload)
			    (error () nil))))
	     (when decoded
	       (dolist (ev (funcall (model-event-fn model) ev-type decoded))
		 (record-event ev))))))
       :on-non-sse (lambda (line) (push line non-sse)))
      (cond
	(error-turn
	 error-turn)
	((and (zerop event-count) non-sse (model-parse-fn model))
	 (let* ((raw-text (format nil "~{~a~^~%~}" (nreverse non-sse)))
		(turn (funcall (model-parse-fn model) (decode-response raw-text))))
	   (when (and (turn-text turn) (plusp (length (turn-text turn))))
	     (emit (list :text (turn-text turn))))
	   turn))
	(raw-turn
	 (let ((thinking (get-output-stream-string thinking-buf)))
	   (when (and (null (turn-usage raw-turn)) usage)
	     (setf (turn-usage raw-turn) usage))
	   (when (and (null (turn-thinking raw-turn)) (plusp (length thinking)))
	     (setf (turn-thinking raw-turn) thinking))
	   raw-turn))
	(t
	 (let* ((text (get-output-stream-string text-buf))
		(thinking (get-output-stream-string thinking-buf))
		(indices (sort (loop for k being the hash-keys of tool-map collect k) #'<))
		(calls-with-sigs
		  (mapcar (lambda (idx)
			    (let* ((slot (gethash idx tool-map))
				   (buf-str (get-output-stream-string (getf slot :args-buf)))
				   (args-str (or (getf slot :args-json) buf-str))
				   (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return)
							 (or args-str "")))
				   (args (if (plusp (length trimmed))
					     (decode-tool-args-string trimmed)
					     (getf slot :init-args))))
			      (cons (make-tool-call :id (getf slot :id)
						    :name (getf slot :name)
						    :args args)
				    (getf slot :signature))))
			  indices))
		(calls (mapcar #'car calls-with-sigs)))
	   (make-turn
	    :role :assistant
	    :raw (build-stream-raw-steps thought-sigs text calls-with-sigs)
	    :text (when (plusp (length text)) text)
	    :thinking (when (plusp (length thinking)) thinking)
	    :usage usage
	    :calls calls
	    :stop (cond
		    ((and (not saw-event) (null calls) (zerop (length text)))
		     :error)
		    ((member stop-hint '(:overflow :refusal))
		     stop-hint)
		    (calls
		     :tool-use)
		    (t
		     :end)))))))))


;;;; Streaming Model Call


(defun stream-model (model msgs tools &key on-event options)
  "Call MODEL with HTTP/SSE streaming on MSGS and TOOLS, invoking ON-EVENT for
   each visible normalized event (:TEXT, :THINKING, :USAGE, :TOOL-CALL, :STOP,
   :ERROR) and returning the finalized TURN."
  (let ((req-path nil)
	(proc nil)
	(out-stream nil)
	(err-stream nil))
    (flet ((fail-turn (err-turn)
	     (when on-event
	       (funcall on-event (list :error (turn-text err-turn))))
	     err-turn))
      (handler-case
	  (unwind-protect
	       (multiple-value-bind (endpoint headers json)
		   (funcall (model-request-fn model) msgs tools options :force-stream t)
		 (setf req-path
		       (uiop:with-temporary-file (:stream req-out :pathname p
						  :external-format :utf-8
						  :keep t)
			 (write-string json req-out)
			 p))
		 (let* ((has-accept (find "Accept" headers :key #'first :test #'string-equal))
			(argv (append (list "curl" "-sSN" "-i"
					    "--max-time" (princ-to-string *http-timeout*)
					    "-H" "Expect:")
				      (unless has-accept
					(list "-H" "Accept: text/event-stream"))
				      (curl-header-args headers)
				      (list "--data-binary"
					    (format nil "@~a" (uiop:native-namestring req-path))
					    endpoint))))
		   (setf proc (uiop:launch-program argv
						   :output :stream
						   :error-output :stream
						   :external-format :utf-8)
			 out-stream (uiop:process-info-output proc)
			 err-stream (uiop:process-info-error-output proc))
		   (bt:with-lock-held (*active-stream-lock*)
		     (push proc *active-stream-processes*)
		     (setf *active-stream-process* proc))
		   (when *on-stream-process-fn*
		     (ignore-errors (funcall *on-stream-process-fn* proc)))
		   (let ((status (read-http-response-status out-stream)))
		     (cond
		       ((null status)
			(let* ((err-text (string-trim '(#\Space #\Tab #\Newline #\Return)
						      (read-stream-to-string err-stream)))
			       (code (ignore-errors (uiop:wait-process proc))))
			  (fail-turn
			   (make-turn :role :assistant :stop :error
				      :text (format nil "Stream error~@[ (exit ~a)~]: ~a"
						    code
						    (if (plusp (length err-text))
							err-text
							"empty response"))))))
		       ((>= status 400)
			(fail-turn (decode-http-error-body status (read-stream-to-string out-stream))))
		       (t
			(consume-sse-stream model out-stream :on-event on-event))))))
	    (when proc
	      (bt:with-lock-held (*active-stream-lock*)
		(setf *active-stream-processes* (remove proc *active-stream-processes* :test #'eq))
		(when (eq *active-stream-process* proc)
		  (setf *active-stream-process* (first *active-stream-processes*))))
	      (when *on-stream-process-fn*
		(ignore-errors (funcall *on-stream-process-fn* nil))))
	    (when out-stream (ignore-errors (close out-stream)))
	    (when err-stream (ignore-errors (close err-stream)))
	    (when proc
	      (when (ignore-errors (uiop:process-alive-p proc))
		(ignore-errors (uiop:terminate-process proc :urgent t)))
	      (ignore-errors (uiop:wait-process proc)))
	    (when req-path
	      (ignore-errors (delete-file req-path))))
	(error (e)
	  (fail-turn (make-turn :role :assistant :stop :error
				:text (format nil "Stream error: ~a" e))))))))
