;;;; model-stream.lisp
;;;;
;;;; Pull-based streaming transport and pure per-event SSE decoders.
;;;; Decouples wire decoding from callers: neither DEFMODEL nor any
;;;; provider decoder accepts callbacks such as ON-TOKEN.

(in-package :apprentice)


;;;; Stream Handle & Lifecycle


(defvar *active-stream-process* nil
  "Currently running streaming curl process-info, if any, so out-of-band cancellation can terminate it.")

(defstruct model-stream
  model
  proc
  out-stream
  err-stream
  req-path
  (eof-p nil)
  (closed-p nil)
  ;; Buffered normalized events waiting to be pulled by READ-MODEL-EVENT
  (pending-events nil)
  ;; Shared turn accumulator state
  (text-buf (make-string-output-stream))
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

(defun close-active-stream ()
  "Terminate any active streaming curl subprocess cleanly."
  (let ((proc *active-stream-process*))
    (when proc
      (setf *active-stream-process* nil)
      (ignore-errors (uiop:terminate-process proc :urgent t))
      (ignore-errors (close (uiop:process-info-output proc)))
      (ignore-errors (close (uiop:process-info-error-output proc))))))

(defun close-model-stream (ms)
  "Close MS's streams, terminate its curl subprocess if still alive, and remove its temp request file."
  (when (and ms (not (model-stream-closed-p ms)))
    (setf (model-stream-closed-p ms) t
	  (model-stream-eof-p ms) t)
    (let ((proc (model-stream-proc ms))
	  (out (model-stream-out-stream ms))
	  (err (model-stream-err-stream ms))
	  (path (model-stream-req-path ms)))
      (when (and proc (eq *active-stream-process* proc))
	(setf *active-stream-process* nil))
      (when out (ignore-errors (close out)))
      (when err (ignore-errors (close err)))
      (when proc
	(when (ignore-errors (uiop:process-alive-p proc))
	  (ignore-errors (uiop:terminate-process proc :urgent t)))
	(ignore-errors (uiop:wait-process proc)))
      (when path
	(ignore-errors (delete-file path))
	(setf (model-stream-req-path ms) nil)))))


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

(defun read-next-sse-event (ms)
  "Read from MS until one complete SSE event is assembled, or EOF is reached.
   Returns (values event-type payload-string) or (values nil nil) on EOF."
  (let ((stream (model-stream-out-stream ms))
	(event-type nil)
	(data-lines nil))
    (when (or (null stream) (model-stream-eof-p ms))
      (return-from read-next-sse-event (values nil nil)))
    (loop for raw-line = (read-line stream nil nil)
	  do (cond
	       ((null raw-line)
		(setf (model-stream-eof-p ms) t)
		(if data-lines
		    (return (values (or event-type "message")
				    (format nil "~{~a~^~%~}" (nreverse data-lines))))
		    (return (values nil nil))))
	       (t
		(let ((line (string-right-trim '(#\Return) raw-line)))
		  (cond
		    ((string= line "")
		     (when data-lines
		       (return (values (or event-type "message")
				       (format nil "~{~a~^~%~}" (nreverse data-lines))))))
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
			       (t (push line (model-stream-non-sse ms)))))
			   (push line (model-stream-non-sse ms))))))))))))


;;;; Opening & Pulling Events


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

(defun open-model-stream (model msgs tools &rest options)
  "Open a streaming HTTP request for MODEL and return a MODEL-STREAM handle.
   Callers pull normalized events with READ-MODEL-EVENT, read the assembled
   turn with MODEL-STREAM-TURN, and close with CLOSE-MODEL-STREAM (or use
   WITH-MODEL-STREAM)."
  (let ((req-path nil))
    (handler-case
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
			       (loop for (name value) in headers
				     when value
				       append (list "-H" (format nil "~a: ~a" name value)))
			       (list "--data-binary"
				     (format nil "@~a" (uiop:native-namestring req-path))
				     endpoint)))
		 (proc (uiop:launch-program argv
					    :output :stream
					    :error-output :stream
					    :external-format :utf-8))
		 (out-stream (uiop:process-info-output proc))
		 (err-stream (uiop:process-info-error-output proc))
		 (ms (make-model-stream :model model
					:proc proc
					:out-stream out-stream
					:err-stream err-stream
					:req-path req-path)))
	    (setf *active-stream-process* proc)
	    (let ((status (read-http-response-status out-stream)))
	      (cond
		((null status)
		 (let* ((err-text (string-trim '(#\Space #\Tab #\Newline #\Return)
					       (read-stream-to-string err-stream)))
			(code (ignore-errors (uiop:wait-process proc)))
			(err-turn (make-turn :role :assistant :stop :error
					     :text (format nil "Stream error~@[ (exit ~a)~]: ~a"
							   code
							   (if (plusp (length err-text))
							       err-text
							       "empty response")))))
		   (setf (model-stream-error-turn ms) err-turn
			 (model-stream-pending-events ms) (list (list :error (turn-text err-turn))))
		   (close-model-stream ms)
		   ms))
		((>= status 400)
		 (let* ((body (read-stream-to-string out-stream))
			(err-turn (decode-http-error-body status body)))
		   (setf (model-stream-error-turn ms) err-turn
			 (model-stream-pending-events ms) (list (list :error (turn-text err-turn))))
		   (close-model-stream ms)
		   ms))
		(t
		 ms)))))
      (error (e)
	(when req-path
	  (ignore-errors (delete-file req-path)))
	(let* ((err-turn (make-turn :role :assistant :stop :error
				    :text (format nil "Stream error: ~a" e)))
	       (ms (make-model-stream :model model
				      :eof-p t
				      :closed-p t
				      :error-turn err-turn
				      :pending-events (list (list :error (turn-text err-turn))))))
	  ms)))))

(defmacro with-model-stream ((var model msgs tools &optional options) &body body)
  "Open a MODEL-STREAM bound to VAR and guarantee CLOSE-MODEL-STREAM on exit."
  `(let ((,var (apply #'open-model-stream ,model ,msgs ,tools ,options)))
     (unwind-protect
	  (progn ,@body)
       (close-model-stream ,var))))


;;;; Shared Stream Accumulator


(defun decode-tool-args-string (args-str)
  "Decode an accumulated JSON tool-argument string. Empty string decodes to NIL; invalid JSON to :MALFORMED."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or args-str ""))))
    (if (string= trimmed "")
	nil
	(handler-case (json:decode-json-from-string trimmed)
	  (error () :malformed)))))

(defun ensure-tool-slot (ms idx)
  (or (gethash idx (model-stream-tool-map ms))
      (setf (gethash idx (model-stream-tool-map ms))
	    (list :id nil
		  :name ""
		  :args-buf (make-string-output-stream)
		  :args-json nil
		  :init-args nil
		  :signature nil))))

(defun merge-stream-usage (ms &key input output cached reasoning)
  "Merge non-NIL token counts into MS's USAGE struct (supports split usage events like Anthropic)."
  (when (or input output cached reasoning)
    (let ((u (or (model-stream-usage ms)
		 (setf (model-stream-usage ms) (make-usage)))))
      (when (numberp input)     (setf (usage-input-tokens u) input))
      (when (numberp output)    (setf (usage-output-tokens u) output))
      (when (numberp cached)    (setf (usage-cached-tokens u) cached))
      (when (numberp reasoning) (setf (usage-reasoning-tokens u) reasoning))
      u)))

(defun record-stream-event (ms ev)
  "Fold one normalized stream event EV into MS's accumulator.
   Returns EV if it should be yielded to the caller, or NIL for internal bookkeeping events."
  (case (first ev)
    (:seen
     (setf (model-stream-saw-event ms) t)
     nil)
    (:text
     (let ((txt (second ev)))
       (when (and (stringp txt) (plusp (length txt)))
	 (setf (model-stream-saw-event ms) t)
	 (write-string txt (model-stream-text-buf ms))
	 ev)))
    (:thinking
     (let ((th (second ev)))
       (when (and (stringp th) (plusp (length th)))
	 (setf (model-stream-saw-event ms) t)
	 (write-string th (model-stream-thinking-buf ms))
	 ev)))
    (:usage
     (destructuring-bind (&key input output cached reasoning) (rest ev)
       (when (merge-stream-usage ms :input input :output output
				    :cached cached :reasoning reasoning)
	 (setf (model-stream-saw-event ms) t)
	 ev)))
    (:tool-call
     (destructuring-bind (&key (index 0) id name name-delta args-delta args-json args signature)
	 (rest ev)
       (setf (model-stream-saw-event ms) t)
       (let ((slot (ensure-tool-slot ms index)))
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
     ev)
    (:thought-signature
     (destructuring-bind (&key (index 0) signature) (rest ev)
       (when signature
	 (setf (model-stream-saw-event ms) t
	       (gethash index (model-stream-thought-sigs ms)) signature)))
     nil)
    (:stop
     (setf (model-stream-saw-event ms) t
	   (model-stream-stop-hint ms) (second ev))
     ev)
    (:raw-turn
     (let ((rt (second ev)))
       (setf (model-stream-saw-event ms) t
	     (model-stream-raw-turn ms) rt)
       (when (and rt (turn-usage rt))
	 (let ((u (turn-usage rt)))
	   (merge-stream-usage ms
			       :input (usage-input-tokens u)
			       :output (usage-output-tokens u)
			       :cached (usage-cached-tokens u)
			       :reasoning (usage-reasoning-tokens u)))))
     nil)
    (:error
     (setf (model-stream-error-turn ms)
	   (make-turn :role :assistant :stop :error
		      :text (format nil "API error: ~a" (second ev))))
     ev)
    (otherwise
     ev)))

(defun read-model-event (ms)
  "Pull the next normalized stream event from MS, or NIL at end-of-stream.
   Normalized events are lists starting with :TEXT, :THINKING, :USAGE, :TOOL-CALL, :STOP, or :ERROR."
  (loop
    (when (model-stream-pending-events ms)
      (return (pop (model-stream-pending-events ms))))
    (when (model-stream-eof-p ms)
      (return nil))
    (multiple-value-bind (ev-type payload) (read-next-sse-event ms)
      (unless payload
	(return nil))
      (incf (model-stream-event-count ms))
      (unless (or (string= payload "[DONE]") (string= payload ""))
	(let ((decoded (handler-case (json:decode-json-from-string payload)
			 (error () nil))))
	  (when decoded
	    (let ((raw-events (funcall (model-event-fn (model-stream-model ms))
				       ev-type decoded))
		  (visible nil))
	      (dolist (ev raw-events)
		(let ((out (record-stream-event ms ev)))
		  (when out
		    (push out visible))))
	      (when visible
		(setf (model-stream-pending-events ms) (nreverse visible))))))))))

(defun build-stream-raw-steps (ms text calls-with-sigs)
  "Reconstruct Gemini-compatible raw steps when thought/call signatures were streamed
   without a final interaction.completed snapshot."
  (let ((has-sigs (or (plusp (hash-table-count (model-stream-thought-sigs ms)))
		      (some #'cdr calls-with-sigs))))
    (when has-sigs
      (let ((steps nil))
	(dolist (idx (sort (loop for k being the hash-keys of (model-stream-thought-sigs ms)
				 collect k)
			   #'<))
	  (push (j "type" "thought"
		   "signature" (gethash idx (model-stream-thought-sigs ms)))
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

(defun model-stream-turn (ms)
  "Assemble and return the finalized TURN from MS (draining any unread events first)."
  (loop while (read-model-event ms))
  (cond
    ((model-stream-error-turn ms)
     (model-stream-error-turn ms))
    ((and (zerop (model-stream-event-count ms))
	  (model-stream-non-sse ms)
	  (model-parse-fn (model-stream-model ms)))
     (let ((raw-text (format nil "~{~a~^~%~}" (nreverse (copy-list (model-stream-non-sse ms))))))
       (funcall (model-parse-fn (model-stream-model ms))
		(decode-response raw-text))))
    ((model-stream-raw-turn ms)
     (let ((rt (model-stream-raw-turn ms)))
       (when (and (null (turn-usage rt)) (model-stream-usage ms))
	 (setf (turn-usage rt) (model-stream-usage ms)))
       rt))
    (t
     (let* ((text (get-output-stream-string (model-stream-text-buf ms)))
	    (thinking (get-output-stream-string (model-stream-thinking-buf ms)))
	    (indices (sort (loop for k being the hash-keys of (model-stream-tool-map ms)
				 collect k)
			   #'<))
	    (calls-with-sigs
	      (mapcar (lambda (idx)
			(let* ((slot (gethash idx (model-stream-tool-map ms)))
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
	    (calls (mapcar #'car calls-with-sigs))
	    (stop-hint (model-stream-stop-hint ms)))
       (make-turn
	:role :assistant
	:raw (build-stream-raw-steps ms text calls-with-sigs)
	:text (when (plusp (length text)) text)
	:thinking (when (plusp (length thinking)) thinking)
	:usage (model-stream-usage ms)
	:calls calls
	:stop (cond
		((and (not (model-stream-saw-event ms)) (null calls) (zerop (length text)))
		 :error)
		((member stop-hint '(:overflow :refusal))
		 stop-hint)
		(calls
		 :tool-use)
		(t
		 :end)))))))


;;;; Pure Provider SSE Event Decoders
;;;;
;;;; Each decoder takes (EVENT DATA) and returns a list of normalized events.
;;;; Zero callbacks, zero mutable buffers, zero transport details.


(defun usage-event-from-fields (&key input output cached reasoning)
  (when (or input output cached reasoning)
    (list :usage :input input :output output :cached cached :reasoning reasoning)))

(defun openai-parse-event (event data)
  (declare (ignore event))
  (let ((err (s data "error")))
    (when err
      (return-from openai-parse-event
	(list (list :error (error-message err))))))
  (let ((choice (first (s data "choices")))
	(u (s data "usage"))
	(events nil))
    (when u
      (let ((uev (usage-event-from-fields
		  :input (s u "prompt_tokens")
		  :output (s u "completion_tokens")
		  :cached (s u "prompt_tokens_details" "cached_tokens")
		  :reasoning (s u "completion_tokens_details" "reasoning_tokens"))))
	(when uev (push uev events))))
    (when choice
      (push '(:seen) events)
      (let* ((fr (s choice "finish_reason"))
	     (delta (s choice "delta"))
	     (content (s delta "content"))
	     (reasoning (or (s delta "reasoning_content")
			    (s delta "reasoning")))
	     (tcs (s delta "tool_calls")))
	(when (and (stringp content) (plusp (length content)))
	  (push (list :text content) events))
	(when (and (stringp reasoning) (plusp (length reasoning)))
	  (push (list :thinking reasoning) events))
	(dolist (tc tcs)
	  (push (list :tool-call
		      :index (or (s tc "index") 0)
		      :id (s tc "id")
		      :name-delta (s tc "function" "name")
		      :args-delta (s tc "function" "arguments"))
		events))
	(when (equal fr "length")
	  (push '(:stop :overflow) events))))
    (nreverse events)))


(defun anthropic-parse-event (event data)
  (let ((etype (or (s data "type") event))
	(events (list '(:seen))))
    (cond
      ((equal etype "error")
       (push (list :error (error-message (or (s data "error") data))) events))
      ((equal etype "message_start")
       (let ((u (s data "message" "usage")))
	 (when u
	   (let ((uev (usage-event-from-fields
		       :input (s u "input_tokens")
		       :output (s u "output_tokens")
		       :cached (s u "cache_read_input_tokens"))))
	     (when uev (push uev events))))))
      ((equal etype "content_block_start")
       (let* ((idx (or (s data "index") 0))
	      (block (s data "content_block"))
	      (btype (s block "type")))
	 (cond
	   ((equal btype "text")
	    (let ((txt (s block "text")))
	      (when (and (stringp txt) (plusp (length txt)))
		(push (list :text txt) events))))
	   ((equal btype "thinking")
	    (let ((th (s block "thinking")))
	      (when (and (stringp th) (plusp (length th)))
		(push (list :thinking th) events))))
	   ((equal btype "tool_use")
	    (push (list :tool-call
			:index idx
			:id (s block "id")
			:name (s block "name")
			:args (s block "input"))
		  events)))))
      ((equal etype "content_block_delta")
       (let* ((idx (or (s data "index") 0))
	      (delta (s data "delta"))
	      (dtype (s delta "type")))
	 (cond
	   ((equal dtype "text_delta")
	    (let ((txt (s delta "text")))
	      (when (and (stringp txt) (plusp (length txt)))
		(push (list :text txt) events))))
	   ((equal dtype "thinking_delta")
	    (let ((th (s delta "thinking")))
	      (when (and (stringp th) (plusp (length th)))
		(push (list :thinking th) events))))
	   ((equal dtype "input_json_delta")
	    (let ((pj (s delta "partial_json")))
	      (when (and (stringp pj) (plusp (length pj)))
		(push (list :tool-call :index idx :args-delta pj) events)))))))
      ((equal etype "message_delta")
       (let ((u (s data "usage"))
	     (sr (s data "delta" "stop_reason")))
	 (when u
	   (let ((uev (usage-event-from-fields
		       :input (s u "input_tokens")
		       :output (s u "output_tokens")
		       :cached (s u "cache_read_input_tokens"))))
	     (when uev (push uev events))))
	 (cond
	   ((equal sr "max_tokens") (push '(:stop :overflow) events))
	   ((equal sr "refusal")    (push '(:stop :refusal) events))))))
    (nreverse events)))


(defun openai-responses-parse-event (event data)
  (let ((etype (or (s data "type") event))
	(events (list '(:seen))))
    (cond
      ((or (equal etype "error") (equal etype "response.failed"))
       (push (list :error (error-message (or (s data "error")
					     (s data "response" "error")
					     data)))
	     events))
      ((equal etype "response.output_text.delta")
       (let ((delta (s data "delta")))
	 (when (and (stringp delta) (plusp (length delta)))
	   (push (list :text delta) events))))
      ((equal etype "response.output_item.added")
       (let ((item (s data "item"))
	     (idx (or (s data "output_index") 0)))
	 (when (equal (s item "type") "function_call")
	   (push (list :tool-call
		       :index idx
		       :id (s item "call_id")
		       :name (s item "name"))
		 events))))
      ((equal etype "response.function_call_arguments.delta")
       (let ((idx (or (s data "output_index") 0))
	     (delta (s data "delta")))
	 (when (and (stringp delta) (plusp (length delta)))
	   (push (list :tool-call :index idx :args-delta delta) events))))
      ((equal etype "response.function_call_arguments.done")
       (let ((idx (or (s data "output_index") 0))
	     (args (s data "arguments")))
	 (when (stringp args)
	   (push (list :tool-call :index idx :args-json args) events))))
      ((equal etype "response.output_item.done")
       (let ((item (s data "item"))
	     (idx (or (s data "output_index") 0)))
	 (when (equal (s item "type") "function_call")
	   (push (list :tool-call
		       :index idx
		       :id (s item "call_id")
		       :name (s item "name")
		       :args-json (s item "arguments"))
		 events))))
      ((or (equal etype "response.completed")
	   (equal etype "response.incomplete"))
       (let ((resp (s data "response")))
	 (when resp
	   (let ((u (s resp "usage")))
	     (when u
	       (let ((uev (usage-event-from-fields
			   :input (s u "input_tokens")
			   :output (s u "output_tokens")
			   :cached (s u "input_tokens_details" "cached_tokens")
			   :reasoning (s u "output_tokens_details" "reasoning_tokens"))))
		 (when uev (push uev events)))))
	   (push (list :raw-turn (openai-responses-parse resp)) events)))))
    (nreverse events)))


(defun gemini-parse-event (event data)
  (let ((etype (or (s data "event_type") (s data "type") event))
	(events (list '(:seen))))
    (cond
      ((or (equal etype "error") (s data "error"))
       (push (list :error (error-message (or (s data "error") data))) events))
      ((or (equal etype "interaction.created")
	   (equal etype "interaction.start"))
       (when (equal (s data "interaction" "status") "incomplete")
	 (push '(:stop :overflow) events)))
      ((equal etype "interaction.status_update")
       (when (equal (s data "status") "incomplete")
	 (push '(:stop :overflow) events)))
      ((or (equal etype "interaction.completed")
	   (equal etype "interaction.complete"))
       (let ((inter (s data "interaction")))
	 (when inter
	   (let ((u (s inter "usage")))
	     (when u
	       (let ((uev (usage-event-from-fields
			   :input (or (s u "total_input_tokens") (s u "input_tokens"))
			   :output (or (s u "total_output_tokens") (s u "output_tokens"))
			   :cached (or (s u "total_cached_tokens") (s u "cached_tokens"))
			   :reasoning (or (s u "total_thought_tokens") (s u "thought_tokens")))))
		 (when uev (push uev events)))))
	   (cond
	     ((s inter "steps")
	      (push (list :raw-turn (gemini-parse inter)) events))
	     ((equal (s inter "status") "incomplete")
	      (push '(:stop :overflow) events))))))
      ((or (equal etype "step.start")
	   (equal etype "content.start"))
       (let* ((idx (or (s data "index") 0))
	      (step (or (s data "step") (s data "content")))
	      (stype (s step "type")))
	 (cond
	   ((equal stype "thought")
	    (when (s step "signature")
	      (push (list :thought-signature :index idx :signature (s step "signature"))
		    events)))
	   ((equal stype "function_call")
	    (push (list :tool-call
			:index idx
			:id (s step "id")
			:name (s step "name")
			:args (s step "arguments")
			:signature (s step "signature"))
		  events)))))
      ((or (equal etype "step.delta")
	   (equal etype "content.delta"))
       (let* ((idx (or (s data "index") 0))
	      (delta (s data "delta"))
	      (dtype (s delta "type")))
	 (cond
	   ((equal dtype "text")
	    (let ((txt (s delta "text")))
	      (when (and (stringp txt) (plusp (length txt)))
		(push (list :text txt) events))))
	   ((equal dtype "arguments_delta")
	    (let ((args (s delta "arguments")))
	      (when (and (stringp args) (plusp (length args)))
		(push (list :tool-call :index idx :args-delta args) events))))
	   ((equal dtype "function_call")
	    (push (list :tool-call
			:index idx
			:id (s delta "id")
			:name (s delta "name")
			:args (s delta "arguments")
			:signature (s delta "signature"))
		  events))
	   ((equal dtype "thought_signature")
	    (let ((sig (or (s delta "signature") (s delta "thought_signature"))))
	      (when sig
		(push (list :thought-signature :index idx :signature sig) events))))
	   ((equal dtype "thought_summary")
	    (let ((th (or (s delta "content" "text") (s delta "text"))))
	      (when (and (stringp th) (plusp (length th)))
		(push (list :thinking th) events))))))))
    (nreverse events)))
