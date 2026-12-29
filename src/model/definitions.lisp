;;;; definitions.lisp

(in-package :apprentice)


;;;; Usage Extractors


(defun openai-extract-usage (u)
  (when (and u (consp u))
    (let ((in (s u "prompt_tokens"))
	  (out (s u "completion_tokens"))
	  (cached (s u "prompt_tokens_details" "cached_tokens"))
	  (reasoning (s u "completion_tokens_details" "reasoning_tokens")))
      (when (or in out cached reasoning)
	(make-usage :input-tokens (or in 0)
		    :output-tokens (or out 0)
		    :cached-tokens (or cached 0)
		    :reasoning-tokens (or reasoning 0))))))

(defun anthropic-extract-usage (u)
  (when (and u (consp u))
    (let ((in (s u "input_tokens"))
	  (out (s u "output_tokens"))
	  (cached (s u "cache_read_input_tokens")))
      (when (or in out cached)
	(make-usage :input-tokens (or in 0)
		    :output-tokens (or out 0)
		    :cached-tokens (or cached 0))))))

(defun openai-responses-extract-usage (u)
  (when (and u (consp u))
    (let ((in (s u "input_tokens"))
	  (out (s u "output_tokens"))
	  (cached (s u "input_tokens_details" "cached_tokens"))
	  (reasoning (s u "output_tokens_details" "reasoning_tokens")))
      (when (or in out cached reasoning)
	(make-usage :input-tokens (or in 0)
		    :output-tokens (or out 0)
		    :cached-tokens (or cached 0)
		    :reasoning-tokens (or reasoning 0))))))

(defun gemini-extract-usage (u)
  (when (and u (consp u))
    (let ((in (or (s u "total_input_tokens") (s u "input_tokens")))
	  (out (or (s u "total_output_tokens") (s u "output_tokens")))
	  (cached (or (s u "total_cached_tokens") (s u "cached_tokens")))
	  (reasoning (or (s u "total_thought_tokens") (s u "thought_tokens"))))
      (when (or in out cached reasoning)
	(make-usage :input-tokens (or in 0)
		    :output-tokens (or out 0)
		    :cached-tokens (or cached 0)
		    :reasoning-tokens (or reasoning 0))))))


;;;; OpenAI Wire Format
;;;;
;;;; Shared by llama.cpp, vLLM, LM Studio, OpenRouter and OpenAI.


(defun tool->openai (tool)
  (j "type" "function"
     "function" (j "name" (tool-name tool)
                   "description" (tool-description tool)
                   "parameters" (tool-schema tool))))

(defun openai-format-message (turn)
  (case (turn-role turn)
    (:system (list (j "role" "system" "content" (turn-text turn))))
    (:user   (list (j "role" "user"   "content" (turn-text turn))))
    (:tool-results
     (mapcar (lambda (r)
	       (j "role"         "tool"
		  "tool_call_id" (first r)
		  "content"      (third r)))
	     (turn-results turn)))
    (:assistant
     (list (append (j "role" "assistant" "content" (turn-text turn))
		   (when (turn-calls turn)
		     (j "tool_calls"
			(mapcar (lambda (c)
				  (j "id"   (tool-call-id c)
				     "type" "function"
				     "function"
				     (j "name" (tool-call-name c)
					"arguments" (lisp-to-json-string
						     (args-object
						      (tool-call-args c))))))
				(turn-calls turn)))))))))

(defun openai-parse (raw)
  (let ((err (s raw "error")))
    (if err
	(make-turn :role :assistant :stop :error
		   :text (format nil "API error: ~a" (error-message err)))
	(let* ((choice (first (s raw "choices")))
	       (msg    (s choice "message"))
	       (calls  (s msg "tool_calls"))
	       (fr     (s choice "finish_reason"))
	       (refusal (s msg "refusal")))
	  (make-turn
	   :role :assistant
	   :text (or (s msg "content") refusal)
	   :thinking (or (s msg "reasoning_content") (s msg "reasoning"))
	   :usage (openai-extract-usage (s raw "usage"))
	   :calls
	   (mapcar (lambda (c)
		     (make-tool-call :id   (s c "id")
				     :name (s c "function" "name")
				     :args (handler-case
					       (json:decode-json-from-string
						(s c "function" "arguments"))
					     (error () :malformed))))
		   calls)
	   :stop
	   (cond ((null choice)                      :error)
		 ((equal fr "length")                :overflow)
		 ((or (equal fr "content_filter")
		      (and (stringp refusal) (plusp (length refusal))))
		  :refusal)
		 (calls                              :tool-use)
		 (t                                  :end)))))))


;;;; Anthropic Wire Format


(defun tool->anthropic (tool)
  (j "name"         (tool-name tool)
     "description"  (tool-description tool)
     "input_schema" (tool-schema tool)))

(defun anthropic-format-message (turn)
  (case (turn-role turn)
    (:system (values nil (j "system" (turn-text turn))))
    (:user   (list (j "role" "user" "content" (turn-text turn))))
    (:tool-results
     (list (j "role" "user"
	      "content" (mapcar (lambda (r)
				  (j "type"        "tool_result"
				     "tool_use_id" (first r)
				     "content"     (third r)))
				(turn-results turn)))))
    (:assistant
     (list (j "role" "assistant"
	      "content"
	      (append (when (turn-text turn)
			(list (j "type" "text" "text" (turn-text turn))))
		      (mapcar (lambda (c)
				(j "type"  "tool_use"
				   "id"    (tool-call-id c)
				   "name"  (tool-call-name c)
				   "input" (args-object (tool-call-args c))))
			      (turn-calls turn))))))))

(defun anthropic-parse (raw)
  (let ((err (s raw "error")))
    (if err
	(make-turn :role :assistant :stop :error
		   :text (format nil "API error: ~a" (error-message err)))
	(let* ((blocks (s raw "content"))
	       (stop   (s raw "stop_reason"))
	       (uses   (remove-if-not (lambda (b) (equal (s b "type") "tool_use"))
				      blocks))
	       (texts  (loop for b in blocks
			     when (equal (s b "type") "text")
			       collect (s b "text"))))
	  (make-turn
	   :role :assistant
	   :text (when texts (format nil "~{~a~}" texts))
	   :usage (anthropic-extract-usage (s raw "usage"))
	   :calls
	   (mapcar (lambda (b)
		     (make-tool-call :id   (s b "id")
				     :name (s b "name")
				     :args (s b "input")))
		   uses)
	   :stop
	   (cond ((null blocks)                                    :error)
		 ((or (equal stop "max_tokens")
		      (equal stop "model_context_window_exceeded")) :overflow)
		 ((equal stop "refusal")                           :refusal)
		 (uses                                             :tool-use)
		 (t                                                :end)))))))


;;;; OpenAI Responses Wire Format


(defun tool->openai-responses (tool)
  (j "type"        "function"
     "name"        (tool-name tool)
     "description" (tool-description tool)
     "parameters"  (tool-schema tool)))

(defun openai-responses-format-message (turn)
  (case (turn-role turn)
    (:system (values nil (j "instructions" (turn-text turn))))
    (:user   (list (j "role" "user"
		      "content" (list (j "type" "input_text"
					 "text" (turn-text turn))))))
    (:tool-results
     (mapcar (lambda (r)
	       (j "type"    "function_call_output"
		  "call_id" (first r)
		  "output"  (third r)))
	     (turn-results turn)))
    (:assistant
     (append (when (turn-text turn)
	       (list (j "type" "message" "role" "assistant"
			"content" (list (j "type" "output_text"
					   "text" (turn-text turn))))))
	     (mapcar (lambda (c)
		       (j "type"      "function_call"
			  "call_id"   (tool-call-id c)
			  "name"      (tool-call-name c)
			  "arguments" (lisp-to-json-string
				       (args-object (tool-call-args c)))))
		     (turn-calls turn))))))

(defun openai-responses-parse (raw)
  (let ((err (s raw "error")))
    (if err
	(make-turn :role :assistant :stop :error
		   :text (format nil "API error: ~a" (error-message err)))
	(let* ((items (s raw "output"))
	       (status (s raw "status"))
	       (reason (s raw "incomplete_details" "reason"))
	       (calls (remove-if-not
		       (lambda (i) (equal (s i "type") "function_call"))
		       items))
	       (texts (loop for i in items
			    when (equal (s i "type") "message")
			      append (loop for c in (s i "content")
					   when (equal (s c "type") "output_text")
					     collect (s c "text"))))
	       (refusals (loop for i in items
			       when (equal (s i "type") "message")
				 append (loop for c in (s i "content")
					      when (equal (s c "type") "refusal")
						collect (s c "refusal"))))
	       (all-texts (or texts refusals)))
	  (make-turn
	   :role :assistant
	   :text (when all-texts (format nil "~{~a~}" all-texts))
	   :usage (openai-responses-extract-usage (s raw "usage"))
	   :calls
	   (mapcar (lambda (i)
		     (make-tool-call
		      :id   (s i "call_id")
		      :name (s i "name")
		      :args (handler-case
				(json:decode-json-from-string (s i "arguments"))
			      (error () :malformed))))
		   calls)
	   :stop
	   (cond ((null items)                       :error)
		 ((equal reason "max_output_tokens") :overflow)
		 ((equal status "incomplete")        :overflow)
		 ((and refusals (null texts) (null calls)) :refusal)
		 (calls                              :tool-use)
		 (t                                  :end)))))))


;;;; Gemini Interactions Wire Format


(defun tool->gemini (tool)
  (j "type"        "function"
     "name"        (tool-name tool)
     "description" (tool-description tool)
     "parameters"  (tool-schema tool)))

(defparameter *gemini-unsigned-signature* "skip_thought_signature_validator")

(defun gemini-rebuild-assistant (turn)
  "A foreign assistant turn as Gemini steps. Text replays without a
   signature; calls need the sentinel."
  (append (when (turn-text turn)
	    (list (j "type" "model_output"
		     "content" (list (j "type" "text"
					"text" (turn-text turn))))))
	  (mapcar (lambda (c)
		    (j "type"      "function_call"
		       "id"        (tool-call-id c)
		       "name"      (tool-call-name c)
		       "arguments" (args-object (tool-call-args c))
		       "signature" *gemini-unsigned-signature*))
		  (turn-calls turn))))

(defun gemini-fix-args (step)
  "A replayed function_call's arguments forced back into object shape."
  (if (equal (s step "type") "function_call")
      (mapcar (lambda (pair)
		(if (eq (car pair) :arguments)
		    (cons :arguments (args-object (cdr pair)))
		    pair))
	      step)
      step))

(defun gemini-format-message (turn)
  (case (turn-role turn)
    (:system (values nil (j "system_instruction" (turn-text turn))))
    (:user   (list (j "type" "user_input"
		      "content" (list (j "type" "text"
					 "text" (turn-text turn))))))
    (:tool-results
     (mapcar (lambda (r)
	       (j "type"    "function_result"
		  "call_id" (first r)
		  "name"    (second r)
		  "result"  (list (j "type" "text" "text" (third r)))))
	     (turn-results turn)))
    (:assistant (or (mapcar #'gemini-fix-args (turn-raw turn))
		    (gemini-rebuild-assistant turn)))))

(defun gemini-parse (raw)
  (let* ((raw (if (and (consp raw) (consp (first raw)) (consp (car (first raw))))
		  (first raw)
		  raw))
	 (err (s raw "error")))
    (if err
	(make-turn :role :assistant :stop :error
		   :text (format nil "API error: ~a" (error-message err)))
	(let* ((steps  (s raw "steps"))
	       (status (s raw "status"))
	       (calls  (remove-if-not
			(lambda (st) (equal (s st "type") "function_call"))
			steps))
	       (texts  (loop for st in steps
			     when (equal (s st "type") "model_output")
			       append (loop for c in (s st "content")
					    when (equal (s c "type") "text")
					      collect (s c "text")))))
	  (make-turn
	   :role :assistant
	   :raw steps
	   :text (when texts (format nil "~{~a~}" texts))
	   :usage (gemini-extract-usage (s raw "usage"))
	   :calls (mapcar (lambda (st)
			    (make-tool-call :id   (s st "id")
					    :name (s st "name")
					    :args (s st "arguments")))
			  calls)
	   :stop (cond ((null steps)                  :error)
		       ((equal status "incomplete")   :overflow)
		       (calls                         :tool-use)
		       (t                             :end)))))))


;;;; Pure Provider SSE Event Decoders
;;;;
;;;; Each decoder takes (EVENT DATA) and returns a list of normalized events.
;;;; Zero callbacks, zero mutable buffers, zero transport details.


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
	     (refusal (s delta "refusal"))
	     (reasoning (or (s delta "reasoning_content")
			    (s delta "reasoning")))
	     (tcs (s delta "tool_calls")))
	(when (and (stringp content) (plusp (length content)))
	  (push (list :text content) events))
	(when (and (stringp refusal) (plusp (length refusal)))
	  (push (list :text refusal) events)
	  (push '(:stop :refusal) events))
	(when (and (stringp reasoning) (plusp (length reasoning)))
	  (push (list :thinking reasoning) events))
	(dolist (tc tcs)
	  (push (list :tool-call
		      :index (or (s tc "index") 0)
		      :id (s tc "id")
		      :name-delta (s tc "function" "name")
		      :args-delta (s tc "function" "arguments"))
		events))
	(cond
	  ((equal fr "length")         (push '(:stop :overflow) events))
	  ((equal fr "content_filter") (push '(:stop :refusal) events)))))
    (nreverse events)))


(defun anthropic-parse-event (event data)
  (let ((etype (or (s data "type") event)))
    (when (equal etype "ping")
      (return-from anthropic-parse-event nil))
    (let ((events (list '(:seen))))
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
	     ((or (equal sr "max_tokens")
		  (equal sr "model_context_window_exceeded"))
	      (push '(:stop :overflow) events))
	     ((equal sr "refusal")
	      (push '(:stop :refusal) events))))))
      (nreverse events))))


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
      ((equal etype "response.refusal.delta")
       (let ((delta (s data "delta")))
	 (when (and (stringp delta) (plusp (length delta)))
	   (push (list :text delta) events)
	   (push '(:stop :refusal) events))))
      ((equal etype "response.reasoning_summary_text.delta")
       (let ((delta (s data "delta")))
	 (when (and (stringp delta) (plusp (length delta)))
	   (push (list :thinking delta) events))))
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


;;;; Available Models


(defmodel llama-cpp
  ;; Use the following command to run a llama.cpp command, for example:
  ;;
  ;; llama-server -m <model-path>
  :endpoint "http://localhost:8080/v1/chat/completions"
  :headers (("Content-Type" "application/json"))
  :params ((model-id "model"       :default "qwen")
	   (max-tokens  :default 4096)
	   (temperature :default 0.2)
	   (top-p       :default 0.95)
	   (seed)
	   (stop)
	   (stream      :default nil :as (if value t :false))
	   (thinking    "chat_template_kwargs"
			:as (j "enable_thinking" (if value t :false))))
  :format-message (openai-format-message msg)
  :format-tool    (tool->openai tool)
  :context-window 32768
  :parse          (openai-parse raw)
  :parse-event    (openai-parse-event event data))


(defmodel claude-sonnet-5-5
  :endpoint "https://api.anthropic.com/v1/messages"
  :headers (("Content-Type"      "application/json")
	    ("anthropic-version" "2023-06-01")
	    ("x-api-key"         (uiop:getenv "ANTHROPIC_API_KEY"))
	    ("anthropic-workspace-id" (uiop:getenv "ANTHROPIC_WORKSPACE_ID")))
  :params ((model-id "model"      :default "claude-sonnet-5-5")
	   (max-tokens :default 16000)
	   (stop       "stop_sequences")
	   (stream     :default nil :as (if value t :false))
	   (thinking   :as (j "type" (if value "adaptive" "disabled")))
	   (effort     "output_config" :default "medium" :as (j "effort" value)))
  :format-message (anthropic-format-message msg)
  :format-tool    (tool->anthropic tool)
  :context-window 200000
  :parse          (anthropic-parse raw)
  :parse-event    (anthropic-parse-event event data))


(defmodel gpt-6.2-astra
  :endpoint "https://api.openai.com/v1/responses"
  :headers (("Content-Type"  "application/json")
	    ("Authorization" (format nil "Bearer ~a" (uiop:getenv "OPENAI_API_KEY"))))
  :messages-key "input"
  :params ((model-id "model"      :default "gpt-6.2-astra")
	   (max-tokens "max_output_tokens" :default 16000)
	   (stream     :default nil :as (if value t :false))
	   (effort     "reasoning" :default "medium" :as (j "effort" value)))
  :format-message (openai-responses-format-message msg)
  :format-tool    (tool->openai-responses tool)
  :context-window 400000
  :parse          (openai-responses-parse raw)
  :parse-event    (openai-responses-parse-event event data))


(defmodel gemini-3.8-flash
  :endpoint "https://generativelanguage.googleapis.com/v1/interactions"
  :headers (("Content-Type"   "application/json")
	    ("x-goog-api-key" (uiop:getenv "GEMINI_API_KEY")))
  :messages-key "input"
  :params ((model-id "model"  :default "gemini-3.8-flash")
	   (store  :default :false)
	   (stream :default nil :as (if value t :false)))
  :format-message (gemini-format-message msg)
  :format-tool    (tool->gemini tool)
  :context-window 1000000
  :parse          (gemini-parse raw)
  :parse-event    (gemini-parse-event event data))


(defmodel openrouter
  :endpoint "https://openrouter.ai/api/v1/chat/completions"
  :headers (("Content-Type"  "application/json")
	    ("Authorization" (format nil "Bearer ~a"
				     (uiop:getenv "OPENROUTER_API_KEY")))
	    ;; Optional attributes
	    ("HTTP-Referer"  (uiop:getenv "OPENROUTER_REFERER"))
	    ("X-Title"       (uiop:getenv "OPENROUTER_TITLE")))
  :params ((model-id "model"       :default "anthropic/claude-sonnet-5.5")
	   (max-tokens  :default 4096)
	   (temperature :default 0.2)
	   (top-p)
	   (stop)
	   (stream      :default nil :as (if value t :false)))
  :format-message (openai-format-message msg)
  :format-tool    (tool->openai tool)
  :context-window 200000
  :parse          (openai-parse raw)
  :parse-event    (openai-parse-event event data))
