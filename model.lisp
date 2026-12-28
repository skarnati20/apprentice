;;;; model.lisp

(in-package :apprentice)


;;;; Definitions


(defstruct model
  name
  call-fn
  request-fn
  parse-fn
  event-fn
  context-window)

(defstruct tool-call
  id
  name
  args)

(defstruct usage
  (input-tokens 0)
  (output-tokens 0)
  (cached-tokens 0)
  (reasoning-tokens 0))

(defstruct turn
  role
  text
  thinking
  calls
  results
  stop
  raw
  usage)

;; Pure per-event wire decoders defined in model-stream.lisp.
(declaim (ftype function
		openai-parse-event
		anthropic-parse-event
		openai-responses-parse-event
		gemini-parse-event))


;;;; Model Functions


(defun remove-plist-key (plist key)
  "Return a shallow copy of PLIST with all entries matching KEY removed."
  (loop for (k v) on plist by #'cddr
	unless (eq k key)
	  append (list k v)))

(defun run-model (model msgs tools &rest options)
  "Call MODEL synchronously (non-streaming) on MSGS and TOOLS."
  (apply (model-call-fn model) msgs tools options))


;;;; Parameters


(defstruct param
  name
  key
  default
  transform)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun param-row-form (row)
    "Expands ROW in DEFMODEL into the struct definition for PARAM."
    (let* ((name (first row))
	   (rest (rest row))
	   (key (if (stringp (first rest))
		    (pop rest)
		    (substitute #\_ #\- (string-downcase (symbol-name name)))))
	   (default (getf rest :default :none))
	   (as (getf rest :as)))
      `(make-param :name ,(intern (symbol-name name) :keyword)
		   :key ,key
		   :default ',default
		   :transform ,(when as
				 `(lambda (value)
				    (declare (ignorable value))
				    ,as))))))

(defun param-pair (param options)
  "Converts PARAM with declared OPTIONS to a JSON key-value pair."
  (let ((value (getf options (param-name param) (param-default param))))
    (unless (eq value :none)
      (list (cons (intern (param-key param) :keyword)
		  (if (param-transform param)
		      (funcall (param-transform param) value)
		      value))))))

(defun check-options (params options)
  "Checks that provided OPTIONS are valid according to PARAMS."
  (loop for (key nil) on options by #'cddr
	unless (find key params :key #'param-name)
	  do (error "Unknown option ~s. This model accepts: ~{~s~^, ~}"
		    key (mapcar #'param-name params))))


;;;; Messages


(defun format-messages (msgs formatter)
  "Formats MSGS given the provided FORMATTER."
  (let ((out nil) (top-level-fields nil))
    (dolist (msg msgs (values out top-level-fields))
      (multiple-value-bind (ms fs) (funcall formatter msg)
	(setf out    (append out ms))
	(setf top-level-fields (append top-level-fields fs))))))


;;;; Request


(defun build-request-json (params options msgs top-level-fields tools messages-key)
  "Creates request JSON for model endpoint."
  (lisp-to-json-string
   (append (loop for p in params append (param-pair p options))
	   top-level-fields
	   (list (cons (intern messages-key :keyword) msgs))
	   (when tools (list (cons :|tools| tools))))))

(defparameter *http-timeout* 600
  "Seconds before a model request is abandoned. Local models on a long
   prompt can run for minutes, so this is generous by design.")

(defun http-post (endpoint headers json)
  (run-argv (append (list "curl" "-s" "--max-time"
			  (princ-to-string *http-timeout*) endpoint)
		    (loop for (name value) in headers
			  when value
			    append (list "-H" (format nil "~a: ~a" name value)))
		    (list "--data-binary" "@-"))
	    :input json
	    :limit most-positive-fixnum))


;;;; Response


(defun error-message (err)
  (if (stringp err)
      err
      (or (s err "message") (format nil "~s" err))))

(defun decode-response (body)
  (let ((text (and (stringp body) (plusp (length body)) body)))
    (handler-case (json:decode-json-from-string text)
      (error ()
	(j "error" (j "message" (or text "empty response")))))))


;;;; Model Macro


(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun infer-parse-event-form (parse-form)
    "If :PARSE-EVENT is omitted in DEFMODEL, infer the pure SSE event decoder for known wire formats."
    (when (and (consp parse-form) (symbolp (car parse-form)))
      (case (intern (symbol-name (car parse-form)) :keyword)
	(:openai-parse           '(openai-parse-event event data))
	(:anthropic-parse        '(anthropic-parse-event event data))
	(:openai-responses-parse '(openai-responses-parse-event event data))
	(:gemini-parse           '(gemini-parse-event event data))
	(otherwise nil))))

  (defun infer-stream-fields-form (parse-form)
    "If :STREAM-FIELDS is omitted in DEFMODEL, infer provider-specific streaming request fields."
    (when (and (consp parse-form) (symbolp (car parse-form)))
      (case (intern (symbol-name (car parse-form)) :keyword)
	(:openai-parse '(j "stream_options" (j "include_usage" t)))
	(otherwise nil)))))

(defmacro defmodel (name &key endpoint
			   headers
			   params
			   format-message
			   messages-key
			   format-tool
			   parse
			   parse-event
			   stream-fields
			   context-window)
  ;; Usage:
  ;;
  ;;   (defmodel name
  ;;     :endpoint "https://..."
  ;;     :headers (("Header-Name" value))
  ;;     :params ((option "json_key" :default value :as form))
  ;;     :messages-key "messages"
  ;;     :format-message form
  ;;     :format-tool form
  ;;     :parse form
  ;;     :parse-event form
  ;;     :stream-fields form)
  ;;
  ;; NAME             Symbol. The model's name.
  ;; :ENDPOINT        URL the request is posted to.
  ;; :HEADERS         (NAME VALUE) per header. VALUE is evaluated on every
  ;;                  call, and a header whose VALUE is NIL is left out.
  ;; :PARAMS          One row per option the model accepts:
  ;;                    (OPTION [JSON-KEY] [:default VALUE] [:as FORM])
  ;;                  OPTION is the keyword passed in. JSON-KEY defaults to
  ;;                  OPTION with dashes turned to underscores. Without
  ;;                  :default the key is sent only when the option is given.
  ;;                  :as rewrites the value before sending, seeing it as VALUE.
  ;; :MESSAGES-KEY    JSON key holding the message list. Defaults to "messages".
  ;; :FORMAT-MESSAGE  A body with MSG bound to one turn. Returns a list of wire
  ;;                  messages, and optionally a second value of fields for the
  ;;                  top level of the request.
  ;; :FORMAT-TOOL     A body with TOOL bound. Returns the tool as the provider
  ;;                  expects it.
  ;; :PARSE           A body with RAW bound to the decoded response. Returns a
  ;;                  turn.
  ;; :PARSE-EVENT     Optional pure body with EVENT (SSE event name) and DATA
  ;;                  (decoded JSON payload) bound. Returns a list of normalized
  ;;                  stream events. If omitted, inferred for built-in parsers.
  ;; :STREAM-FIELDS   Optional extra top-level JSON fields merged when streaming
  ;;                  (e.g. stream_options.include_usage for OpenAI Chat).
  (let* ((var (intern (format nil "*~:@(~a~)-MODEL*" name)))
	 (event-form (or parse-event (infer-parse-event-form parse)))
	 (extra-stream-form (or stream-fields (infer-stream-fields-form parse))))
    `(defparameter ,var
       (let ((params (list ,@(mapcar #'param-row-form params))))
	 (flet ((prepare-request (msgs tools options &key force-stream)
		  (let* ((has-stream-param (find :stream params :key #'param-name))
			 (eff-options (if (and force-stream has-stream-param)
					  (list* :stream t (remove-plist-key options :stream))
					  options)))
		    (check-options params eff-options)
		    (multiple-value-bind (wire top-level-fields)
			(format-messages msgs (lambda (msg)
						(declare (ignorable msg))
						,format-message))
		      (let ((extra-fields
			      (append top-level-fields
				      (when (and force-stream (not has-stream-param))
					(j "stream" t))
				      (when force-stream
					,extra-stream-form))))
			(values ,endpoint
				(list ,@(mapcar (lambda (h) `(list ,@h)) headers))
				(build-request-json
				 params
				 eff-options
				 wire
				 extra-fields
				 (mapcar (lambda (tool)
					   (declare (ignorable tool))
					   ,format-tool)
					 tools)
				 (or ,messages-key "messages")))))))
		(parse-response (raw)
		  (declare (ignorable raw))
		  ,parse))
	   (make-model
	    :name ,(string-downcase (symbol-name name))
	    :call-fn
	    (lambda (msgs tools &rest options)
	      (declare (ignorable msgs tools options))
	      (multiple-value-bind (url eval-headers json)
		  (prepare-request msgs tools options)
		(parse-response (decode-response (http-post url eval-headers json)))))
	    :request-fn #'prepare-request
	    :parse-fn #'parse-response
	    :context-window ,context-window
	    :event-fn
	    ,(when event-form
	       `(lambda (event data)
		  (declare (ignorable event data))
		  ,event-form))))))))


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
	       (calls  (s msg "tool_calls")))
	  (make-turn
	   :role :assistant
	   :text (s msg "content")
	   :thinking (s msg "reasoning_content")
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
	   (cond ((null choice)                               :error)
		 ((equal (s choice "finish_reason") "length") :overflow)
		 (calls                                       :tool-use)
		 (t                                           :end)))))))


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
	   (cond ((null blocks)             :error)
		 ((equal stop "max_tokens") :overflow)
		 ((equal stop "refusal")    :refusal)
		 (uses                      :tool-use)
		 (t                         :end)))))))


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
					     collect (s c "text")))))
	  (make-turn
	   :role :assistant
	   :text (when texts (format nil "~{~a~}" texts))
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
	   (cond ((null items)                      :error)
		 ((equal reason "max_output_tokens") :overflow)
		 ((equal status "incomplete")        :overflow)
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
