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

(defun curl-header-args (headers)
  "Convert (NAME VALUE) header pairs into curl -H arguments, omitting NIL values."
  (loop for (name value) in headers
	when value
	  append (list "-H" (format nil "~a: ~a" name value))))

(defun http-post (endpoint headers json)
  (run-argv (append (list "curl" "-s" "--max-time"
			  (princ-to-string *http-timeout*) endpoint)
		    (curl-header-args headers)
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
