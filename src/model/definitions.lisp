;;;; definitions.lisp

(in-package :apprentice)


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
