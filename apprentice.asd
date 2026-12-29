;; apprentice.asd


(asdf:defsystem #:apprentice
  :description "Library for fusing frontier and local coding agents."
  :author "Sai Karnati"
  :license "Apache 2"
  :depends-on (#:uiop #:cl-json #:bordeaux-threads #:croatoan
		      #:3bmd #:3bmd-ext-code-blocks)
  :components ((:file "package")
	       (:file "state")
	       (:file "prompts")
	       (:file "file")
	       (:file "chunk")
	       (:file "helpers")
	       (:file "embedding")
	       (:file "anchor")
	       (:file "tool")
	       (:file "subagent")
	       (:file "model")
	       (:file "model-stream")
	       (:file "loop")
	       (:file "conversations")
	       (:file "apprentice")
	       (:file "tui-chat")
	       (:file "tui")
	       (:file "tui-output")
	       (:file "tui-status")
	       (:file "tui-commands")
	       (:file "tui-help")
	       (:file "tui-turns")
	       (:file "tui-input")))
