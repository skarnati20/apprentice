;; apprentice.asd


(asdf:defsystem #:apprentice
  :version "0.1.0"
  :description "Library for fusing frontier and local coding agents."
  :author "Sai Karnati"
  :license "Apache 2"
  :depends-on (#:uiop #:cl-json #:bordeaux-threads #:croatoan
		      #:3bmd #:3bmd-ext-code-blocks)
  :components ((:module "src"
		:serial t
		:components ((:file "package")
			     (:file "state")
			     (:file "helpers")
			     (:module "anchor"
			      :serial t
			      :components ((:file "file")
					   (:file "chunk")
					   (:file "embedding")
					   (:file "anchor")))
			     (:module "tool"
			      :serial t
			      :components ((:file "tool")
					   (:file "definitions")))
			     (:module "model"
			      :serial t
			      :components ((:file "model")
					   (:file "stream")
					   (:file "definitions")))
			     (:module "loop"
			      :serial t
			      :components ((:file "prompts")
					   (:file "loop")
					   (:file "definitions")))
			     (:module "subagent"
			      :serial t
			      :components ((:file "subagent")))
			     (:module "harness"
			      :serial t
			      :components ((:file "conversations")
					   (:file "config")
					   (:file "chat")))
			     (:module "tui"
			      :serial t
			      :components ((:file "chat")
					   (:file "modal")
					   (:file "text")
					   (:file "markdown")
					   (:file "workspace")
					   (:file "tui")
					   (:module "commands"
					    :serial t
					    :components ((:file "commands")
							 (:file "definitions")))
					   (:module "modals"
					    :serial t
					    :components ((:file "text-view")
							 (:file "output")
							 (:file "status")
							 (:file "help")
							 (:file "turns")
							 (:file "input")))))))))

(asdf:defsystem #:apprentice/bin
  :version "0.1.0"
  :defsystem-depends-on (#:deploy)
  :depends-on (#:apprentice #:deploy)
  :components ((:module "src"
		:components ((:file "deploy"))))
  :build-operation "deploy-console-op"
  :build-pathname "apprentice"
  :entry-point "apprentice:start-tui")
