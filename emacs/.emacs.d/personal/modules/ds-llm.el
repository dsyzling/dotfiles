;;; ds-llm.el --- Large language models and coding assistants

;;
;;
;; Large language models and coding assistants
;;

;; Author: Darren Syzling <dsyzling@gmail.com>
;; Keywords: 

;;;
;;; Code:
;; Use .authinfo for LLM passwords and keys
(require 'auth-source)

(defun get-llm-api-key (host)
  "Get the LLM API key for a specific HOST."
  (auth-source-pick-first-password :host host))

;;
;; Claude code within a vterm under Emacs.
;;
(require 'ds-claude)


(provide 'ds-llm)
