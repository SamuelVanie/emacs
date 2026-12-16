(gptel-make-gemini "Gemini"
  :key (with-temp-buffer (insert-file-contents "~/.org/.gem_key") (string-trim (buffer-string)))
  :stream t)

(gptel-make-deepseek "DeepSeek"       ;Any name you want
  :stream t                           ;for streaming responses
  :key (with-temp-buffer (insert-file-contents "~/.org/.deep_key") (string-trim (buffer-string))))

(gptel-make-openai "qwen"
  :host "dashscope-intl.aliyuncs.com"
  :endpoint "/compatible-mode/v1/chat/completions"
  :protocol "https"
  :key (with-temp-buffer (insert-file-contents "~/.org/.qw_key") (string-trim (buffer-string)))
  :models '("qwen3-coder-flash" "qwen3-coder-plus" "qwen-plus-latest"))

(gptel-make-openai "zai"
  :host "api.z.ai"
  :endpoint "/api/coding/paas/v4/chat/completions"
  :stream t
  :protocol "https"
  :key (with-temp-buffer (insert-file-contents "~/.org/.zai_key") (string-trim (buffer-string)))
  :models '("glm-5.1" "glm-4.7" "glm-4-32b-0414-128k" "glm-4.5-air"))

(setq gptel-backend
      (gptel-make-openai "OpenRouter"
      	;; :online in the language slug to add the search plugin
      	:host "openrouter.ai"
      	:endpoint "/api/v1/chat/completions"
      	:stream t
      	:key (with-temp-buffer (insert-file-contents "~/.org/.openr_key") (string-trim (buffer-string)))
      	:models '(
      		  (anthropic/claude-haiku-4.5 :input-cost 1 :output-cost 5)
      		  (anthropic/claude-sonnet-4.6 :input-cost 3 :output-cost 15)
      		  (anthropic/claude-opus-4.6 :input-cost 5 :output-cost 25)
                  
      		  (xiaomi/mimo-v2.5-pro :input-cost 1 :output-cost 3)
                  
      		  (deepseek/deepseek-v4-pro :input-cost 0.435 :output-cost 0.87)
      		  (deepseek/deepseek-v4-flash :input-cost 0.14 :output-cost 0.28)
                  
      		  (google/gemini-3.1-flash-lite-preview :input-cost 0.25 :output-cost 1.5)
      		  (google/gemini-3.1-pro-preview :input-cost 2 :output-cost 12)
      		  (google/gemini-3.5-flash :input-cost 1.5 :output-cost 9)
                  
      		  (minimax/minimax-m2.7 :input-cost 0.3 :output-cost 1.2)
                  
      		  (moonshotai/kimi-k2.6 :input-cost 0.75 :output-cost 3.5)
                  
      		  (openai/gpt-4.1 :input-cost 2 :output-cost 8)
      		  (openai/gpt-5.2 :input-cost 1.75 :output-cost 14)
      		  (openai/gpt-5.1-codex :input-cost 1.25 :output-cost 10)
      		  (openai/gpt-5.4-nano :input-cost 0.2 :output-cost 1.25)
                  
      		  (qwen/qwen3.5-35b-a3b :input-cost 0.1625 :output-cost 1.3)
      		  (qwen/qwen3-coder-flash :input-cost 0.3 :output-cost 1.50)
      		  (qwen/qwen3-coder-plus :input-cost 1 :output-cost 5)
      		  (qwen/qwen3.7-max :input-cost 2.5 :output-cost 7.5)
                  
      		  (switchpoint/router :input-cost 0.85 :output-cost 3.40)
      		  (x-ai/grok-4.3 :input-cost 1.25 :output-cost 2.5)
                  
      		  (z-ai/glm-4.7 :input-cost 0.4 :output-cost 1.5)
      		  (z-ai/glm-5.1 :input-cost 1.05 :output-cost 3.5)
      		  ))
      )

(gptel-make-anthropic "Anthropic"
  :key (with-temp-buffer (insert-file-contents "~/.org/.ant_key") (string-trim (buffer-string)))
  :stream t)

(defvar my/gptel-copilot-model-ids
  '(
    gpt-6.1-terra
    claude-haiku-5.5
    claude-sonnet-5.5
    gemini-4-hydrogen
    gemini-4-carbon
    gpt-5.3-codex
    gpt-6-luna
    gpt-6.2-sol
    kimi-k3
    mai-code-2
    mai-code-2-flash)
  "Copilot model ids to expose in gptel.")

(defvar my/gptel-copilot-reasoning-levels
  '("low" "medium" "high" "xhigh" "max")
  "Valid Copilot `reasoning_effort' values.")

(require 'gptel-gh)

(defvar my/gptel-copilot-responses-model-ids
  '(gpt-6.1-terra gpt-6-luna gpt-6.2-sol mai-code-2 mai-code-2-flash)
  "Additional Responses API models not yet in gptel's Copilot catalog.
Keep explicit entries here for newer models; other unknown models use
Chat Completions.  Known models use gptel's per-model capabilities.")

;; GitHub's default-tier USD prices per million tokens, not cached-token
;; prices or long-context rates.  Gemini 4 Carbon's promotional rate ends
;; December 1, 2026; MAI Code 2 rates change May 17, 2027.  See:
;; https://docs.github.com/en/copilot/reference/copilot-billing/models-and-pricing
(defvar my/gptel-copilot-model-costs
  '((gpt-6.1-terra 1 5)
    (claude-haiku-5.5 0.1 0.5)
    (claude-sonnet-5.5 2 10)
    (gemini-4-hydrogen 1.5 7.5)
    (gemini-4-carbon 2 10)
    (gpt-5.3-codex 1.75 14)
    (gpt-6-luna 0.1 0.5)
    (gpt-6.2-sol 2 10)
    (kimi-k3 3 15)
    (mai-code-2 0.5 2.5)
    (mai-code-2-flash 0.05 0.25))
  "Copilot model IDs and their default input and output token prices.")

(defun my/gptel-copilot-models ()
  "Return Copilot specs with supported API capabilities and token prices."
  (mapcar (lambda (id)
            (let ((spec (or (copy-tree (assq id gptel--gh-models))
                            (list id
                                  :description (format "Copilot model %s" id)
                                  :capabilities
                                  (append '(media tool-use)
                                          (when (memq id my/gptel-copilot-responses-model-ids)
                                            '(responses-api)))
                                  :mime-types '("image/jpeg" "image/png" "image/gif" "image/webp"))))
                  (cost (assq id my/gptel-copilot-model-costs)))
              (when cost
                (setcdr spec (plist-put (cdr spec) :input-cost (nth 1 cost)))
                (setcdr spec (plist-put (cdr spec) :output-cost (nth 2 cost))))
              spec))
          my/gptel-copilot-model-ids))

;; Single backend; model ids are sent unmodified.
(defvar my/gptel-copilot-backend
  (gptel-make-gh-copilot "Copilot"
    :models (my/gptel-copilot-models))
  "The Copilot gptel backend.")

;; Refresh capabilities on reload even when the defvar backend already exists.
(setf (gptel-backend-models my/gptel-copilot-backend)
      (gptel--process-models (my/gptel-copilot-models)))

(defun my/gptel-copilot-set-reasoning (level)
  "Set `reasoning_effort' LEVEL in the Copilot backend's request params.
With an empty LEVEL, remove the parameter.  The model name is never
changed; the level is only sent via `request-params'."
  (interactive
   (list (completing-read "Reasoning effort (empty for default): "
                          my/gptel-copilot-reasoning-levels nil nil)))
  (when (and (not (string-empty-p level))
             (not (member level my/gptel-copilot-reasoning-levels)))
    (user-error "Invalid reasoning level: %s" level))
  (setf (gptel-backend-request-params my/gptel-copilot-backend)
        (unless (string-empty-p level)
          (list :reasoning_effort level)))
  (message "Copilot reasoning effort: %s"
           (if (string-empty-p level) "default" level)))

;; ;; local models
(gptel-make-openai "lmstudio"
  :host "127.0.0.1:1234"
  :endpoint "/v1/chat/completions"
  :protocol "http"
  :stream t
  :key "dummy"
  :models '(
      	    qwen/qwen2.5-coder-14b
      	    deepseek-coder-6.7b-instruct
      	    qwen/qwen3-vl-8b
      	    essentialai/rnj-1
            ))
