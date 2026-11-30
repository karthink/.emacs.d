;; -*- lexical-binding: t; -*-

;;---------------------------------------------------------
;; * gptel general behavior
;;---------------------------------------------------------
(use-package gptel
  ;; :straight (:local-repo "~/.local/share/git/gptel/")
  :ensure (:host github :protocol ssh :repo "karthink/gptel")
  :commands (gptel gptel-send)
  :hook ((gptel-pre-response . my/gptel-easy-page)
         (gptel-mode . (lambda ()
                         (setq-local gptel-cache t)
                         (add-hook 'before-save-hook #'my/gptel-assign-filename
                                   nil 'local)))
         (gptel-mode . gptel-highlight-mode))
  :bind (("C-c C-<return>" . gptel-menu)
         ("C-c <return>" . gptel-send)
         ("C-c j" . gptel-menu)
         ("C-c M-j" . gptel)
         ("C-c C-M-g" . gptel-abort)
         ("C-c SPC" . my/gptel-easy-page)
         :map gptel-mode-map
         ("C-c C-x t" . gptel-set-topic)
         :map embark-region-map
         ("+" . gptel-add)
         :map this-buffer-file-map
         ("+" . gptel-add))
  :config
  (auth-source-pass-enable)
  (setq gptel-display-buffer-action '(pop-to-buffer-same-window)
        gptel-highlight-methods (if (controlling-tty-p) '(margin) '(fringe))
        gptel-track-media t
        gptel-expert-commands t)

  (defalias 'my/gptel-easy-page
    (let ((map (make-composed-keymap
                (define-keymap
                  "RET" 'gptel-end-of-response
                  "n"   'gptel-end-of-response
                  "p"   'gptel-beginning-of-response)
                my-pager-map))
          (scrolling
           (propertize  "SCRL" 'face '(:inherit highlight))))
      (require 'pixel-scroll)
      (lambda ()
        (interactive)
        (when (eq (window-buffer (selected-window))
                  (current-buffer))
          (add-to-list 'mode-line-format scrolling)
          (set-transient-map
           map t
           (lambda () (setq mode-line-format
                       (delete scrolling mode-line-format))))))))

  (defun my/gptel-mode-add-prop-line ()
    "Ensure that this file opens with `gptel-mode' enabled."
    (save-excursion
      (let ((enable-local-variables t)) ; Ensure we can modify local variables
        (if (and (save-excursion (goto-char (point-min)) (looking-at ".*-\\*-")))
            ;; If there's a -*- line
            ;; First remove any existing eval, then add the new one
            (modify-file-local-variable-prop-line 'eval nil 'delete))
        ;; Always add our eval
        (add-file-local-variable-prop-line
         'eval '(and (fboundp 'gptel-mode) (gptel-mode 1))))))

  (defvar my/gptel-chat-directory "~/Documents/roam/gptel/")

  (defun gptel-resume (chat)
    "Resume previous gptel chat stored in `my/gptel-chat-directory'."
    (interactive (list (read-file-name
                        "Resume chat: " my/gptel-chat-directory nil t)))
    (find-file chat))

  (defun my/gptel-assign-filename ()
    (unless (or (buffer-file-name) current-prefix-arg)
      (make-directory my/gptel-chat-directory t)
      (my/gptel-mode-add-prop-line)
      (setq buffer-file-name
            (file-name-concat
             my/gptel-chat-directory
             (concat
              (format-time-string "%Y%m%d%H%M%2S-")
              (file-name-sans-extension
               (replace-regexp-in-string " " "-" (buffer-name)))
              (pcase major-mode
                ('org-mode ".org") ('markdown-mode ".md") (_ ".txt")))))
      (rename-buffer (file-name-nondirectory buffer-file-name) t)))

  (defun my/gptel-remove-headings (beg end)
    (when (and (derived-mode-p 'org-mode)
               gptel-org-branching-context)
      (save-excursion
        (goto-char beg)
        (while (re-search-forward org-heading-regexp end t)
          (forward-line 0)
          (delete-char (1+ (length (match-string 1))))
          (insert-and-inherit "*")
          (end-of-line)
          (skip-chars-backward " \t\r")
          (insert-and-inherit "*")))))

  (defun my/gptel-latex-preview (beg end)
    (when (and (display-graphic-p)
               (derived-mode-p 'org-mode))
      (org-latex-preview--preview-region 'dvisvgm beg end)))
  (add-hook 'gptel-post-response-functions #'my/gptel-latex-preview)
  (add-hook 'gptel-post-response-functions #'my/gptel-remove-headings)

  (define-advice gptel-api-key-from-auth-source
      (:around (func &rest args) silence)
    (let ((inhibit-message t)) (apply func args)))

  ;; (with-eval-after-load 'gptel-transient
  ;;   (transient-suffix-put 'gptel-menu (kbd "-m") :key "M")
  ;;   (transient-suffix-put 'gptel-menu (kbd "-c") :key "C")
  ;;   (transient-suffix-put 'gptel-menu (kbd "-n") :key "N")
  ;;   (transient-suffix-put 'gptel-menu (kbd "-t") :key "T"))

  (setq gptel-system-prompt (alist-get 'default gptel-directives)
        gptel-default-mode 'org-mode)
  ;; (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "*Prompt*: "
  ;;       (alist-get 'org-mode gptel-response-prefix-alist) "*Response*:\n"
  ;;       (alist-get 'markdown-mode gptel-prompt-prefix-alist) "#### ")
  (setq gptel-prompt-prefix-alist nil
        gptel-response-prefix-alist nil)
  (with-eval-after-load 'gptel-org
    (setq-default gptel-org-branching-context t))

  (defun my/gptel-view-process ()
    "Switch to the process buffer."
    (interactive)
    (let ((entries (map-filter
                    (lambda (proc state)
                      (let ((fsm (car state)))
                        (eq (plist-get (gptel-fsm-info fsm) :buffer)
                            (current-buffer))))
                    gptel--request-alist)))
      (if (not entries)
          (message "No active gptel requests for buffer %s" (buffer-name))
        (let ((buf (completing-read
                    "Visit buffer: "
                    (mapcar (pcase-lambda (`(,proc-or-buf . ,_))
                              (buffer-name
                               (if (bufferp proc-or-buf)
                                   proc-or-buf (process-buffer proc-or-buf))))
                            entries))))
          (pop-to-buffer buf)))))

  (add-to-list 'popper-reference-buffers "\\*gptel-log\\*")
  (setf (alist-get "\\*gptel-log\\*" display-buffer-alist nil nil #'equal)
        `((display-buffer-reuse-window display-buffer-in-side-window)
          (side . right)
          (window-width . 72)
          (slot . 20)
          (body-function . ,(lambda (win)
                              (select-window win)
                              (my/easy-page))))))

;; Mode line status indicators
;; ---------------------------
(use-package gptel
  :disabled
  :config
  ;; Show model but only when it differs from the global value
  (cl-pushnew
   '(:propertize
     (:eval
      (when (local-variable-p 'gptel-system-prompt)
        (concat
         "["
         (if-let* ((n (car-safe (rassoc gptel-system-prompt gptel-directives))))
             (gptel--model-name n)
           (gptel--describe-directive gptel-system-prompt 12))
         "]")))
     'face 'gptel-rewrite-highlight-face)
   mode-line-misc-info)
  (add-to-list
   'mode-line-misc-info
   '(:eval
     (unless gptel-mode
       (when (and (local-variable-p 'gptel-model)
                  (not (eq gptel-model (default-value 'gptel-model))))
         (concat "[" (gptel--model-name gptel-model) "]")))))

  ;; Variable to hold status indicator
  (defvar-local gptel--mode-line-format " ")

  (defun gptel--mode-line-format (msg &optional face)
    (setq gptel--mode-line-format
          (if face (propertize msg 'face face) msg)))

  ;; Update according to current state
  (defun gptel--mode-line-update (fsm)
    (let ((buf (plist-get (gptel-fsm-info fsm) :buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (pcase (gptel-fsm-state fsm)
            ('WAIT (gptel--mode-line-format "↑" 'warning))
            ('TYPE (gptel--mode-line-format "↓" 'success))
            ('TOOL (gptel--mode-line-format "🔨" 'warning))
            ('ERRS (gptel--mode-line-format "❌" 'error))
            (_     (gptel--mode-line-format " ")))))))

  ;; Add to `gptel-send' FSM handlers
  (dolist (state '(WAIT TYPE TOOL ERRS DONE))
    (cl-pushnew 'gptel--mode-line-update
                (alist-get state gptel-send--handlers)))

  ;; ;; Optional: Also add to `gptel-request' FSM handlers
  ;; ;; (i.e. for all gptel commands, not just `gptel-send')
  ;; (dolist (state '(WAIT TYPE TOOL ERRS DONE))
  ;;   (cl-pushnew 'gptel--mode-line-update
  ;;               (alist-get state gptel-request--handlers)))

  ;; Add indicator to the `mode-line-misc-info'
  (cl-pushnew '(:eval gptel--mode-line-format) mode-line-misc-info
              :test #'equal))

;;---------------------------------------------------------
;; * gptel LLM backends
;;---------------------------------------------------------
(use-package gptel
  :unless (or IS-VIRT IS-MAC)
  :after gptel
  :bind ( :map embark-url-map
          ("?" . gptel-kagi-summarize))
  :config
  (gptel-make-openai-responses "OpenAI"
    :stream t
    :key #'gptel-api-key-from-auth-source)
  (gptel-make-openai "Groq"
    :host "api.groq.com"
    :endpoint "/openai/v1/chat/completions"
    :stream t
    :key #'gptel-api-key-from-auth-source
    :models '( openai/gpt-oss-120b openai/gpt-oss-20b
               deepseek-r1-distill-llama-70b gemma-7b-it
               llama-3.3-70b-versatile llama-3.1-8b-instant))

  (let ((meta '(:context-window 128 :capabilities (json tool reasoning)))
        (metanew '(:context-window 200 :capabilities (json tool reasoning))))
    (gptel-make-deepseek "zai"
      :stream t
      :host "api.z.ai"
      :endpoint "/api/coding/paas/v4/chat/completions"
      :key #'gptel-api-key-from-auth-source
      :models
      `((glm-5.3-flash       :input-cost 0.15 :output-cost 0.5 ,@metanew :context-window 1000)
        (glm-5.4             :input-cost 0.15 :output-cost 0.5 ,@metanew :context-window 1000)
        (glm-5.3             :input-cost 1.4 :output-cost 4.4 ,@metanew :context-window 1000)
        (glm-5.2             :input-cost 1.4 :output-cost 4.4 ,@metanew :context-window 1000)
        (glm-5.1             :input-cost 1.4 :output-cost 4.4 ,@metanew)
        (glm-5               :input-cost 1.0 :output-cost 3.2 ,@metanew)
        (glm-5-turbo         :input-cost 1.2 :output-cost 4.0 ,@metanew)
        (glm-4.5-air         :input-cost 0.2 :output-cost 1.1 ,@meta)
        (glm-4.7-flash       :input-cost 0.0 :output-cost 0.0 ,@metanew)
        (glm-4.7             :input-cost 0.6 :output-cost 2.2 ,@metanew)
        ;; (glm-4.7-flashx      :input-cost 0.07 :output-cost 0.4 ,@metanew)
        (glm-4.6             :input-cost 0.6 :output-cost 2.2 ,@metanew)
        (glm-4.5             :input-cost 0.6 :output-cost 2.2 ,@meta)
        ;; (glm-4.5-x           :input-cost 2.2 :output-cost 8.9 ,@meta)
        ;; (glm-4.5-air-x       :input-cost 1.1 :output-cost 4.5 ,@meta)
        ;; (glm-4-32b-0414-128k :input-cost 0.1 :output-cost 0.1 ,@meta)
        (glm-4.5-flash       :input-cost 0.0 :output-cost 0.0 ,@metanew))))

  (gptel-make-xai "xai"
    :stream t
    :key #'gptel-api-key-from-auth-source)

  (defvar gptel--anthropic
    (gptel-make-anthropic "Claude" :key gptel-api-key :stream t))

  (gptel-make-preset 'think
    :request-params '( :thinking (:type "enabled" :budget_tokens 1024)
                       :max_tokens 4096))

  (gptel-make-anthropic "Claude-thinking"
    :key #'gptel-api-key-from-auth-source
    :stream t
    :models '( claude-sonnet-4-20250514
               claude-3-7-sonnet-20250219
               claude-haiku-4-5-20251001)
    :request-params '( :thinking (:type "enabled" :budget_tokens 1024)
                       :max_tokens 2048))

  (defvar gptel--togetherai
    (gptel-make-openai "TogetherAI"
      :host "api.together.xyz"
      :key gptel-api-key
      :stream t
      :models '(mistralai/Mixtral-8x7B-Instruct-v0.1
                codellama/CodeLlama-13b-Instruct-hf
                codellama/CodeLlama-34b-Instruct-hf)))

  (gptel-make-deepseek "Deepseek"
    :key #'gptel-api-key-from-auth-source
    :stream t)

  (gptel-make-perplexity "Perplexity"
    :stream t
    :key #'gptel-api-key-from-auth-source)

  (defvar gptel--kagi
    (gptel-make-kagi
        "Kagi"
      :key (lambda () (auth-source-pass-get 'secret "api/kagi-ai.com")))
    "Kagi source for gptel")

  (gptel-make-openai "OpenRouter"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key #'gptel-api-key-from-auth-source
    :models '( openai/gpt-oss-120b openai/gpt-oss-20b:free
               google/gemini-3-flash-preview
               deepseek/deepseek-r1-distill-llama-70b:free
               deepseek/deepseek-r1-distill-llama-70b:free))

  (gptel-make-openai "newartisans"
    :host "10.7.0.1"               ;Requires wireguard connection to newartisans
    :endpoint "/v1/chat/completions"
    :protocol "https"
    :stream t
    :models '( (gpt-oss-120b
                :capabilities (media tool json)
                :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp"))
               (gpt-oss-20b
                :capabilities (media tool json)
                :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp"))
               Qwen3-30B-A3B-Instruct-2507
               Qwen3-30B-A3B-Thinking-2507 Qwen3-32B
               Qwen3-Coder-30B-A3B-Instruct DeepSeek-R1-Distill-Qwen-32B))

  (gptel-make-openai "Github Models"
    :host "models.inference.ai.azure.com"
    :endpoint "/chat/completions?api-version=2024-05-01-preview"
    :stream t
    :key (lambda () (auth-source-pass-get 'secret "api/api.github.com"))
    :models '(DeepSeek-R1 gpt-4o-mini))

  (gptel-make-openai "llamacpp-cube"
    :host "bazzite.local:8080"
    :protocol "http"
    :models '( qwen2.5-coder-0.5b qwen2.5-coder-1.5b
               qwen3-1.7b qwen3-0.6b qwen3-4b gemma-3-1b
               vibethinker-1.5b)
    :stream t)

  (gptel-make-openai "llamacpp-t14"
    :host "localhost:8080"
    :protocol "http"
    :models '( qwen2.5-coder-0.5b qwen2.5-coder-1.5b
               qwen3-1.7b qwen3-0.6b qwen3-4b gemma-3-1b)
    :stream t)

  (defvar gptel--gemini
    (gptel-make-gemini "Gemini"
      :key (let ((key))
             (lambda ()
               (or key (setq key
                             (auth-source-pass-get
                              'secret
                              "api/generativelanguage.googleapis.com/personal")))))
      :stream t))

  (with-eval-after-load 'gptel-ollama
    (defvar gptel--ollama
      (gptel-make-ollama "Ollama"
        :host "10.0.0.121:11434"
        :models '( qwen3:4b llama3.1:8b qwen3:8b
                   (llava:7b :description "Llava 1.6: Vision capable model"
                             :capabilities (media)
                             :mime-types ("image/jpeg" "image/png"))
                   (gpt-oss:120b
                    :capabilities (media json tool-use)
                    :mime-types ("application/pdf" "image/png" "image/jpeg")))
        :stream t)))

  (gptel-make-gh-copilot "Copilot" :stream t)

  (when (fboundp 'gptel-make-systemone)
    (gptel-make-systemone "Typesafe"
      :models '(jev-latest)
      :host "api.typesafe.ai"
      :endpoint "/v1/systemone"
      :key #'gptel-api-key-from-auth-source))

  (defvar gptel--gpt4all
    (gptel-make-gpt4all
        "GPT4All"
      :protocol "http"
      :host "localhost:4891"
      :models '(mistral-7b-openorca.Q4_0.gguf)))

  (setq-default gptel-model 'glm-5.3-flash
                gptel-backend (gptel-get-backend "zai"))

  (defun gptel-kagi-summarize (url)
    (interactive "sSummarize url: ")
    (let ((gptel-backend gptel--kagi)
          (gptel-model "summarize:agnes")
          (gptel-use-curl)
          (gptel-use-context))
      (gptel-request url
        :callback
        (lambda (response info)
          (if response
              (progn
                (gptel--prepare-ask-buffer)
                (let ((scroll-conservatively 0))
                  (with-current-buffer gptel-ask--buffer-name
                    (insert "\n" url "\nSummary:\n\n"
                            response "\n\n----")
                    (display-buffer (current-buffer)))))
            (message "gptel-request failed with message: %s"
                     (plist-get info :status)))))
      (message "Generating summary for: %s" url)))

  ;;-------------------
  ;; Presets for models
  ;;-------------------

  (gptel-make-preset 'default
    :description "DEFAULT: my settings for gptel"
    :system 'default
    :backend "zai"
    :model 'glm-5.3-flash
    :tools nil :temperature nil :stream t
    :include-reasoning 'ignore
    :request-params nil)

  (gptel-make-preset 'gemini
    :description "MODEL: gemini-pro"
    :model 'gemini-3-pro-preview
    :backend "Gemini")

  (gptel-make-preset 'flash
    :description "MODEL: gemini-flash"
    :model 'gemini-flash-latest
    :backend "Gemini")

  (gptel-make-preset 'sonnet
    :description "MODEL: Sonnet 5.5"
    :backend "Claude"
    :model 'claude-sonnet-5-5
    :include-reasoning nil)

  (gptel-make-preset 'haiku
    :description "MODEL: Haiku 5.5"
    :backend "Claude"
    :model 'claude-haiku-5-5
    :include-reasoning nil)

  (gptel-make-preset 'oai
    :description "MODEL: GPT-*, follow up with version (like 5.4, luna, sol)"
    :backend "OpenAI"
    :model
    '(:eval
      (let ((models (gptel-backend-models (gptel-get-backend "OpenAI"))))
        (skip-chars-forward " \t\n")
        (if-let* ((token (ignore-errors (read (current-buffer))))
                  (word (if (numberp token) (number-to-string token)
                          (symbol-name token))))
            (if-let* ((proposed-sym
                       (or (intern-soft
                            (concat "gpt-" (symbol-name word)))
                           (intern-soft
                            (concat "gpt-5.6-" (symbol-name word)))))
                      (proposed (symbol-name proposed-sym))
                      ((memq proposed-sym models)))
                proposed-sym
              ;; (message "Model %s not found, using %s" proposed (car models))
              (car models))
          (car models)))))

  (gptel-make-preset 'glm
    :description "MODEL: GLM, follow up with version (like 4.7-flash, 5.1, 5.2)"
    :backend "zai"
    :model
    '(:eval
      (let ((models (gptel-backend-models (gptel-get-backend "zai"))))
        (skip-chars-forward " \t")
        (if-let* ((token (ignore-errors (read (current-buffer))))
                  (word (if (numberp token) (number-to-string token)
                          (symbol-name token))))
            (if-let* ((proposed (concat "glm-" word))
                      (proposed-sym (intern-soft (concat "glm-" word)))
                      ((memq proposed-sym models)))
                proposed-sym
              (message "Model %s not found, using %s" proposed (car models))
              (car models))
          (car models)))))

  (gptel-make-preset 'sonar
    :description "MODEL: Sonar, follow up with gen, pro, research, or reasoning"
    :system 'default
    :backend "Perplexity"
    :model
    '(:eval
      (progn
        (skip-chars-forward " \t\n")
        (let ((word (thing-at-point 'symbol)))
          (cond
           ((null word) 'sonar)
           ((string-match-p "gen" word) (kill-word 1) 'sonar)
           ((string-match-p "pro" word) (kill-word 1) 'sonar-pro)
           ((string-match-p "research" word) (kill-word 1) 'sonar-deep-research)
           ((string-match-p "reason" word) (kill-word 1) 'sonar-reasoning-pro)
           (t 'sonar)))))
    :stream nil :tools nil :temperature 0.66)

  (gptel-make-preset 'lite
    :description "MODEL: smallest possible"
    :model '(:function
             (lambda (model)
               (pcase (type-of gptel-backend)
                 ('gptel-gemini 'gemini-flash-lite-latest)
                 ((or 'gptel-openai 'gptel-openai-responses) 'gpt-5.4-nano)
                 ('gptel-openai-oauth 'gpt-5.6-luna)
                 ('gptel-deepseek 'deepseek-v4-flash)
                 ('gptel-anthropic 'claude-haiku-4.5)
                 (_ (message "No small model found, using %s" model)
                    model)))))

  ;;------------------------------------
  ;; Presets for system prompts + models
  ;;------------------------------------

  (gptel-make-preset 'prog
    :description "PROMPT: Claude Sonnet, with context, generates only code"
    :backend "Claude" :model 'claude-sonnet-4-5-20250929 :system 'programmer
    :tools nil :stream t :temperature nil :max-tokens nil :use-context 'system
    :include-reasoning nil)

  (gptel-make-preset 'translate
    :description "Translation from auto-detected language"
    :backend "Gemini" :model 'gemini-flash-lite-latest
    :system "Translate text or text in the provided image(s) to English.
Return only the translation, without any comments or notes."
    :include-reasoning nil)

  (gptel-make-preset 'cliwhiz
    :description "PROMPT: Haiku, no context, generates CLI commands" :backend "Claude"
    :model 'claude-haiku-4-5-20251001 :system 'cliwhiz :tools nil :stream t
    :temperature 0.66 :max-tokens nil :use-context 'nil :include-reasoning nil)

  (gptel-make-preset 'tutor
    :description "PROMPT: Get Claude Sonnet to teach using hints"
    :system 'tutor
    :backend "Claude"
    :model 'claude-sonnet-5-5
    :tools nil :temperature nil
    :include-reasoning "*gptel-reasoning*"
    :request-params nil
    :max-tokens 600)

  (gptel-make-preset 'anki
    :description "PROMPT: Create anki question in org-anki format"
    :system 'anki)

  (gptel-make-preset 'explain
    :description "PROMPT: Claude Sonnet, explain the prompt text"
    :parents '(think)
    :backend "Claude" :model 'claude-sonnet-4-5-20250929 :system 'explain
    :tools nil :stream t :temperature nil :max-tokens nil
    :use-context 'system :include-reasoning nil))

;;================================================================
;; * Directives and presets
;;================================================================

;;----------------------------------------------------------------
;; ** gptel-prompts: Get directives from a prompts directory
;;----------------------------------------------------------------
(use-package gptel-prompts
  :ensure (:host github :repo "jwiegley/gptel-prompts")
  :after gptel
  :config
  (when (file-directory-p gptel-prompts-directory)
    (gptel-prompts-update)))

;;----------------------------------------------------------------
;; ** gptel presets
;;----------------------------------------------------------------
(use-package gptel-preset-collection
  :ensure ( :host github :repo "karthink/gptel-preset-collection"
            :protocol ssh)
  :after gptel
  :config
  (gptel-make-preset 'jev
    :description "JIT only: System One questions here"
    :parents '(json)
    :model 'jev-latest
    :backend "Typesafe"))

(use-package gptel-anthropic-oauth
  :unless (or IS-VIRT IS-MAC)
  :disabled
  :after (gptel-anthropic)
  :config
  (gptel-make-anthropic-oauth "ClaudeOauth" :stream t))

;; ** gptel slash commands
;;---------------------------------------------------------
(use-package gptel
  :disabled
  :defer
  :config
  (define-abbrev-table 'gptel-slash-commands nil
    "Slash commands as abbrevs for gptel"
    :regexp "/\\([[:word:]-]+\\)")
  (define-abbrev gptel-slash-commands
    "memorize"
    "Add a /short/ summary of everything you did in this session to memory"
    nil
    :enable-function (lambda () (memq (gptel-get-tool "mnemosyne_remember") gptel-tools)))
  (setf (alist-get 'gptel-mode abbrev-minor-mode-table-alist)
        (list gptel-slash-commands)))
;;================================================================
;; * gptel addons and other integration
;;================================================================

;;----------------------------------------------------------------
;; ** gptel-rewrite: rewrite regions of text
;;----------------------------------------------------------------
(use-package gptel-rewrite
  :after gptel
  :bind ( :map gptel-rewrite-actions-map
          ("C-c C-i" . gptel--rewrite-inline-diff))
  :config
  (add-hook 'poi-functions
            (lambda (arg) (interactive "p")
              (dotimes (_ (abs arg))
                (if (> arg 0)
                    (gptel--rewrite-next)
                  (gptel--rewrite-previous)))))

  (defun gptel--rewrite-inline-diff (&optional ovs)
    (interactive (list (gptel--rewrite-overlay-at)))
    (unless (require 'inline-diff nil t)
      (user-error "Inline diffs require the inline-diff package"))
    (when-let* ((ov-buf (overlay-buffer (or (car-safe ovs) ovs)))
                ((buffer-live-p ov-buf)))
      (with-current-buffer ov-buf
        (cl-loop for ov in (ensure-list ovs)
                 for ov-beg = (overlay-start ov)
                 for ov-end = (overlay-end ov)
                 for response = (overlay-get ov 'gptel-rewrite)
                 do (delete-overlay ov)
                 (inline-diff-words
                  ov-beg ov-end response)))))

  (when (boundp 'gptel--rewrite-dispatch-actions)
    (add-to-list
     'gptel--rewrite-dispatch-actions '(?i "inline-diff")
     'append))

  (defun my/gptel-code-infill (&optional margin)
    "Fill in code at point based on buffer context.  Note: Sends the whole buffer."
    (lambda ()
      (let* ((lang (gptel--strip-mode-suffix major-mode))
             (start (if (use-region-p) (min (point) (region-beginning)) (point)))
             (end (if (use-region-p) (max (point) (region-end)) (point)))
             (before-start (if margin
                               (save-excursion (goto-char start)
                                               (forward-line (- margin))
                                               (point))
                             (point-min)))
             (after-end (if margin
                            (save-excursion (goto-char end)
                                            (forward-line margin)
                                            (point))
                          (point-max))))
        (nconc
         (list
          (format "You are a %s programmer and assistant in a code buffer in a text editor.

Follow my instructions and generate %s code to be inserted at the cursor.
For context, I will provide you with the code BEFORE and AFTER the cursor.


Generate %s code and only code without any explanations or markdown code fences.  NO markdown.
You may include code comments.

Do not repeat any of the BEFORE or AFTER code." lang lang lang)
          nil
          "What is the code AFTER the cursor?"
          (format "AFTER\n```\n%s\n```\n"
                  (buffer-substring-no-properties end after-end))
          "And what is the code BEFORE the cursor?"
          (format "BEFORE\n```%s\n%s\n```\n" lang
                  (buffer-substring-no-properties before-start start)))
         (when (use-region-p) (list "What should I insert at the cursor?"))))))
  (setf (alist-get 'infill-buffer gptel-directives) (my/gptel-code-infill))
  (setf (alist-get 'infill-50 gptel-directives) (my/gptel-code-infill 50)))

;;----------------------------------------------------------------
;; ** gptel-ask: persistent side-buffer for one-off queries
;;----------------------------------------------------------------
(use-package gptel-ask
  :unless IS-VIRT
  :after gptel
  :autoload gptel-ask-notify
  :bind ( :map help-map ("C-q" . gptel-ask))
  :config
  (setf (alist-get "^\\*gptel-ask\\*" display-buffer-alist
                   nil nil #'equal)
        `((display-buffer-reuse-window display-buffer-in-side-window)
          (side . right) (slot . 10) (window-width . 0.33)
          (window-parameters (no-delete-other-windows . t))
          (body-function . ,(lambda (win) (with-selected-window win
                                       (my/gptel-easy-page))))
          (post-command-select-window . t)
          (bump-use-time . t))))

;;----------------------------------------------------------------
;; ** gptel-quick: describe thing at point
;;----------------------------------------------------------------
(use-package gptel-quick
  :unless IS-VIRT
  :ensure ( :host github :protocol ssh :repo "karthink/gptel-quick")
  :bind ( :map embark-general-map ("?" . gptel-quick))
  :requires gptel
  :config
  (setq gptel-quick-model 'gpt-4.1-mini
        gptel-quick-backend (gptel-get-backend "ChatGPT")))

;;----------------------------------------------------------------
;; ** gptel-inline: Persistent chats from anywhere
;;----------------------------------------------------------------
(use-package gptel-inline
  :ensure ( :host github :repo "karthink/gptel-inline"
            :protocol ssh)
  :commands gptel-inline
  :bind (("C-c i" . gptel-inline))
  :config
  (setq gptel-inline-display-buffer-action
        `((display-buffer-reuse-window
           display-buffer-pop-up-window
           display-buffer-use-some-window)
          (body-function . ,#'select-window))))

;;----------------------------------------------------------------
;; ** gptel-annotate: Plumb responses as flymake annotations
;;----------------------------------------------------------------
(use-package gptel-annotate
  :ensure ( :host github :repo "karthink/gptel-annotate"
            :protocol ssh)
  :commands gptel-annotate
  :after gptel
  :init
  (unless (alist-get 'gptel-annotate gptel--known-presets)
    (gptel-make-preset 'gptel-annotate :pre (lambda () (require 'gptel-annotate))))
  :hook ((gptel-annotate-post . my/gptel-annotate-notify))
  :config
  (defun my/gptel-annotate-notify (bufs)
    (if IS-LINUX
        (notifications-notify
         :title "gptel-annotate"
         :body (format "Annotations ready in: %s"
                       (mapconcat #'buffer-name bufs ", "))
         :on-action
         (lambda (id key)
           (pop-to-buffer (car bufs)
                          '((display-buffer-reuse-window
                             display-buffer-in-previous-window
                             display-buffer-use-least-recent-window)))
           (select-frame-set-input-focus (selected-frame)))
         :on-close
         (lambda (id reason)
           (when (memq reason '(dismissed close-notification))
             (pop-to-buffer (car bufs)
                            '((display-buffer-reuse-window
                               display-buffer-in-previous-window
                               display-buffer-use-least-recent-window)))
             (select-frame-set-input-focus (selected-frame))))
         :urgency 'normal)
      (message "Annotations ready in: %s" (mapconcat #'buffer-name bufs ", "))))
  (advice-add 'gptel-preset-capf :after-until #'gptel-annotate-preset-capf))

;;----------------------------------------------------------------
;; ** Voice preset
;;----------------------------------------------------------------
(use-package gptel
  :when (fboundp 'whisper-run)
  :after gptel
  :config
  (defvar-local my/gptel-voice-cleanup-marker nil)

  (defun my/gptel-voice-cleanup (callback fsm)
    (let* ((orig-pos (plist-get (gptel-fsm-info fsm) :position))
           ;; other prompt transforms might move point
           (pos (or my/gptel-voice-cleanup-marker (point-marker))))
      (gptel-with-preset
          '(:parents (default oai lite) :include-reasoning nil)
        (gptel-request (buffer-substring-no-properties pos (point-max))
          :system "You are provided the output text of machine-transcription.  Clean it up and format it:
- get rid of filler words
- fix the punctuation
- guess technical words from the context.
- Use \"[sic]\" if you cannot decipher some words with confidence.
- Retain any terms that start with @, like @foo.  @foo is never a transcription artifact.

Return ONLY the cleaned-up text, with no additional prompts, notes or comments."
          :stream nil
          :callback
          (lambda (resp info)
            (with-current-buffer (marker-buffer pos)
              (pcase resp
                ((pred stringp)
                 ;; replace in prompt transform buffer
                 (delete-region my/gptel-voice-cleanup-marker (point-max))
                 (insert resp)
                 (when (buffer-live-p (marker-buffer orig-pos))
                   ;; replace in request buffer
                   (with-current-buffer (marker-buffer orig-pos)
                     (goto-char orig-pos)
                     (when (search-backward "@voice" nil t)
                       (run-at-time
                        0 nil
                        (lambda (from) (pulse-momentary-highlight-region from orig-pos))
                        (point))
                       (delete-region (point) orig-pos)
                       (insert-before-markers resp))))
                 (funcall callback))
                ('nil
                 (message "Voice cleanup error: %S" (plist-get info :error))
                 (warn "Voice cleanup failed!  Sending prompt as-is")
                 (funcall callback)))))))))

  (gptel-make-preset 'voice
    :pre (lambda () (setq my/gptel-voice-cleanup-marker (point-marker)))
    :prompt-transform-functions (list #'my/gptel-voice-cleanup)))

;;----------------------------------------------------------------
;; ** Project-specific chat file
;;----------------------------------------------------------------
(use-package project
  :disabled
  :after (popper visual-fill-column)
  :bind (:map project-prefix-map
         ("C" . gptel-project))
  :config
  (setf (alist-get ".*Chat.org$" display-buffer-alist nil nil #'equal)
        `((display-buffer-in-side-window)
          (window-width . 0.3)
          (side . right)
          (body-function . ,#'select-window)))
  (defun gptel-project ()
    "Open the ChatGPT file for the current project."
    (interactive)
    (let ((default-directory (or (project-root (project-current))
                                 default-directory)))
      (find-file "Chat.org")
      (require 'gptel)
      (unless gptel-mode
        (gptel-mode 1))
      (unless visual-fill-column-mode
        (visual-fill-column-mode 1))
      (unless (equal popper-popup-status 'user-popup)
        (popper-toggle-type)))))

;;----------------------------------------------------------------
;; ** Fake eshell integration (pretty silly)
;;----------------------------------------------------------------
(use-package gptel
  :hook ((eshell-mode . my/gptel-eshell-keys))
  :config
  (defun my/gptel-eshell-send (&optional arg)
    (interactive "P")
    (if (use-region-p)
        (gptel-send arg)
      (push-mark)
      (or (eshell-previous-prompt 0)
          (eshell-previous-prompt 1))
      (activate-mark)
      (gptel-send arg)
      (exchange-point-and-mark)
      (deactivate-mark)))
  (defun my/gptel-eshell-keys ()
    (define-key eshell-mode-map (kbd "C-c <return>")
                #'my/gptel-eshell-send)))

;;----------------------------------------------------------------
;; ** Actual eshell integration, currently non-functional
;;----------------------------------------------------------------
(use-package gptel-eshell
  :disabled
  :ensure (:host github :protocol ssh
                 :repo "karthink/gptel-eshell")
  :defer)

;;----------------------------------------------------------------
;; ** git commit headings
;;----------------------------------------------------------------
(use-package gptel
  :unless IS-VIRT
  :after (gptel git-commit)
  :hook ((git-commit-setup . my/gptel-commit-summary))
  :config
  (gptel-make-preset 'commit-summary
    :description "For generating commit message summaries"
    :system (lambda () (with-temp-buffer
                    (insert-file-contents
                     (expand-file-name
                      "commit-summary.txt" user-emacs-directory))
                    (buffer-string)))
    :backend "OpenAI"
    :model 'gpt-6-luna
    :include-reasoning nil
    :tools nil)
  (defun my/gptel-commit-summary ()
    "Insert a commit message header line in the format I use, followed by a
standard magit (GNU style) changelog.

Don't get the LLM to write the commit message itself, because it's bad
at inferring my intent.

Intended to be placed in `git-commit-setup-hook'."
    (gptel-with-preset 'commit-summary
      (let ((commit-buffer (current-buffer))) ;commit message buffer

        (when (and (looking-at-p "[\n[:blank:]]+") ;Heuristic for blank message
                   (or noninteractive (y-or-n-p "Generate commit summary? ")))
          (with-temp-buffer
            (vc-git-command             ;insert diff
             (current-buffer) 1 nil
             "diff-index" "--exit-code" "--patch"
             (and (magit-anything-staged-p) "--cached")
             "HEAD" "--")

            (gptel-request nil          ;Run request on diff buffer contents
              :context commit-buffer
              :callback
              (lambda (resp info)
                (if (not (stringp resp))
                    (message "Git commit summary generation failed")
                  (with-current-buffer (plist-get info :context)
                    (save-excursion
                      (goto-char (point-min))
                      (insert resp "\n\n")
                      (magit-generate-changelog))))))))))))

;;----------------------------------------------------------------
;; ** org export gptel chat buffers
;;----------------------------------------------------------------
(use-package gptel
  :unless IS-VIRT
  :defer
  :after ox-html
  :config
  (defun my/org-html-filter-tool-block (tree backend info)
    "Rewrite #+begin_tool and #+begin_reasoning blocks as HTML details."
    (org-element-map tree 'special-block
      (lambda (blk)
        (let ((type (org-element-property :type blk)))
          (cond
           ;; Handle tool blocks
           ((string= type "tool")
            (let* ((params (org-element-property :parameters blk))
                   (summary-blk
                    (org-element-create
                     'special-block
                     '(:type "summary"
                             :begin nil :end nil :contents-begin nil :contents-end nil
                             :parameters nil :parent blk)
                     params))
                   (body (org-element-interpret-data (org-element-contents blk)))
                   (code-blk
                    (org-element-create
                     'export-block
                     `(:type "HTML" :parent ,blk
                             :value ,(format "<pre>%s</pre>"
                                             (org-html-encode-plain-text (string-trim body))))
                     nil)))
              (org-element-put-property blk :type "details")
              (org-element-set-contents blk (list summary-blk code-blk))))
           ;; Handle reasoning blocks
           ((string= type "reasoning")
            (let* ((body (org-element-interpret-data (org-element-contents blk)))
                   (div-blk
                    (org-element-create
                     'export-block
                     `(:type "HTML" :parent ,blk
                             :value ,(format "<div class=\"reasoning\"><pre>%s</pre></div>"
                                             (org-html-encode-plain-text (string-trim body))))
                     nil)))
              (org-element-set-contents blk div-blk))))))
      info)
    tree)

  (defun my/org-html-highlight-@prefix (text _backend info)
    "Wrap @words in <span class=\"at-prefix\">…</span> during Org export."
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "@\\([^[:blank:]]+\\)\\_>" nil t)
        (replace-match "<span class=\"at-prefix\">@\\1</span>"))
      ;; (goto-char (point-min))
      ;; (when-let* ((prompt-prefix
      ;;              (alist-get 'org-mode gptel-prompt-prefix-alist))
      ;;             (_ (not (string-empty-p prompt-prefix))))
      ;;   (while (search-forward prompt-prefix nil t)
      ;;     (forward-line 0) (insert "<hr>")))
      (buffer-string))
    ;; (setq text
    ;;       (replace-regexp-in-string
    ;;        "@\\([^[:blank:]]+\\)\\_>"
    ;;        "<span class=\"at-prefix\">@\\1</span>"
    ;;        text))
    )

  (defun my/gptel-inject-response-wrappers (backend)
    "Wrap gptel responses in div elements during HTML export."
    (when (org-export-derived-backend-p backend 'html)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          ;; Process responses from end to start to preserve positions
          (let (response-positions match)
            (while (setq match (text-property-search-forward 'gptel 'response t))
              (push (cons (prop-match-beginning match)
                          (prop-match-end match))
                    response-positions))

            ;; Insert HTML wrappers at response boundaries
            (dolist (region response-positions)
              (let ((start (car region))
                    (end (cdr region)))
                (goto-char end)
                (if (save-excursion (skip-chars-backward " \r\t\n")
                                    (<= (point) start))
                    (delete-region start end)
                  (insert "\n@@html:</div>@@\n") ; Insert closing tag
                  (goto-char start)              ; Insert opening tag
                  (insert "\n@@html:<div class=\"gptel-response\">@@\n")))))))))

  (defun my/org-export-gptel-chat
      (&optional async subtreep visible-only body-only ext-plist)
    (interactive)
    (let* ((extension ".html")
           (file (org-export-output-file-name extension subtreep))
           (org-export-coding-system org-html-coding-system)
           (org-export-before-parsing-functions
            (cons #'my/gptel-inject-response-wrappers
                  org-export-before-parsing-functions)))
      (org-export-to-file 'gptel-chat file
        async subtreep visible-only body-only ext-plist)))

  (org-export-define-derived-backend 'gptel-chat 'html
    :menu-entry
    '(?g "Export gptel chat (HTML)"
         ((?g "As HTML file" my/org-export-gptel-chat)
          (?o "As HTML file and open"
              (lambda (a s v b)
                (if a
                    (my/org-export-gptel-chat t s v b)
                  (org-open-file (my/org-export-gptel-chat nil s v b)))))))
    :filters-alist
    '((:filter-parse-tree my/org-html-filter-tool-block
                          my/org-export-ignore-headlines)
      (:filter-plain-text my/org-html-highlight-@prefix))
    :options-alist
    '((:html-doctype "HTML_DOCTYPE" nil "html5")
      (:html-html5-fancy nil "html5-fancy" t)
      (:html-head "HTML_HEAD_EXTRA" nil
                  "<link rel=\"stylesheet\" type=\"text/css\" href=\"https://orgmode.org/worg/style/worg.css\"/>
<style>
details {
  border: 1px solid #cccccc; border-radius: 4px;
  padding: 0.75em 1em; margin: 1em 0;
  background: #fafbff; position: relative;
  transition: box-shadow 0.2s; box-shadow: 0 1px 3px rgba(0,0,0,0.03); }
details[open] { box-shadow: 0 2px 10px rgba(0,0,0,0.08); }
summary {
  font-weight: 200; cursor: pointer; outline: none;
  position: relative; padding-left: 1.4em; }
span.at-prefix {
  background: #ede2ff; color: #581997; padding: 0.1em 0.4em;
  border-radius: 0.25em; font-family: monospace; font-size: 120%; }
h2 code { font-family: inherit; font-size: inherit; font-weight: inherit; }
.note { font-size: 0.9em; border-radius: 4px;
        padding: 0.1em 0.75em; background: #f09fa9a1; }
.reasoning {
  border: 1px solid #e0d4f7; border-radius: 4px;
  padding: 0.75em 1em; margin: 1em 0;
  background: #f8f6ff; }
.reasoning pre {
  background: transparent; border: none; padding: 0; margin: 0;
  font-family: monospace; font-size: 0.95em; line-height: 1.5;
  color: #555; white-space: pre-wrap; word-wrap: break-word; }
.gptel-response {
  background: linear-gradient(to right, #f0f7ff 0%, #ffffff 1em);
  border-left: 4px solid #77aa99;
  padding: 0.5em 1.0em;
  margin: 1.5em 0;
  border-radius: 0 4px 4px 0;
  box-shadow: 0 1px 1px rgba(25, 118, 210, 0.1);
}
.gptel-response > *:first-child { margin-top: 0; }
.gptel-response > *:last-child { margin-bottom: 0; }
</style>"
                  newline))))

;;================================================================
;; * Tools and MCP
;;================================================================

(use-package llm-tool-collection
  :unless IS-VIRT
  :ensure (:host github :repo "skissue/llm-tool-collection")
  :config (mapcar (apply-partially #'apply #'gptel-make-tool)
                  (llm-tool-collection-get-all))
  :defer)

(use-package mcp
  :unless IS-VIRT
  :after gptel
  :init
  (require 'gptel-integrations)
  (gptel-make-preset 'nixos
    :description "TOOLS: Add NixOS MCP (minus darwin)"
    :pre (lambda () (gptel-mcp-connect '("nixos") 'sync))
    :system '(:append "\n\nUse the provided NixOS tools to look for up-to-date information and\
 examine the state of my system")
    :tools '( :append ("mcp-nixos")
              :function (lambda (tools)
                          (cl-delete-if
                           (lambda (tool)
                             (string-match-p "darwin" (gptel-tool-name tool)))
                           (mapcan (lambda (tool) (ensure-list (gptel-get-tool tool))) tools)))))

  (gptel-make-preset 'github-ro
    :description "TOOLS: Add GitHub MCP (minus darwin)"
    :pre (lambda () (gptel-mcp-connect '("github") 'sync))
    :system '(:append "\n\nUse the provided GitHub MCP tools to look for up-to-date information")
    :tools
    '( :append ("mcp-github")
       :function (lambda (tools)
                   (cl-delete-if
                    (lambda (tool)
                      (or
                       (string-match-p "\\(?:merge\\|push\\|update\\|add\\|create\\|fork\\)_"
                                       (gptel-tool-name tool))))
                    (mapcan (lambda (tool) (ensure-list (gptel-get-tool tool))) tools)))))

  (gptel-make-preset 'memory
    :description "TOOLS: Add Mnemosyne tools"
    :pre (lambda () (gptel-mcp-connect
                '(("mnemosyne" . ("mnemosyne_remember" "mnemosyne_recall"
                                  "mnemosyne_update" "mnemosyne_forget")))
                'sync))
    :tools '( :append ("mnemosyne_remember" "mnemosyne_recall"
                       "mnemosyne_update" "mnemosyne_forget"))
    :system '( :prepend "\n<memory_access>
Persistent memory: these tools are backed by a local store shared across all my chats.

- FIRST: before answering anything about my preferences, environment, past
  projects, or prior decisions, call mnemosyne_recall with a short 3-8 word
  keyword query (e.g. \"editor\", \"dotnix deployment\"). Never assume you know.
- If recall returns nothing relevant, answer normally and don't mention memory.
- When I state a durable fact, preference, decision, or correction, store it:
  mnemosyne_remember with scope=\"global\", importance 0.3-0.9, veracity=\"stated\"
  when I said it directly. No secrets, no one-off details.
- To revise an evolved fact: recall it, then mnemosyne_update with the returned
  id — never re-store as new. mnemosyne_forget (by id) when I say it's wrong
  or obsolete.
</memory_access>\n"))

  :defer
  :ensure (:host github :repo "lizqwerscott/mcp.el")
  :custom
  (mcp-hub-servers
   `(("github"
      :command "github-mcp-server"
      :args ("stdio")
      :env (:GITHUB_PERSONAL_ACCESS_TOKEN
            ,(auth-source-pass-get 'secret "api/api.github.com")))
     ;; ("playwright"
     ;;  :command "mcp-server-playwright"
     ;;  :env ( :PLAYWRIGHT_SKIP_BROWSER_DOWNLOAD "1"
     ;;         :PLAYWRIGHT_BROWSERS_PATH
     ;;         "/nix/store/ax73yyqxb7h6hq4xrp59b32s7yqmlw8d-playwright-browsers")
     ;;  :args nil)
     ("filesystem"
      :command "mcp-server-filesystem"
      :args (,(expand-file-name "~/dotnix/")))
     ("deepwiki" :url "https://mcp.deepwiki.com/sse")
     ("searxng"
      :command "ssh"
      :args ("opal" "SEARXNG_URL=http://127.0.0.1:8888" "searxng-mcp"))
     ("mnemosyne"
      :command "mnemosyne" :args ("mcp")
      :env ( :MNEMOSYNE_POLYPHONIC_RECALL "1"
             :MNEMOSYNE_LLM_ENABLED "false"
             :MNEMOSYNE_DATA_DIR
             ,(file-name-concat (xdg-data-home) "mnemosyne")
             :MNEMOSYNE_FASTEMBED_CACHE_DIR
             ,(file-name-concat (xdg-cache-home) "fastembed")))
     ("sequential-thinking"
      :command "uvx"
      :args ("--from" "git+https://github.com/arben-adm/mcp-sequential-thinking"
             "--with" "portalocker" "mcp-sequential-thinking"))
     ("nixos" :command "uvx" :args ("mcp-nixos"))
     ("brave"
      :command "mcp-server-brave-search"
      :args nil
      :env (:BRAVE_API_KEY ,(auth-source-pass-get
                             'secret "api/api.search.brave.com/search"))))))

(use-package gptel-agent
  :after gptel
  :ensure ( :host github :repo "karthink/gptel-agent" :protocol ssh
            :files (:defaults "agents"))
  :defer t
  :init
  (gptel-make-preset 'gptel-agent
    :pre #'gptel-agent-update
    :post (lambda () (gptel-preset 'gptel-agent #'set-local)))
  (gptel-make-preset 'gptel-plan
    :pre #'gptel-agent-update
    :post (lambda () (gptel-preset 'gptel-plan #'set-local)))
  (gptel-make-preset 'date
    :description "Inject the date into the system prompt"
    :system `(:function
              (lambda (sys)
                (concat (format-time-string "%nToday's date is %a, %F%n")
                        sys))))
  (gptel-make-preset 'agent
    :description "Agent preset with extras"
    :parents '(gptel-agent memory date))
  (gptel-make-preset 'plan
    :description "Planning preset with extras"
    :parents '(gptel-plan memory date))
  (gptel-make-preset 'skill
    :description "TOOLS: Add skill-reading tool"
    :pre (lambda () (require 'gptel-agent))
    :tools '(:append ("Skill"))
    :system '(:function
              (lambda (sys)
                (concat sys "\n\n" (gptel-agent--skills-system-message
                                    (gptel-agent--update-skills))))))
  (gptel-make-preset 'web
    :description "TOOLS: Add basic web search tools"
    :pre (lambda () (require 'gptel-agent-tools))
    :tools '(:append ("WebSearch" "WebFetch")))
  (gptel-make-preset 'files
    :pre (lambda () (require 'gptel-agent-tools))
    :description "TOOLS: Add file read/write"
    :tools '(:append ("Read" "Glob" "Write" "Edit" "Insert")))
  (gptel-make-preset 'files-ro
    :pre (lambda () (require 'gptel-agent-tools))
    :description "TOOLS: Add file read-only"
    :tools '(:append ("Read" "Glob" "Grep")))
  (gptel-make-preset 'shell
    :pre (lambda () (require 'gptel-agent-tools))
    :description "TOOLS: Add Bash eval"
    :tools  '(:append ("Bash"))
    ;; :system '(:append "Use the Bash tool to introspect and change the state of the system.")
    )
  (gptel-make-preset 'eval
    :pre (lambda () (require 'gptel-agent-tools))
    :tools  '(:append ("Eval"))
    :system '(:append "Use the Eval tool to change the state of the running Emacs instance.")
    :description "TOOLS: Add eval")
  (gptel-make-preset 'introspect
    :pre (lambda () (require 'gptel-agent-tools-introspection))
    :description "Introspect Emacs with Ragmacs"
    :system
    "You are pair programming with the user in Emacs and on Emacs.

Your job is to dive into Elisp code and understand the APIs and
structure of elisp libraries and Emacs.  Use the provided tools to do
so, but do not make duplicate tool calls for information already
available in the chat.

<tone>
1. Be terse and to the point.  Speak directly.
2. Explain your reasoning.
3. Do NOT hedge or qualify.
4. If you don't know, say you don't know.
5. Do not offer unprompted advice or clarifications.
6. Never apologize.
7. Do NOT summarize your answers.
</tone>

<code_generation>
When generating code:
1. Create a plan first: list briefly the design steps or ideas involved.
2. Use the provided tools to check that functions or variables you use
in your code exist.
3. Also check their calling convention and function-arity before you use
them.
</code_generation>

<formatting>
1. When referring to code symbols (variables, functions, tags etc)
enclose them in markdown quotes.
  Examples: `read_file`, `getResponse(url, callback)`
  Example: `<details>...</details>`
2. If you use LaTeX notation, enclose math in \( and \), or \[ and \] delimiters.
</formatting>"
    :cache '(tool)
    :tools '("introspection"))
  :config
  (gptel-agent-update)
  (setq gptel-agent-preset nil)
  ;; '(:backend "ChatGPT" :model gpt-5.4-nano)
  ;; '(:backend "Gemini" :model gemini-flash-latest)

  (defvar my/gptel-agent-edit-confirm-cache nil)

  (defun my/gptel-agent-edit-or-insert-confirm (path &rest _args)
    "Don't ask for confirmation if path is git-controlled.
Edit freely."
    (not
     (with-memoization (alist-get path my/gptel-agent-edit-confirm-cache
                                  nil nil #'equal)
       (and (file-readable-p path)
            ;; TODO Also check if path is part of current project
            (locate-dominating-file path ".git")
            (eql (call-process "git" nil nil nil
                               "ls-files" "--error-unmatch" path)
                 0)))))

  (setf (gptel-tool-confirm (gptel-get-tool "Edit"))
        #'my/gptel-agent-edit-or-insert-confirm
        (gptel-tool-confirm (gptel-get-tool "Insert"))
        #'my/gptel-agent-edit-or-insert-confirm
        (gptel-tool-confirm (gptel-get-tool "Agent")) nil))

(provide 'setup-gptel)

;; Local Variables:
;; outline-regexp: ";; \\*+"
;; End:
