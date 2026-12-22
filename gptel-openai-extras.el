;;; gptel-openai-extras.el --- Extensions to the OpenAI API -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2026  Karthik Chikmagalur

;; Authors: Karthik Chikmagalur <karthikchikmagalur@gmail.com> and pirminj

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file adds support for Privategpt's Messages API and
;; Perplexity's Citations feature to gptel

;;; Code:
(require 'cl-generic)
(eval-when-compile (require 'cl-lib))
(require 'map)
(eval-and-compile
  (require 'gptel-request)
  (require 'gptel-openai)
  (require 'gptel-openai-responses))

(defvar json-object-type)

(declare-function prop-match-value "text-property-search" nil t)
(declare-function text-property-search-backward "text-property-search")
(declare-function json-read "json" ())



;;; Privategpt (Messages API)
(cl-defstruct (gptel-privategpt (:constructor gptel--make-privategpt)
                               (:copier nil)
                               (:include gptel-openai))
  context sources)

(defun gptel--privategpt-parse-sources (response)
  "Extract sources from a PrivateGPT RESPONSE, as a display string."
  (cl-loop with source-alist
           for source across (map-nested-elt response '(:choices 0 :sources))
           for name = (map-nested-elt source '(:document :doc_metadata :file_name))
           for page = (map-nested-elt source '(:document :doc_metadata :page_label))
           do (push page (alist-get name source-alist nil nil #'equal))
           finally return
           (cl-loop for (file-name . file-pages) in source-alist
                    for pages = (delete-dups (delq nil file-pages))
                    if pages
                    collect (format "- %s (page %s)" file-name (mapconcat #'identity pages ", "))
                    into source-items
                    else collect (format "- %s" file-name) into source-items
                    finally return (mapconcat #'identity (cons "\n\nSources:" source-items) "\n"))))

;; FIXME(tool) add tool use
(cl-defmethod gptel-curl--parse-stream ((_backend gptel-privategpt) info)
  "Parse the PrivateGPT response stream with request plist INFO."
  (let* ((content-strs))
    (condition-case nil
        (while (re-search-forward "^data:" nil t)
          (save-match-data
            (if (looking-at " *\\[DONE\\]")
                (when-let* ((sources-string (plist-get info :sources)))
                  (push sources-string content-strs))
              (let ((response (gptel--json-read)))
		(unless (or (plist-get info :sources)
                            (not (gptel-privategpt-sources (plist-get info :backend))))
                  (plist-put info :sources (gptel--privategpt-parse-sources response)))
		(let* ((delta (map-nested-elt response '(:choices 0 :delta)))
		       (content (plist-get delta :content)))
		  (push content content-strs))))))
      (error
       (goto-char (match-beginning 0))))
    (apply #'concat (nreverse content-strs))))

;; FIXME(tool) add tool use
(cl-defmethod gptel--parse-response ((_backend gptel-privategpt) response info)
  "Parse a PrivateGPT RESPONSE and return its text, with sources.
Sources are included in INFO."
  (let ((response-string (map-nested-elt response '(:choices 0 :message :content)))
        (sources-string (and (gptel-privategpt-sources (plist-get info :backend))
                             (gptel--privategpt-parse-sources response))))
    (concat response-string sources-string)))

(cl-defmethod gptel--request-data ((_backend gptel-privategpt) prompts)
  "JSON encode PROMPTS for sending to ChatGPT."
  (let ((prompts-plist
         `(:model ,(gptel--model-name gptel-model)
	   :messages [,@prompts]
	   :use_context ,(or (gptel-privategpt-context gptel-backend) :json-false)
	   :include_sources ,(or (gptel-privategpt-sources gptel-backend) :json-false)
           :stream ,(or gptel-stream :json-false))))
    (when (and gptel-system-prompt
               (not (gptel--model-capable-p 'nosystem)))
      (plist-put prompts-plist :system gptel-system-prompt))
    (when gptel-temperature
      (plist-put prompts-plist :temperature gptel-temperature))
    (when gptel-max-tokens
      (plist-put prompts-plist :max_tokens gptel-max-tokens))
    ;; Merge request params with model and backend params.
    (gptel--merge-plists
     prompts-plist
     (gptel-backend-request-params gptel-backend)
     (gptel--model-request-params  gptel-model))))


;;;###autoload
(cl-defun gptel-make-privategpt
    (name &key curl-args stream key request-params
          (header
           (lambda (_info)
             (when-let* ((key (gptel--get-api-key)))
	       `(("Authorization" . ,(concat "Bearer " key))))))
          (host "localhost:8001")
          (protocol "http")
	  (models '(private-gpt))
          (endpoint "/v1/chat/completions")
          (context t) (sources t))
  "Register a PrivateGPT backend for gptel with NAME.

Keyword arguments:

CURL-ARGS (optional) is a list of additional Curl arguments.

HOST (optional) is the API host, \"localhost:8001\" by default.

MODELS is a list of available model names.

STREAM is a boolean to toggle streaming responses, defaults to
false.

PROTOCOL (optional) specifies the protocol, https by default.

ENDPOINT (optional) is the API endpoint for completions, defaults to
\"/v1/messages\".

HEADER (optional) is for additional headers to send with each
request.  It should be an alist or a function that returns an
alist, like:
 ((\"Content-Type\" . \"application/json\"))

KEY is a variable whose value is the API key, or function that
returns the key.

CONTEXT and SOURCES: if true (the default), use available context
and provide sources used by the model to generate the response.

REQUEST-PARAMS (optional) is a plist of additional HTTP request
parameters (as plist keys) and values supported by the API.  Use
these to set parameters that gptel does not provide user options
for."
  (declare (indent 1))
  (let ((backend (gptel--make-privategpt
                  :curl-args curl-args
                  :name name
                  :host host
                  :header header
                  :key key
                  :models models
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :url (if protocol
                           (concat protocol "://" host endpoint)
                         (concat host endpoint))
                  :context context
                  :sources sources)))
    (prog1 backend
      (setf (alist-get name gptel--known-backends
                       nil nil #'equal)
            backend))))


;;; Perplexity
(cl-defstruct (gptel-perplexity (:constructor gptel--make-perplexity)
				(:copier nil)
				(:include gptel-openai)))

(defsubst gptel--perplexity-parse-citations (citations)
  "Format CITATIONS as a display string for Perplexity responses."
  (let ((counter 0))
    (concat "\n\nCitations:\n"
            (mapconcat (lambda (url)
                         (setq counter (1+ counter))
                         (format "[%d] %s" counter url))
                       citations "\n"))))

(cl-defmethod gptel--parse-response ((_backend gptel-perplexity) response _info)
  "Parse Perplexity response RESPONSE."
  (let ((response-string (cl-call-next-method))
        (citations-string (when-let* ((citations (map-elt response :citations)))
			    (gptel--perplexity-parse-citations citations))))
    (concat response-string citations-string)))

(cl-defmethod gptel-curl--parse-stream ((_backend gptel-perplexity) info)
  "Parse a Perplexity API data stream with INFO.

If available, collect citations at the end and include them with
the response."
  (let ((resp (cl-call-next-method)))
    (unless (plist-get info :citations)
      (save-excursion
        (goto-char (point-max))
        (when (search-backward (plist-get info :uuid)
                               (line-beginning-position) t)
          (forward-line 0)
          (when (re-search-backward "^data: " nil t)
            (goto-char (match-end 0))
            (ignore-errors
              (when-let* ((chunk (gptel--json-read))
                          (citations (map-elt chunk :citations)))
                (plist-put info :citations t)
                (setq resp (concat resp (gptel--perplexity-parse-citations
                                         citations)))))))))
    resp))

;;;###autoload
(cl-defun gptel-make-perplexity
    (name &key curl-args stream key
          (header
           (lambda (_info)
             (when-let* ((key (gptel--get-api-key)))
               `(("Authorization" . ,(concat "Bearer " key))
                 ("X-Pplx-Integration" . "gptel")))))
          (host "api.perplexity.ai")
          (protocol "https")
          ;; https://docs.perplexity.ai/guides/model-cards
          (models '(sonar sonar-pro sonar-reasoning sonar-reasoning-pro sonar-deep-research))
          (endpoint "/chat/completions")
          request-params)
  "Register a Perplexity backend for gptel with NAME.

Keyword arguments:

HOST (optional) is the API host, \"api.perplexity.ai\" by default.

MODELS is a list of available model names.

STREAM is a boolean to toggle streaming responses.

PROTOCOL (optional) specifies the protocol, https by default.

ENDPOINT (optional) is the API endpoint for completions.

HEADER (optional) is for additional headers to send with each
request.  It should be an alist or a function that returns an
alist.

KEY is a variable whose value is the API key, or function that
returns the key.

REQUEST-PARAMS (optional) is a plist of additional HTTP request
parameters.

The remaining keyword arguments, including CURL-ARGS, are
optional.  For their meanings see `gptel-make-openai'."
  (declare (indent 1))
  (let ((backend (gptel--make-perplexity
                  :curl-args curl-args
                  :name name
                  :host host
                  :header header
                  :key key
                  :models models
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :url (if protocol
                           (concat protocol "://" host endpoint)
                         (concat host endpoint)))))
    (prog1 backend
      (setf (alist-get name gptel--known-backends
                       nil nil #'equal)
            backend))))

;;; Deepseek
(cl-defstruct (gptel-deepseek (:include gptel-openai)
                              (:copier nil)
                              (:constructor gptel--make-deepseek)))

(cl-defmethod gptel--parse-buffer :around ((_backend gptel-deepseek) _max-entries)
  "Merge successive prompts in the prompts list that have the same role.

The Deepseek API requires strictly alternating roles (user/assistant) in messages."
  (let* ((prompts (cl-call-next-method))
         (index prompts))
    (prog1 prompts
      (while index
        (let ((p1 (car index))
              (p2 (cadr index))
              (rest (cdr index)))
          (when (and p2 (equal (plist-get p1 :role)
                               (plist-get p2 :role)))
            ;; Blocks to be merged must both be text blocks
            ;; and not tool calls
            (when-let* ((content1 (plist-get p1 :content))
                        (content2 (plist-get p2 :content)))
              (plist-put
               p1 :content
               (if (vectorp content1)
                   ;; Case [(:type "text" :text "...")]
                   (vconcat content1 [(:type "text" :text "\n")] content2)
                 (concat content1 "\n" content2))) ;all strings
              (setcdr index (cdr rest))))
          (setq index (cdr index)))))))

(cl-defmethod gptel--request-data :around ((_backend gptel-deepseek) _prompts)
  "Modify how structured output JSON schema is specified for Deepseek.

This method wraps the main `gptel--request-data' implementation
to move the JSON schema from the response format to the system
message."
  (let ((prompts-plist (cl-call-next-method)))
    (when gptel--schema
      (let ((response-format
             (prin1-to-string (plist-get prompts-plist :response_format))))
        (plist-put prompts-plist :response_format (list :type "json_object"))
        (cl-callf (lambda (system)
                    (concat system
                            "\n\n<response_format>Required JSON schema for response:\n\n"
                            response-format "\n</response_format>"))
            (plist-get (aref (plist-get prompts-plist :messages) 0) :content))))
    prompts-plist))

;;;###autoload
(cl-defun gptel-make-deepseek
    (name &key curl-args stream key request-params
          (header (lambda (_info)
                    (when-let* ((key (gptel--get-api-key)))
                      `(("Authorization" . ,(concat "Bearer " key))))))
          (host "api.deepseek.com")
          (protocol "https")
          (endpoint "/v1/chat/completions")
          (models '((deepseek-flash
                     :description "Smallest DeepSeek model with native visual understanding"
                     :capabilities (media tool-use reasoning url)
                     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
                     :context-window 1000
                     :input-cost 0.15
                     :output-cost 0.6)
                    (deepseek-v4-pro
                     :description "Flagship DeepSeek model for complex reasoning and high-quality text generation"
                     :capabilities (tool-use reasoning)
                     :context-window 1000
                     :input-cost 0.66
                     :output-cost 1.98)
                    (deepseek-v4-flash
                     :description "DEPRECATED: Use deepseek-flash instead."
                     :capabilities (tool-use reasoning)
                     :context-window 1000
                     :input-cost 0.15
                     :output-cost 0.6)
                    (deepseek-v4-flash-vision-exp
                     :description "DEPRECATED: Use deepseek-flash instead."
                     :capabilities (media tool-use reasoning url)
                     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
                     :context-window 1000
                     :input-cost 0.15
                     :output-cost 0.6))))
  "Register a DeepSeek backend for gptel with NAME.

CURL-ARGS, STREAM, KEY, REQUEST-PARAMS, HEADER, HOST, PROTOCOL,
ENDPOINT and MODELS are all optional; for their meanings, see
`gptel-make-openai'."
  (declare (indent 1))
  (let ((backend (gptel--make-deepseek
                  :name name
                  :host host
                  :header header
                  :key key
                  :models (gptel--process-models models)
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :curl-args curl-args
                  :url (concat protocol "://" host endpoint))))
    (setf (alist-get name gptel--known-backends nil nil #'equal) backend)
    backend))

;;; OpenCode
(cl-defstruct (gptel-opencode (:include gptel-openai)
                              (:copier nil)
                              (:constructor gptel--make-opencode)))

(defvar gptel--session-id)

(defun gptel--opencode-session-id (info)
  "Return the OpenCode session ID for the request described by INFO.

The ID is stored in `gptel--session-id', so it is generated once per
gptel conversation and reused when the saved chat is restored."
  (with-current-buffer (plist-get info :buffer)
    (or gptel--session-id
        (setq gptel--session-id
              (format "ses_%s" (md5 (format "%s%s%s"
                                            (buffer-name)
                                            (float-time)
                                            (random))))))))

(defun gptel--opencode-default-header (info)
  "Return the default HTTP headers for an OpenCode request.
INFO is the request info plist."
  (let ((headers `(("x-opencode-session"
                    . ,(gptel--opencode-session-id info)))))
    (if-let* ((key (gptel--get-api-key)))
        (cons `("Authorization" . ,(concat "Bearer " key)) headers)
      headers)))

(defconst gptel--opencode-models
  '((deepseek-v4.1-flash
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1000
     :input-cost 0.15
     :output-cost 0.6)
    (deepseek-v4-pro
     :capabilities (tool-use json reasoning)
     :context-window 1000
     :input-cost 0.66
     :output-cost 1.98)
    (glm-5.2
     :capabilities (tool-use json reasoning)
     :context-window 1000
     :input-cost 1.4
     :output-cost 4.4)
    (glm-5.3
     :capabilities (tool-use json reasoning)
     :context-window 1000
     :input-cost 1.4
     :output-cost 4.4)
    (grok-4.7
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png")
     :context-window 500
     :input-cost 2
     :output-cost 6)
    (muse-spark-1.2-contributor
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1049
     :input-cost 0.1
     :output-cost 0.2)
    (muse-spark-1.3-contributor
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1049
     :input-cost 0.1
     :output-cost 0.2)
    (glm-5.3-flash
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png")
     :context-window 1000
     :input-cost 0.15
     :output-cost 0.5)
    (gpt-5.6-luna
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1050
     :input-cost 0.2
     :output-cost 1.2)
    (gpt-6-luna
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1050
     :input-cost 0.1
     :output-cost 0.5)
    (claude-haiku-5-5
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1000
     :input-cost 0.1
     :output-cost 0.5)
    (hy3
     :capabilities (tool-use reasoning)
     :context-window 256
     :input-cost 0.14
     :output-cost 0.58)
    (hy4-preview
     :capabilities (tool-use reasoning)
     :context-window 1024
     :input-cost 0.834
     :output-cost 2.501)
    (kimi-k2.7-code
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "image/bmp" "image/heic" "image/heif")
     :context-window 262
     :input-cost 0.95
     :output-cost 4)
    (kimi-k3
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "image/bmp" "image/heic" "image/heif")
     :context-window 1049
     :input-cost 3
     :output-cost 15)
    (mimo-v2.6-flash
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "image/bmp")
     :context-window 1049
     :input-cost 0.14
     :output-cost 0.28)
    (mimo-v2.6-pro
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "image/bmp")
     :context-window 1049
     :input-cost 0.435
     :output-cost 0.87)
    (minimax-m3
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1000
     :input-cost 0.3
     :output-cost 1.2)
    (minimax-m3.1-flash
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1000
     :input-cost 0.15
     :output-cost 0.6)
    (longcat-2.0
     :capabilities (tool-use reasoning)
     :context-window 1000
     :input-cost 0.3
     :output-cost 1.2)
    (step-5-preview
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1000
     :input-cost 1
     :output-cost 2.7)
    (beam-free
     :capabilities (tool-use json reasoning)
     :context-window 1049
     :input-cost 0
     :output-cost 0)
    (qwen3.8-max
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/webp" "image/bmp" "image/tiff" "image/heic")
     :context-window 1000
     :input-cost 2
     :output-cost 6)
    (qwen3.8-flash
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/webp" "image/bmp" "image/tiff" "image/heic")
     :context-window 1000
     :input-cost 0.15
     :output-cost 0.47)
    (qwen3.7-plus
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/webp" "image/bmp" "image/tiff" "image/heic")
     :context-window 1000
     :input-cost 0.4
     :output-cost 1.6)
    (kimi-k3.1-pro
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp" "image/bmp" "image/heic" "image/heif")
     :context-window 1049
     :input-cost 2
     :output-cost 10)
    (iceman-contributor-free
     :capabilities (tool-use reasoning)
     :context-window 262
     :input-cost 0
     :output-cost 0)
    (gemini-4-argon
     :capabilities (media tool-use json reasoning)
     :mime-types ("image/jpeg" "image/png" "image/webp" "image/heic" "image/heif")
     :context-window 1049
     :input-cost 2
     :output-cost 10)
    (hy4
     :capabilities (media tool-use reasoning)
     :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
     :context-window 1049
     :input-cost 0.834
     :output-cost 2.501)
    (longcat-2.5-free
     :capabilities (tool-use reasoning)
     :context-window 1000
     :input-cost 0
     :output-cost 0))
  "List of models available through OpenCode Go.

Model metadata is taken from <https://opencode.ai/inference/go/v1/models>.
For the keys and their meanings, see `gptel--openai-models'.")

;;;###autoload
(cl-defun gptel-make-opencode
    (name &key curl-args stream key request-params
          (header #'gptel--opencode-default-header)
          (host "opencode.ai")
          (protocol "https")
          (endpoint "/inference/go/openai/v1/chat/completions")
          (models gptel--opencode-models))
  "Register an OpenCode backend for gptel with NAME.

This provides access to OpenCode Go and OpenCode Console
(pay-as-you-go) models through the OpenAI Chat Completions API.
Requests include the `x-opencode-session' header required by
OpenCode Go, with a stable session ID for each gptel conversation.
The ID is saved with the chat state and reused when the saved chat
is restored.

Keyword arguments:

KEY is a variable whose value is the API key, or function that
returns the key.

STREAM is a boolean to toggle streaming responses, defaults to
false.

ENDPOINT (optional) defaults to the OpenCode Go chat-completions
endpoint.  For pay-as-you-go, use
\"/inference/openai/v1/chat/completions\".

The remaining keyword arguments (CURL-ARGS, REQUEST-PARAMS,
HEADER, HOST, PROTOCOL and MODELS) are optional; for their
meanings see `gptel-make-openai'."
  (declare (indent 1))
  (let ((backend (gptel--make-opencode
                  :name name
                  :host host
                  :header header
                  :key key
                  :models (gptel--process-models models)
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :curl-args curl-args
                  :url (concat protocol "://" host endpoint))))
    (setf (alist-get name gptel--known-backends nil nil #'equal) backend)
    backend))

;;; xAI
;;;###autoload
(cl-defun gptel-make-xai
    (name &key curl-args stream key request-params
          (header (lambda (_info)
                    (when-let* ((key (gptel--get-api-key)))
                      `(("Authorization" . ,(concat "Bearer " key))))))
          (host "api.x.ai")
          (protocol "https")
          (endpoint "/v1/chat/completions")
          (models
           '((grok-4.7
              :description "Frontier model for coding, agentic tasks, and knowledge work. The most capable Grok model."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png")
              :context-window 500
              :input-cost 2
              :output-cost 6)

             (grok-4.6
              :description "Previous frontier model for coding, agentic tasks, and knowledge work."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png")
              :context-window 500
              :input-cost 2
              :output-cost 6)

             (grok-4.5
              :description "Coding model for agentic software, engineering, and workflow tasks."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
              :context-window 500
              :input-cost 2
              :output-cost 6)

             (grok-4.3
              :description "Fast, lower-cost model with strong tool calling and instruction following. 1M context."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
              :context-window 1000
              :input-cost 1.25
              :output-cost 2.5)

             (grok-4.20
              :description "Fast agentic model with strict prompt adherence."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png")
              :context-window 1000
              :input-cost 1.25
              :output-cost 2.5)

             (grok-4.20-non-reasoning
              :description "Non-reasoning variant of Grok 4.20, optimized for speed and prompt adherence."
              :capabilities (tool-use json media)
              :mime-types ("image/jpeg" "image/png")
              :context-window 1000
              :input-cost 1.25
              :output-cost 2.5)

             (grok-4.20-multi-agent
              :description "Multi-agent variant of Grok 4.20; agents collaborate in parallel on deep research."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png")
              :context-window 1000
              :input-cost 1.25
              :output-cost 2.5)

             (grok-build-0.1
              :description "Coding model for agentic software, engineering, and workflow tasks. 256k context."
              :capabilities (tool-use json media reasoning)
              :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
              :context-window 256
              :input-cost 1
              :output-cost 2))))
  "Register an xAI backend for gptel with NAME.

Keyword arguments:

KEY is a variable whose value is the API key, or function that
returns the key.

STREAM is a boolean to toggle streaming responses, defaults to
false.

The remaining keyword arguments (CURL-ARGS, REQUEST-PARAMS,
HEADER, HOST, PROTOCOL, ENDPOINT and MODELS) are optional; for
their meanings see `gptel-make-openai'."
  (declare (indent 1))
  (let ((backend (gptel--make-deepseek
                  :name name
                  :host host
                  :header header
                  :key key
                  :models (gptel--process-models models)
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :curl-args curl-args
                  :url (concat protocol "://" host endpoint))))
    (setf (alist-get name gptel--known-backends nil nil #'equal) backend)
    backend))

;;; Meta
(defconst gptel--meta-media-mime-types
  '("image/png" "image/jpeg" "image/jpg" "image/gif" "image/webp"
    "image/x-icon" "application/pdf"
    "video/mp4" "audio/mpeg" "audio/wav"
    "text/plain" "application/json" "application/jsonl"))

;;;###autoload
(cl-defun gptel-make-meta
    (name &key curl-args stream key request-params
          (header (lambda (_info)
                    (when-let* ((key (gptel--get-api-key)))
                      `(("Authorization" . ,(concat "Bearer " key))))))
          (host "api.meta.ai")
          (protocol "https")
          (endpoint "/v1/responses")
          (models
           `((muse-spark-1.3
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049      ; 1048576 tokens, in thousands
              :input-cost 1.25
              :output-cost 4.25
              :cutoff-date "2026-01")
             (muse-spark-1.2
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049
              :input-cost 1.25
              :output-cost 4.25
              :cutoff-date "2026-01")
             (muse-spark-1.1
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049
              :input-cost 1.25
              :output-cost 4.25
              :cutoff-date "2026-01")
             (muse-ember-1.1
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049
              :input-cost 0.07
              :output-cost 0.35
              :cutoff-date "2026-01")
             (muse-ember-1.0
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049
              :input-cost 0.10
              :output-cost 0.50
              :cutoff-date "2026-01")
             (muse-wonder-1.0
              :capabilities (media tool-use responses-api)
              :mime-types ,gptel--meta-media-mime-types
              :context-window 1049
              :input-cost 4.00
              :output-cost 20.00
              :cutoff-date "2026-01"))))
  "Register a Meta backend for gptel with NAME.

The Meta API uses the OpenAI Responses API.

Keyword arguments:

KEY is a variable whose value is the API key, or function that
returns the key.

STREAM is a boolean to toggle streaming responses, defaults to
false.

The remaining keyword arguments (CURL-ARGS, REQUEST-PARAMS,
HEADER, HOST, PROTOCOL, ENDPOINT and MODELS) are optional; for
their meanings see `gptel-make-openai'."
  (declare (indent 1))
  (let ((backend (gptel--make-openai-responses
                  :name name
                  :host host
                  :header header
                  :key key
                  :models (gptel--process-models models)
                  :protocol protocol
                  :endpoint endpoint
                  :stream stream
                  :request-params request-params
                  :curl-args curl-args
                  :url (if protocol
                           (concat protocol "://" host endpoint)
                         (concat host endpoint)))))
    (setf (alist-get name gptel--known-backends nil nil #'equal) backend)
    backend))

(provide 'gptel-openai-extras)
;;; gptel-openai-extras.el ends here

;; Local Variables:
;; byte-compile-warnings: (not docstrings)
;; End:
