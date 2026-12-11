;;; hoogle.el --- Search Haskell APIs from Emacs -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: haskell, tools

;;; Commentary:

;; `M-x hoogle' searches by name, type signature, or package filter.
;; Results preserve Hoogle's ranking.  RET opens Haddock documentation
;; in Emacs, and `o' visits the original page.

;;; Code:

(require 'browse-url)
(require 'button)
(require 'cl-lib)
(require 'dom)
(require 'json)
(require 'seq)
(require 'shr)
(require 'subr-x)
(require 'thingatpt)
(require 'url)
(require 'url-http)
(require 'url-util)

(defvar url-http-response-status)
(defvar url-http-end-of-headers)
;; On older Emacs versions, SHR fills paragraphs before visual-line-mode does.
(defvar shr-fill-text)
(declare-function evil-make-intercept-map "evil-core" (keymap &optional state aux))

(defgroup hoogle nil
  "Search Haskell APIs."
  :group 'tools)

(defcustom hoogle-server-url "https://hoogle.haskell.org/"
  "URL of the Hoogle server that receives search queries.
Set this to a Hoogle server you run if you use a private index."
  :type 'string)

(defcustom hoogle-result-limit 30
  "Maximum number of matches to fetch per search.
Hoogle servers cap the limit at 500."
  :type '(integer :match (lambda (_ value)
                           (and (integerp value) (<= 1 value 500)))))

(defcustom hoogle-request-timeout 20
  "Seconds to wait for a response from the Hoogle server."
  :type '(number :match (lambda (_ value) (and (numberp value) (> value 0)))))

(defface hoogle-name
  '((t :inherit (bold font-lock-function-name-face)))
  "Face for the declaration name in a result.")

(defface hoogle-origin
  '((t :inherit font-lock-type-face))
  "Face for the module or package that provides a declaration.")

(defface hoogle-summary
  '((t :inherit shadow))
  "Face for documentation previews and secondary metadata.")

(cl-defstruct hoogle--hit signature package module url docs)
(cl-defstruct hoogle--request timer response)

(defvar hoogle--history nil)
(defvar-local hoogle--query nil)
(defvar-local hoogle--count nil)
(defvar-local hoogle--pending nil)
(defvar-local hoogle--documented-hit nil)

(define-button-type 'hoogle-result
  'face nil
  'help-echo "Show Haddock documentation"
  'follow-link t
  'action #'hoogle-show-documentation)

(defun hoogle--html-body (html)
  (when (and (stringp html) (not (string-blank-p html)))
    (with-temp-buffer
      (insert html)
      (car (dom-by-tag (libxml-parse-html-region (point-min) (point-max))
                       'body)))))

(defun hoogle--inline-text (node &optional signature)
  (if (stringp node)
      node
    (let ((text (mapconcat (lambda (child) (hoogle--inline-text child signature))
                           (dom-children node) "")))
      (cond
       ((and signature (equal (dom-attr node 'class) "name"))
        (propertize text 'face 'hoogle-name))
       ((and signature (eq (dom-tag node) 'b))
        (propertize text 'face 'font-lock-keyword-face))
       ((eq (dom-tag node) 'br) " ")
       (t text)))))

(defun hoogle--doc-summary (body)
  "Extract a preview from BODY, including Haddock's unwrapped opening prose."
  (let* ((inline (seq-take-while
                  (lambda (node)
                    (or (stringp node)
                        (memq (dom-tag node)
                              '(a b br code em i span strong tt var))))
                  (dom-children body)))
         (intro (mapconcat #'hoogle--inline-text inline ""))
         (text (if (string-blank-p intro)
                   (hoogle--inline-text (dom-child-by-tag body 'p))
                 intro)))
    (truncate-string-to-width
     (string-trim (replace-regexp-in-string "[[:space:]\n\r]+" " " text))
     120 nil nil t)))

(defun hoogle--parse-hit (result base-url)
  (let* ((item (alist-get 'item result))
         (signature (string-trim (hoogle--inline-text (hoogle--html-body item) t)))
         (url (alist-get 'url result)))
    (when (string-empty-p signature)
      (error "Hoogle returned a result without a declaration"))
    (make-hoogle--hit
     :signature signature
     :package (alist-get 'name (alist-get 'package result))
     :module (alist-get 'name (alist-get 'module result))
     :url (when (and (stringp url) (not (string-empty-p url)))
            (url-expand-file-name url base-url))
     :docs (hoogle--html-body (alist-get 'docs result)))))

(defun hoogle--group-hits (hits)
  "Group equivalent declarations in HITS by their first appearance."
  (let ((groups (make-hash-table :test #'equal)) keys)
    (dolist (hit hits)
      (let ((key (if (and (hoogle--hit-module hit) (hoogle--hit-docs hit))
                     (list (hoogle--hit-signature hit) (hoogle--hit-package hit)
                           (hoogle--hit-docs hit))
                   hit)))
        (unless (gethash key groups) (push key keys))
        (push hit (gethash key groups))))
    (mapcar (lambda (key) (nreverse (gethash key groups))) (nreverse keys))))

(defun hoogle--insert-origin (hit &optional more)
  (let ((module (hoogle--hit-module hit))
        (package (hoogle--hit-package hit)))
    (when (or module package)
      (insert (propertize (or module package) 'face 'hoogle-origin))
      (when (and module package)
        (insert (propertize (concat "  ·  " package) 'face 'hoogle-summary)))
      (when more
        (insert (propertize (format "  +%d more" more) 'face 'hoogle-summary)))
      (insert "\n"))))

(defun hoogle--insert-result (hits)
  (let* ((start (point))
         (hit (car hits))
         (other-hits (cdr hits))
         (summary (hoogle--doc-summary (hoogle--hit-docs hit))))
    (insert (hoogle--hit-signature hit) "\n")
    (hoogle--insert-origin hit (when other-hits (length other-hits)))
    (unless (string-empty-p summary)
      (insert (propertize summary 'face 'hoogle-summary) "\n"))
    (make-text-button start (point) :type 'hoogle-result 'hoogle-hits hits)
    (insert "\n")))

(defun hoogle--hits-at-point ()
  (or (when-let* ((button (button-at (point))))
        (button-get button 'hoogle-hits))
      (user-error "Move point to a Hoogle result")))

(defun hoogle--current-hit ()
  (or hoogle--documented-hit (car (hoogle--hits-at-point))))

(defun hoogle--insert-link (label url)
  (insert-text-button label 'follow-link t 'help-echo url
                      'action (lambda (_) (browse-url url))))

(defun hoogle--insert-other-origins (hits)
  (when-let* ((links (seq-filter #'hoogle--hit-url hits)))
    (insert (propertize "Also in " 'face 'hoogle-summary))
    (dolist (hit links)
      (unless (eq hit (car links)) (insert "  ·  "))
      (hoogle--insert-link (hoogle--hit-module hit) (hoogle--hit-url hit)))
    (insert "\n")))

(defun hoogle-show-documentation (&optional button)
  "Show the Haddock documentation for the result at point or BUTTON."
  (interactive)
  (let* ((hits (if button (button-get button 'hoogle-hits) (hoogle--hits-at-point)))
         (hit (car hits))
         (url (hoogle--hit-url hit))
         (body (hoogle--hit-docs hit)))
    (pop-to-buffer (get-buffer-create "*Hoogle Documentation*"))
    (unless (derived-mode-p 'hoogle-documentation-mode)
      (hoogle-documentation-mode))
    (setq hoogle--documented-hit hit)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (hoogle--hit-signature hit) "\n")
      (hoogle--insert-origin hit)
      (when url
        (hoogle--insert-link "Open Haddock page" url)
        (insert "\n"))
      (hoogle--insert-other-origins (cdr hits))
      (insert "\n")
      (if body
          (let ((shr-inhibit-images t)
                (shr-use-colors nil)
                (shr-use-fonts nil)
                (shr-fill-text nil))
            (shr-insert-document
             `(div nil ,@(when url `((base ((href . ,url))))) ,body)))
        (insert "Hoogle has no documentation excerpt for this result.\n"))
      (goto-char (point-min))
      (set-buffer-modified-p nil))))

(defun hoogle-browse-result ()
  "Visit the current result's Haddock page using `browse-url'."
  (interactive)
  (let ((url (hoogle--hit-url (hoogle--current-hit))))
    (unless url (user-error "Hoogle did not provide a URL for this result"))
    (browse-url url)))

(defun hoogle-copy-signature ()
  "Copy the current result's declaration to the kill ring."
  (interactive)
  (kill-new (substring-no-properties (hoogle--hit-signature (hoogle--current-hit))))
  (message "Copied signature"))

(defvar-keymap hoogle-results-mode-map
  "n" #'forward-button
  "p" #'backward-button
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "RET" #'hoogle-show-documentation
  "g" #'revert-buffer
  "s" #'hoogle
  "o" #'hoogle-browse-result
  "w" #'hoogle-copy-signature)

(defvar-keymap hoogle-documentation-mode-map
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "s" #'hoogle
  "o" #'hoogle-browse-result
  "w" #'hoogle-copy-signature)

(define-derived-mode hoogle-results-mode special-mode "Hoogle"
  "Browse Hoogle results.

\<hoogle-results-mode-map>
\[forward-button] and \[backward-button] move between results.
\[hoogle-show-documentation] reads Haddock documentation in Emacs.
\[hoogle-browse-result] visits the original page.
\[hoogle-copy-signature] copies the declaration.
\[hoogle] searches again, and \[revert-buffer] refreshes the current query."
  (setq-local header-line-format
              '("  " (:propertize "Hoogle" face bold) "    " hoogle--query
                "    " hoogle--count))
  (setq-local revert-buffer-function #'hoogle--start-search)
  (setq-local line-prefix "  " wrap-prefix "  " show-trailing-whitespace nil)
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'hoogle--cancel-request nil t)
  (add-hook 'change-major-mode-hook #'hoogle--cancel-request nil t))

(define-derived-mode hoogle-documentation-mode special-mode "Hoogle Doc"
  "Read Haddock documentation from a Hoogle result."
  (setq-local line-prefix "  " wrap-prefix "  " show-trailing-whitespace nil)
  (visual-line-mode 1))

(with-eval-after-load 'evil
  (evil-make-intercept-map hoogle-results-mode-map)
  (evil-make-intercept-map hoogle-documentation-mode-map))

(defun hoogle--render-results (hits &optional notice)
  (let ((inhibit-read-only t)
        (groups (when hits (hoogle--group-hits hits))))
    (erase-buffer)
    (setq hoogle--count (when groups (format "%d %s" (length groups)
                                             (if (cdr groups) "results" "result"))))
    (cond (notice (insert notice "\n"))
          (groups (mapc #'hoogle--insert-result groups))
          (t (insert "No results found.\n")))
    (goto-char (point-min))
    (set-buffer-modified-p nil))
  (force-mode-line-update))

(defun hoogle--search-url (query)
  (unless (string-match-p "\\`https?://" hoogle-server-url)
    (user-error "Set `hoogle-server-url' to an HTTP or HTTPS address"))
  (concat hoogle-server-url
          (if (string-match-p "[?]" hoogle-server-url) "&" "?")
          "mode=json&count=" (number-to-string hoogle-result-limit)
          "&hoogle=" (url-hexify-string query)))

(defun hoogle--read-response (status request-url)
  "Read results from the HTTP buffer for REQUEST-URL with callback STATUS."
  (let ((http-status (bound-and-true-p url-http-response-status)))
    (when (and http-status (>= http-status 400))
      (error "Hoogle server returned HTTP %d" http-status)))
  (when-let* ((problem (plist-get status :error)))
    (error "%s" (error-message-string problem)))
  (unless (bound-and-true-p url-http-end-of-headers)
    (error "Hoogle server returned an invalid HTTP response"))
  (goto-char url-http-end-of-headers)
  (let ((results (json-parse-buffer :object-type 'alist :null-object nil))
        (base-url (or (plist-get status :redirect) request-url)))
    (unless (vectorp results)
      (error "Hoogle server returned an invalid result list"))
    (mapcar (lambda (result) (hoogle--parse-hit result base-url)) results)))

(defun hoogle--request-current-p (target request)
  (and (buffer-live-p target)
       (eq request (buffer-local-value 'hoogle--pending target))))

(defun hoogle--cancel-request ()
  (when-let* ((request hoogle--pending))
    (setq hoogle--pending nil)
    (cancel-timer (hoogle--request-timer request))
    (let ((response (hoogle--request-response request)))
      (when (buffer-live-p response)
        (when-let* ((process (get-buffer-process response)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer response)))))

(defun hoogle--timeout (target request)
  (when (hoogle--request-current-p target request)
    (with-current-buffer target
      (hoogle--cancel-request)
      (hoogle--render-results nil "Hoogle request timed out. Press g to retry."))))

(defun hoogle--receive (status target request request-url)
  (let ((response (current-buffer)))
    (unwind-protect
        (when (hoogle--request-current-p target request)
          (with-current-buffer target
            (setq hoogle--pending nil)
            (cancel-timer (hoogle--request-timer request))
            (condition-case err
                (hoogle--render-results
                 (with-current-buffer response
                   (hoogle--read-response status request-url)))
              (error (hoogle--render-results nil (error-message-string err))))))
      (kill-buffer response))))

(defun hoogle--start-search (&optional _ignore-auto _noconfirm)
  "Fetch results for the current query, including when reverting the buffer."
  (hoogle--cancel-request)
  (hoogle--render-results nil "Searching…")
  (let* ((target (current-buffer))
         (request (make-hoogle--request))
         (url-request-method "GET")
         (url-request-data nil)
         (url-request-extra-headers '(("Accept" . "application/json"))))
    (condition-case err
        (let ((url (hoogle--search-url hoogle--query)))
          (setf (hoogle--request-timer request)
                (run-at-time hoogle-request-timeout nil #'hoogle--timeout target request))
          (setq hoogle--pending request)
          (let ((response (url-retrieve url #'hoogle--receive
                                        (list target request url) t t)))
            (when (hoogle--request-current-p target request)
              (unless (buffer-live-p response)
                (error "Could not connect to the Hoogle server"))
              (setf (hoogle--request-response request) response))))
      (error
       (hoogle--cancel-request)
       (hoogle--render-results nil (error-message-string err))))))

(defun hoogle--default-query ()
  (cond
   ((use-region-p) (buffer-substring-no-properties (region-beginning) (region-end)))
   ((derived-mode-p 'hoogle-results-mode) hoogle--query)
   ((not (derived-mode-p 'hoogle-documentation-mode)) (thing-at-point 'symbol t))))

;;;###autoload
(defun hoogle (query)
  "Search for Haskell declarations matching QUERY.
Use a name, type signature, or a filter such as `map +containers'.
With an active region, offer its text as the default query."
  (interactive
   (let ((default (hoogle--default-query)))
     (list (read-string (format-prompt "Hoogle" default) nil 'hoogle--history default))))
  (setq query (string-trim query))
  (when (string-empty-p query) (user-error "Enter a Hoogle query"))
  (unless (and (fboundp 'libxml-available-p) (libxml-available-p))
    (user-error "Hoogle requires Emacs built with libxml2 support"))
  (let ((buffer (get-buffer-create "*Hoogle*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'hoogle-results-mode) (hoogle-results-mode))
      (setq hoogle--query query)
      (hoogle--start-search))
    (pop-to-buffer buffer)))

(provide 'hoogle)
;;; hoogle.el ends here
