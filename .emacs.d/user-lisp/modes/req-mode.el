;;; req-mode.el --- Edit and adapt raw HTTP requests -*- lexical-binding: t; -*-

;; Version: 0.6.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: comm, tools, http

;;; Commentary:

;; Major mode for `.req' files.  A file is one raw HTTP request and nothing
;; else: there is no extra syntax, so any tool can send it as it is.
;;
;;   POST /login HTTP/1.1
;;   Host: example.com
;;   Content-Type: application/json
;;   Content-Length: 26
;;
;;   {"user": "admin", "id": 1}
;;
;; Editing the method or the Content-Type rewrites the rest of the request:
;;
;;   GET -> POST   the query string moves to the body, Content-Type is added
;;   POST -> GET   the body moves to the query string, its headers go away
;;   Content-Type  the body is converted between JSON, urlencoded, multipart,
;;                 XML, SOAP, JSON Patch, NDJSON and GraphQL
;;
;; Saving formats the body in the style of its type; see `req-format-on-save'.
;;
;; An existing Content-Length follows the body while you type.  Editing the
;; header itself is respected until the body changes again.
;;
;; It happens when point leaves the token, when a completion is accepted, or
;; after `req-adapt-delay' idle seconds.  It is a single undo step, and going
;; back without touching the parameters restores the original text exactly.
;;
;; `req-response-mode' gives responses the same colours.  To use both in Org
;; source blocks named "request" and "response":
;;
;;   (with-eval-after-load 'org-src
;;     (add-to-list 'org-src-lang-modes '("request" . req))
;;     (add-to-list 'org-src-lang-modes '("response" . req-response)))
;;
;; Completion is plain `completion-at-point', so Corfu picks it up by itself.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'xml)

;;;; Options

(defgroup req nil
  "Edit raw HTTP requests."
  :group 'tools
  :prefix "req-")

(defcustom req-auto-adapt t
  "Whether changing the method or Content-Type rewrites the request."
  :type 'boolean)

(defcustom req-adapt-delay 0.6
  "Idle seconds before adapting while point is still on the edited token.
If nil, wait until point leaves it."
  :type '(choice number (const nil)))

(defcustom req-default-content-type "application/x-www-form-urlencoded"
  "Content-Type added when a request gains a body."
  :type 'string)

(defcustom req-json-infer-types t
  "Whether form values such as 1, true or null become JSON literals.
If nil they become strings."
  :type 'boolean)

(defcustom req-auto-content-length t
  "Whether an existing Content-Length header follows the body.
If nil, the header is never touched."
  :type 'boolean)

(defcustom req-add-content-length t
  "Whether to add Content-Length when a request gains a body."
  :type 'boolean)

(defcustom req-format-on-save t
  "Whether saving formats the body according to its Content-Type.
Bodies that are not valid are left exactly as they are."
  :type 'boolean
  :safe #'booleanp)

(defcustom req-pretty-forms t
  "Whether urlencoded bodies show one parameter per line.
This is only how they look: the text has no line breaks."
  :type 'boolean
  :safe #'booleanp)

(defcustom req-xml-root "root"
  "Root element used when parameters become XML.
A root element seen earlier in the buffer takes precedence."
  :type 'string)

(defcustom req-default-scheme "https"
  "Scheme used by `req-copy-as-curl' when the target is not an absolute URL."
  :type '(choice (const "https") (const "http")))

;;;; Faces

(defface req-method '((t :inherit font-lock-keyword-face :weight bold))
  "Face for HTTP methods.")
(defface req-unknown-method '((t :inherit font-lock-warning-face))
  "Face for methods not listed in `req-methods'.")
(defface req-url '((t :inherit font-lock-function-name-face))
  "Face for the request target.")
(defface req-version '((t :inherit shadow))
  "Face for the protocol version.")
(defface req-header-name '((t :inherit font-lock-variable-name-face))
  "Face for header names.")
(defface req-header-value '((t :inherit default))
  "Face for header values.")
(defface req-param-name '((t :inherit font-lock-property-name-face))
  "Face for parameter names and JSON keys.")
(defface req-param-value '((t :inherit font-lock-string-face))
  "Face for parameter values and JSON strings.")
(defface req-literal '((t :inherit font-lock-constant-face))
  "Face for JSON numbers and literals.")
(defface req-status-ok '((t :inherit success))
  "Face for 2xx status codes.")
(defface req-status-other '((t :inherit warning))
  "Face for 1xx and 3xx status codes.")
(defface req-status-error '((t :inherit error))
  "Face for 4xx and 5xx status codes.")
(defface req-delimiter '((t :inherit shadow))
  "Face for `?', `&' and `='.")
;;;; Completion data

(defvar req-methods
  '("GET" "POST" "PUT" "PATCH" "DELETE" "HEAD" "OPTIONS" "TRACE" "CONNECT"
    "PROPFIND" "PROPPATCH" "MKCOL" "COPY" "MOVE" "LOCK" "UNLOCK" "SEARCH"
    "REPORT" "PURGE" "QUERY" "LINK" "UNLINK")
  "Known HTTP methods.")

(defconst req--query-methods '("GET" "HEAD")
  "Methods whose parameters live in the query string.")
(defconst req--body-methods '("POST" "PUT" "PATCH" "QUERY")
  "Methods whose parameters live in the body.")

(defvar req-content-types
  '("application/json" "application/x-www-form-urlencoded"
    "multipart/form-data" "application/xml" "text/xml" "text/plain"
    "text/html" "application/graphql" "application/ld+json"
    "application/merge-patch+json" "application/json-patch+json"
    "application/soap+xml" "application/octet-stream" "application/x-ndjson")
  "Media types offered for Content-Type.")

(defvar req-headers
  '(("Accept" . "Media types the client can handle")
    ("Accept-Charset" . "Charsets the client can handle")
    ("Accept-Encoding" . "Compression the client can handle")
    ("Accept-Language" . "Preferred languages")
    ("Access-Control-Request-Headers" . "CORS preflight: headers to be used")
    ("Access-Control-Request-Method" . "CORS preflight: method to be used")
    ("Authorization" . "Credentials: Bearer, Basic, Digest...")
    ("Cache-Control" . "Caching directives")
    ("Connection" . "Keep or close the connection")
    ("Content-Disposition" . "Presentation or form-data part info")
    ("Content-Encoding" . "Compression applied to the body")
    ("Content-Language" . "Language of the body")
    ("Content-Length" . "Body size in bytes")
    ("Content-Type" . "Media type of the body; changing it converts the body")
    ("Cookie" . "Cookies sent to the server")
    ("DNT" . "Do not track")
    ("Date" . "When the message was created")
    ("Depth" . "WebDAV: how deep to go")
    ("Destination" . "WebDAV: target of COPY and MOVE")
    ("Expect" . "Expectations, e.g. 100-continue")
    ("Forwarded" . "Standard form of the X-Forwarded-* headers")
    ("Host" . "Target host and port")
    ("If-Match" . "Only if the ETag matches")
    ("If-Modified-Since" . "Only if changed after this date")
    ("If-None-Match" . "Only if the ETag differs")
    ("If-Range" . "Range only if unchanged")
    ("If-Unmodified-Since" . "Only if unchanged since this date")
    ("Max-Forwards" . "Hop limit for TRACE and OPTIONS")
    ("Origin" . "Origin that started the request; drives CORS and CSRF checks")
    ("Overwrite" . "WebDAV: replace the destination, T or F")
    ("Pragma" . "HTTP/1.0 caching")
    ("Priority" . "HTTP/2 and HTTP/3 priority")
    ("Proxy-Authorization" . "Credentials for a proxy")
    ("Range" . "Request only some bytes")
    ("Referer" . "Page that linked here")
    ("SOAPAction" . "SOAP operation")
    ("Sec-Fetch-Dest" . "Fetch metadata: destination")
    ("Sec-Fetch-Mode" . "Fetch metadata: mode")
    ("Sec-Fetch-Site" . "Fetch metadata: relation to the initiator")
    ("Sec-Fetch-User" . "Fetch metadata: triggered by the user")
    ("Sec-WebSocket-Key" . "WebSocket handshake key")
    ("Sec-WebSocket-Protocol" . "WebSocket subprotocols")
    ("Sec-WebSocket-Version" . "WebSocket version")
    ("TE" . "Transfer codings the client accepts")
    ("Transfer-Encoding" . "How the body is framed")
    ("Upgrade" . "Switch protocols")
    ("Upgrade-Insecure-Requests" . "Client prefers HTTPS")
    ("User-Agent" . "Client identification")
    ("Via" . "Proxies crossed so far")
    ("X-API-Key" . "Common API key header")
    ("X-CSRF-Token" . "Common CSRF token header")
    ("X-Client-IP" . "Client IP as set by some proxies")
    ("X-Forwarded-For" . "Client IP chain as set by proxies")
    ("X-Forwarded-Host" . "Original Host as set by proxies")
    ("X-Forwarded-Port" . "Original port as set by proxies")
    ("X-Forwarded-Proto" . "Original scheme as set by proxies")
    ("X-HTTP-Method-Override" . "Method tunnelled through POST")
    ("X-Original-URL" . "URL override honoured by some front ends")
    ("X-Real-IP" . "Client IP as set by nginx")
    ("X-Request-ID" . "Correlation id")
    ("X-Requested-With" . "AJAX marker")
    ("X-Rewrite-URL" . "URL override honoured by some front ends")
    ("X-XSRF-Token" . "CSRF token used by Angular and Laravel"))
  "Alist of (HEADER . DOC) offered as header names.")

(defvar req-header-values
  '(("accept" "*/*" "application/json" "text/html" "application/xml"
     "text/plain" "image/*")
    ("accept-encoding" "gzip" "deflate" "br" "zstd" "identity")
    ("accept-language" "en-US" "en;q=0.9" "es-MX" "es;q=0.9" "*")
    ("access-control-request-method" "GET" "POST" "PUT" "PATCH" "DELETE")
    ("authorization" "Bearer " "Basic " "Digest " "Negotiate ")
    ("cache-control" "no-cache" "no-store" "max-age=0" "only-if-cached")
    ("connection" "keep-alive" "close" "Upgrade")
    ("content-encoding" "gzip" "deflate" "br" "zstd")
    ("depth" "0" "1" "infinity")
    ("dnt" "1" "0")
    ("expect" "100-continue")
    ("overwrite" "T" "F")
    ("pragma" "no-cache")
    ("range" "bytes=0-")
    ("sec-fetch-dest" "document" "empty" "iframe" "image" "script" "style")
    ("sec-fetch-mode" "navigate" "cors" "no-cors" "same-origin" "websocket")
    ("sec-fetch-site" "same-origin" "same-site" "cross-site" "none")
    ("sec-fetch-user" "?1")
    ("sec-websocket-version" "13")
    ("te" "trailers")
    ("transfer-encoding" "chunked")
    ("upgrade" "websocket" "h2c")
    ("upgrade-insecure-requests" "1")
    ("user-agent"
     "Mozilla/5.0 (X11; Linux x86_64; rv:140.0) Gecko/20100101 Firefox/140.0"
     "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Safari/537.36"
     "curl/8.15.0")
    ("x-client-ip" "127.0.0.1")
    ("x-forwarded-for" "127.0.0.1")
    ("x-forwarded-proto" "https" "http")
    ("x-http-method-override" "GET" "PUT" "PATCH" "DELETE")
    ("access-control-request-headers" "content-type" "authorization")
    ("x-real-ip" "127.0.0.1")
    ("x-requested-with" "XMLHttpRequest"))
  "Alist of (LOWERCASE-HEADER VALUE...) offered as header values.")

(defconst req--list-headers
  '("accept" "accept-encoding" "accept-language" "cache-control" "connection"
    "te" "transfer-encoding" "access-control-request-headers")
  "Headers whose value is a comma-separated list.")

;;;; Parser

(cl-defstruct (req--request (:conc-name req--r-) (:copier nil))
  line-beg                ; request line
  method method-end
  url url-beg url-end
  version version-beg
  headers-beg headers-end ; headers-end is the bol after the last header
  body-beg body-end)      ; nil when there is no body

(defconst req--token "[-!$%&'*+.^_`|~0-9A-Za-z]+")
(defconst req--header-re (concat "\\(" req--token "\\):[ \t]*\\(.*?\\)[ \t\r]*$"))
(defvar-local req--response nil
  "Non-nil if this buffer holds a response instead of a request.")

(defun req--body-limit ()
  "Return where the body ends.
One newline at the end of the buffer is not part of it."
  (if (eq (char-before (point-max)) ?\n) (1- (point-max)) (point-max)))

(defun req--parse ()
  "Parse the request in this buffer, or return nil.
A response has its protocol as the method and its status as the target.  If
it has no status line, everything is the body."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (skip-chars-forward " \t\r\n")
        (beginning-of-line)
        ;; Org indents the contents of its source blocks.
        (when (looking-at "[ \t]+\\(?:[A-Z]+\\|HTTP/[0-9.]+\\)[ \t]")
          (skip-chars-forward " \t"))
        (if (and req--response (not (eobp)) (not (looking-at-p "HTTP/")))
            (make-req--request
             :line-beg (point) :method "" :method-end (point)
             :url "" :url-beg (point) :url-end (point)
             :headers-beg (point) :headers-end (point)
             :body-beg (point) :body-end (req--body-limit))
          (when (and (not (eobp))
                     (looking-at "\\([^ \t\r\n]*\\)[ \t]*\\(.*?\\)\\(?:[ \t]+\\(HTTP/[0-9.]+\\)\\)?[ \t\r]*$"))
            (let ((r (make-req--request
                      :line-beg (point)
                      :method (match-string-no-properties 1)
                      :method-end (match-end 1)
                      :url (match-string-no-properties 2)
                      :url-beg (match-beginning 2) :url-end (match-end 2)
                      :version (match-string-no-properties 3)
                      :version-beg (match-beginning 3))))
              (forward-line 1)
              (setf (req--r-headers-beg r) (point))
              (while (not (or (eobp) (looking-at "[ \t\r]*$")))
                (forward-line 1))
              (setf (req--r-headers-end r) (point))
              (unless (eobp)
                (forward-line 1)
                (unless (looking-at-p "[ \t\r\n]*\\'")
                  (setf (req--r-body-beg r) (point)
                        (req--r-body-end r) (req--body-limit))))
              r)))))))

(defun req--parse-or-error ()
  "Like `req--parse', but signal an error if there is no request."
  (or (req--parse) (user-error "There is no request here")))

(defun req--body (r)
  "Return the body text of R, or nil."
  (when (req--r-body-beg r)
    (buffer-substring-no-properties (req--r-body-beg r) (req--r-body-end r))))

(defun req--map-headers (fn r)
  "Call FN for each active header of R; collect the results.
The match data covers the header: group 1 is the name, 2 the value."
  (save-excursion
    (goto-char (req--r-headers-beg r))
    (let (out)
      (while (< (point) (req--r-headers-end r))
        (when (looking-at req--header-re)
          (push (save-excursion (save-match-data (funcall fn))) out))
        (forward-line 1))
      (nreverse out))))

(defun req--headers (r)
  "Return the active headers of R as an alist."
  (req--map-headers (lambda () (cons (match-string-no-properties 1)
                                     (match-string-no-properties 2)))
                    r))

(defun req--find-header (r name)
  "Return (VALUE VALUE-BEG VALUE-END LINE-BEG) for header NAME of R."
  (cl-find-if #'identity
              (req--map-headers
               (lambda ()
                 (when (string-equal-ignore-case (match-string 1) name)
                   (list (match-string-no-properties 2) (match-beginning 2)
                         (match-end 2) (match-beginning 0))))
               r)))

(defun req--header (r name)
  "Return the value of header NAME in R."
  (car (req--find-header r name)))

;;;; Low-level edits.  Each one parses again, so positions are never stale.

(defun req--replace-region (beg end text)
  "Replace BEG..END with TEXT."
  (save-excursion
    (goto-char beg)
    (delete-region beg end)
    (insert text)))

(defun req--set-method (method)
  "Set the method to METHOD."
  (let ((r (req--parse)))
    (req--replace-region (req--r-line-beg r) (req--r-method-end r) method)))

(defun req--set-url (url)
  "Set the target to URL."
  (let ((r (req--parse)))
    (req--replace-region (req--r-url-beg r) (req--r-url-end r) url)))

(defun req--set-header (name value)
  "Set header NAME to VALUE; remove it if VALUE is nil."
  (let* ((r (req--parse))
         (h (req--find-header r name)))
    (save-excursion
      (cond
       ((and h value)
        (unless (equal value (car h))
          (req--replace-region (nth 1 h) (nth 2 h) value)))
       (h (goto-char (nth 3 h))
          (delete-region (point) (progn (forward-line 1) (point))))
       (value (goto-char (req--r-headers-end r))
              (unless (bolp) (insert "\n"))
              (insert name ": " value "\n"))))))

(defun req--set-body (text)
  "Set the body to TEXT; nil removes it."
  (let ((r (req--parse)))
    (if (and text (req--r-body-beg r))
        (req--replace-region (req--r-body-beg r) (req--r-body-end r) text)
      (save-excursion
        (delete-region (req--r-headers-end r) (point-max))
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        ;; The blank line that ends the headers; no newline after the body.
        (insert "\n" (or text ""))))))

(defun req--content-length (r)
  "Return the size in bytes that the body of R has once saved to its file."
  (let ((beg (req--r-body-beg r)) (end (req--r-body-end r))
        (base (coding-system-base (or buffer-file-coding-system 'utf-8)))
        (dos (eq (coding-system-eol-type (or buffer-file-coding-system 'utf-8)) 1)))
    (cond
     ((not beg) 0)
     ;; Buffer text is UTF-8 internally, so its size is known without
     ;; encoding it.  Only undecodable bytes, two bytes long, are different.
     ((and enable-multibyte-characters
           (memq base '(utf-8 undecided prefer-utf-8))
           (save-excursion
             (goto-char beg)
             (skip-chars-forward "^\x3fff80-\x3fffff" end)
             (= (point) end)))
      (+ (- (position-bytes end) (position-bytes beg))
         (if dos (- (line-number-at-pos end t) (line-number-at-pos beg t)) 0)))
     (t (length (encode-coding-string
                 (buffer-substring-no-properties beg end)
                 (coding-system-change-eol-conversion
                  (if (memq base '(undecided prefer-utf-8)) 'utf-8 base)
                  (if dos 'dos 'unix))))))))

(defun req--sync-content-length ()
  "Update an existing Content-Length header."
  (when-let* ((req-auto-content-length)
              (r (req--parse))
              ((req--header r "Content-Length")))
    (req--set-header "Content-Length"
                     (number-to-string (req--content-length r)))))

;;;; Parameter conversion

(defun req--kind (ctype)
  "Return the body kind for Content-Type CTYPE, or nil if it has no structure."
  (let ((type (downcase (string-trim (car (split-string (or ctype "") ";"))))))
    (cond ((equal type "application/json-patch+json") 'json-patch)
          ((member type '("application/x-ndjson" "application/ndjson"
                          "application/jsonl"))
           'ndjson)
          ((equal type "application/graphql") 'graphql)
          ((equal type "application/soap+xml") 'soap)
          ((equal type "application/x-www-form-urlencoded") 'form)
          ((equal type "multipart/form-data") 'multipart)
          ((string-match-p "\\`[a-z]+/\\(?:json\\|[^ ]+\\+json\\)\\'" type) 'json)
          ((string-match-p "\\`[a-z]+/\\(?:xml\\|[^ ]+\\+xml\\)\\'" type) 'xml))))

(defun req--family (kind)
  "Return the syntax of KIND: json, xml, or KIND itself."
  (pcase kind
    ((or 'json 'json-patch 'ndjson) 'json)
    ((or 'xml 'soap) 'xml)
    (_ kind)))

(defun req--sniff (text)
  "Guess the body kind of TEXT from its contents."
  (let ((text (string-trim text)) (case-fold-search nil))
    (cond ((string-match-p "\\`\\[[ \t\r\n]*{[ \t\r\n]*\"\\(?:op\\|path\\)\"[ \t]*:" text)
           'json-patch)
          ((string-match-p "\\`{.*}[ \t\r]*\n[ \t\r\n]*{" text) 'ndjson)
          ((string-match-p "\\`[[{]" text) 'json)
          ((string-match-p "\\`--[^\n]+\r?\n[Cc]ontent-" text) 'multipart)
          ((string-match-p "\\`<\\(?:[^>]*>[ \t\r\n]*<\\)?[^ >]*:?Envelope\\_>" text) 'soap)
          ((string-match-p "\\`<" text) 'xml)
          ((string-match-p
            "\\`\\(?:query\\|mutation\\|subscription\\|fragment\\)\\_>[^=&]*[({]" text)
           'graphql)
          ((string-match-p "\\`[^\n=]+=[^\n]*\\'" text) 'form))))

(defun req--body-family (r)
  "Guess the syntax of the body of R from its first characters."
  (when-let* ((beg (req--r-body-beg r)))
    (req--family (req--sniff (buffer-substring-no-properties
                              beg (min (req--r-body-end r) (+ beg 400)))))))

(defun req--detect (text ctype)
  "Return the kind of body TEXT, declared as CTYPE."
  ;; A GraphQL shorthand query looks like JSON, except for its keys.
  (if (and (eq (req--kind ctype) 'graphql)
           (not (string-match-p "\\`[ \t\r\n]*{[ \t\r\n]*[\"}]" text)))
      'graphql
    (req--sniff text)))

(defun req--decode (string)
  "Decode a percent-encoded form STRING."
  ;; The -unix variant keeps %0D%0A as CRLF.
  (decode-coding-string (url-unhex-string (string-replace "+" " " string) t)
                        'utf-8-unix))

(defun req--form-parse (text)
  "Parse urlencoded TEXT into a list of (NAME . VALUE)."
  (mapcar (lambda (pair)
            (let ((i (string-search "=" pair)))
              (cons (req--decode (substring pair 0 i))
                    (if i (req--decode (substring pair (1+ i))) ""))))
          (split-string (string-trim text) "&" t)))

(defun req--encode (string)
  "Percent-encode STRING."
  (if (string-match-p "\\`[-_.~0-9A-Za-z]*\\'" string) string
    (url-hexify-string string)))

(defun req--form-build (pairs)
  "Build an urlencoded string from PAIRS."
  (mapconcat (lambda (p)
               (concat (if (string-match-p "\\`[][_.~0-9A-Za-z-]*\\'" (car p)) (car p)
                         (string-replace
                          "%5D" "]" (string-replace "%5B" "[" (req--encode (car p)))))
                       "=" (req--encode (cdr p))))
             pairs "&"))

(defun req--multipart-parse (text)
  "Parse multipart TEXT into a list of (NAME . VALUE)."
  (let* ((text (string-replace "\r\n" "\n" (string-trim text)))
         (delimiter (car (split-string text "\n")))
         (parts (split-string (concat "\n" text)
                              (concat "\n" (regexp-quote delimiter) "\\(?:--\\)?")
                              t)))
    (delq nil
          (mapcar
           (lambda (part)
             (unless (string-blank-p part)
               (let* ((part (string-remove-prefix "\n" part))
                      (i (or (string-search "\n\n" part)
                             (error "Malformed multipart body")))
                      (head (substring part 0 i))
                      (case-fold-search t))
                 (when (string-match-p "[; ]filename\\*?=" head)
                   (error "Multipart body contains a file"))
                 (unless (string-match "[; ]name=\"\\([^\"\n]*\\)\"" head)
                   (error "Multipart part without a name"))
                 (cons (string-replace "%22" "\"" (match-string 1 head))
                       (substring part (+ i 2))))))
           parts))))

(defun req--multipart-build (pairs boundary)
  "Build a multipart body from PAIRS using BOUNDARY."
  (concat (mapconcat
           (lambda (p)
             (format "--%s\nContent-Disposition: form-data; name=\"%s\"\n\n%s\n"
                     boundary (string-replace "\"" "%22" (car p)) (cdr p)))
           pairs "")
          "--" boundary "--"))

(defun req--json-scalar (string)
  "Convert form value STRING to a JSON scalar."
  (cond ((not req-json-infer-types) string)
        ((equal string "true") t)
        ((equal string "false") :false)
        ((equal string "null") :null)
        ((and (string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\'" string)
              ;; Only when nothing is lost: "007" or "1.50" stay strings.
              (equal string (number-to-string (string-to-number string))))
         (string-to-number string))
        (t string)))

;; Parameters are collected in a tree of nodes whose leaves are strings.  The
;; table finds a member, and `cells' keeps them, newest first, as (KEY . CHILD).

(cl-defstruct (req--node (:copier nil))
  (table (make-hash-table :test #'equal)) cells (count 0))

(defun req--node-add (node key child)
  "Add CHILD to NODE under KEY and return its cell."
  (let ((cell (cons key child)))
    (push cell (req--node-cells node))
    (cl-incf (req--node-count node))
    (puthash key cell (req--node-table node))))

(defun req--node-put (node path value)
  "Store VALUE in NODE under PATH, a list of keys.  An empty key appends."
  (let* ((key (if (equal (car path) "")
                  (number-to-string (req--node-count node))
                (car path)))
         (cell (gethash key (req--node-table node))))
    (cond
     ((cdr path)
      (unless cell (setq cell (req--node-add node key (make-req--node))))
      (unless (req--node-p (cdr cell))
        (error "Parameter `%s' is both a value and an object" key))
      (req--node-put (cdr cell) (cdr path) value))
     ((not cell) (req--node-add node key value))
     ((req--node-p (cdr cell)) (req--node-put (cdr cell) '("") value))
     (t (let ((array (make-req--node)))
          (req--node-add array "0" (cdr cell))
          (req--node-add array "1" value)
          (setcdr cell array))))))

(defun req--node-value (node &optional root)
  "Convert NODE to a value for `json-serialize'.  ROOT is always an object."
  (if (not (req--node-p node))
      (req--json-scalar node)
    (let ((cells (reverse (req--node-cells node))) (i -1))
      (if (and (not root)
               (cl-every (lambda (c) (equal (car c) (number-to-string (cl-incf i))))
                         cells))
          (vconcat (mapcar (lambda (c) (req--node-value (cdr c))) cells))
        (mapcar (lambda (c) (cons (intern (car c)) (req--node-value (cdr c))))
                cells)))))

(defun req--pairs-to-value (pairs)
  "Convert PAIRS to a value; a[b]=1 nests and repeated names make arrays."
  (let ((root (make-req--node)))
    (dolist (p pairs)
      (let ((name (car p)))
        (cond
         ;; A literal empty name must not mean "append" at the top level.
         ((equal name "") (req--node-add root "" (cdr p)))
         ((string-match "\\`\\([^][]+\\)\\(\\(?:\\[[^][]*\\]\\)+\\)\\'" name)
          (req--node-put root
                         (cons (match-string 1 name)
                               (split-string (substring (match-string 2 name) 1 -1)
                                             "\\]\\["))
                         (cdr p)))
         (t (req--node-put root (list name) (cdr p))))))
    (req--node-value root t)))

(defun req--json-string (value)
  "Serialize VALUE as JSON text."
  (let ((json (json-serialize value)))
    (if (multibyte-string-p json) json (decode-coding-string json 'utf-8))))

(defun req--json-read (text)
  "Parse JSON TEXT."
  (condition-case nil (json-parse-string text :object-type 'alist)
    (json-error (error "Body is not valid JSON"))))

(defun req--flatten (value name)
  "Flatten JSON VALUE into pairs under NAME."
  (cond
   ((and (vectorp value) (> (length value) 0))
    (let ((simple (cl-notany (lambda (v) (or (vectorp v) (consp v))) value)))
      (cl-loop for v across value for i from 0
               nconc (req--flatten v (if simple (concat name "[]")
                                        (format "%s[%d]" name i))))))
   ((consp value)
    (cl-loop for (k . v) in value
             nconc (req--flatten v (format "%s[%s]" name k))))
   (t (list (cons name (cond ((stringp value) value)
                             ((numberp value) (number-to-string value))
                             ((eq value t) "true")
                             ((eq value :false) "false")
                             ((eq value :null) "null")
                             (t "")))))))

(defun req--value-to-pairs (value)
  "Convert VALUE, an object, to pairs."
  (unless (listp value) (error "Only an object can become parameters"))
  (cl-loop for (k . v) in value nconc (req--flatten v (symbol-name k))))

;; JSON Patch: an object becomes one "replace" per member, and back.

(defun req--value-to-patch (value)
  "Convert the object VALUE to JSON Patch operations."
  (unless (and value (listp value)) (error "Only an object can become a JSON Patch"))
  (vconcat
   (mapcar (lambda (member)
             `((op . "replace")
               (path . ,(concat "/" (string-replace
                                     "/" "~1" (string-replace
                                               "~" "~0" (symbol-name (car member))))))
               (value . ,(cdr member))))
           value)))

(defun req--object-put (object path value)
  "Return OBJECT with VALUE stored under PATH, a list of symbols."
  (unless (listp object) (error "JSON Patch path goes through a value"))
  (let* ((cell (assq (car path) object))
         (new (if (cdr path) (req--object-put (cdr cell) (cdr path) value) value)))
    (if cell
        (mapcar (lambda (c) (if (eq c cell) (cons (car c) new) c)) object)
      (append object (list (cons (car path) new))))))

(defun req--patch-to-value (ops)
  "Convert JSON Patch OPS to the object they would write."
  (let (object)
    (seq-doseq (op ops)
      (let ((path (alist-get 'path op)))
        (unless (and (member (alist-get 'op op) '("add" "replace"))
                     (stringp path) (string-prefix-p "/" path))
          (error "Only add and replace operations can be converted"))
        (setq object
              (req--object-put
               object
               (mapcar (lambda (k)
                         (intern (string-replace "~0" "~" (string-replace "~1" "/" k))))
                       (split-string (substring path 1) "/"))
               (alist-get 'value op)))))
    object))

;; XML: attributes are "@name" members, text next to them is "#text", and
;; repeated elements are arrays.  The root element is remembered, not nested.

(defvar-local req--xml-root nil "Last root element seen in this buffer.")

(defconst req--xml-name-re "\\`[[:alpha:]_][-.:_[:alnum:]]*\\'")

(defun req--xml-insert (name value depth)
  "Insert element NAME holding VALUE, indented for DEPTH.
If DEPTH is nil, add no blank space at all."
  (unless (string-match-p req--xml-name-re name)
    (error "`%s' is not a valid XML element name" name))
  (if (vectorp value)
      (cl-loop for item across value do
               (when (vectorp item) (error "XML cannot nest arrays"))
               (req--xml-insert name item depth))
    (let ((text nil) (children nil))
      (when depth (insert "\n") (insert-char ?\s (* 2 depth)))
      (insert "<" name)
      (if (not (consp value))
          (setq text (req--xml-text value))
        (pcase-dolist (`(,k . ,v) value)
          (let ((k (symbol-name k)))
            (cond ((and (string-prefix-p "@" k)
                        (string-match-p req--xml-name-re (substring k 1)))
                   (insert " " (substring k 1) "=\"" (req--xml-text v) "\""))
                  ((equal k "#text") (setq text (concat text (req--xml-text v))))
                  ((equal v []))
                  (t (push (cons k v) children))))))
      (when (equal text "") (setq text nil))
      (if (not (or text children))
          (insert "/>")
        (insert ">" (or text ""))
        ;; Blank space next to text would become part of it.
        (let ((inner (and depth (not text) (1+ depth))))
          (pcase-dolist (`(,k . ,v) (nreverse children))
            (req--xml-insert k v inner))
          (when inner (insert "\n") (insert-char ?\s (* 2 depth))))
        (insert "</" name ">")))))

(defun req--xml-text (value)
  "Return scalar VALUE as escaped XML text."
  (when (or (consp value) (vectorp value)) (error "Expected a plain value"))
  (if (memq value '(:null nil)) ""
    (let ((text (cdar (req--flatten value ""))))
      ;; `xml-escape-string' is slow and most values do not need it.
      (if (string-match-p "[^][ !#$%()*+,./:;=?@\\^_`{|}~[:alnum:]-]" text)
          (xml-escape-string text)
        text))))

(defun req--xml-value (node)
  "Convert NODE, as parsed by xml.el, to a value."
  (let ((members (mapcar (lambda (a) (list (intern (format "@%s" (car a)))
                                           (req--json-scalar (cdr a))))
                         (reverse (xml-node-attributes node))))
        (texts nil))
    ;; Both the members and the values of each one are collected in reverse.
    (dolist (child (xml-node-children node))
      (if (stringp child) (push child texts)
        (let ((member (assq (car child) members)) (value (req--xml-value child)))
          (if member (push value (cdr member))
            (push (list (car child) value) members)))))
    (let ((text (string-join (nreverse texts))))
      (if (not members) (req--json-scalar text)
        (unless (string-blank-p text)
          (push (list (intern "#text") (req--json-scalar text)) members))
        (mapcar (lambda (m) (cons (car m) (if (cddr m) (vconcat (nreverse (cdr m)))
                                            (cadr m))))
                (nreverse members))))))

(defun req--xml-parse (text)
  "Parse XML TEXT into its root node."
  (when (string-match-p "<!DOCTYPE" text)
    (error "XML with a DOCTYPE is left alone"))
  (let ((nodes (condition-case err
                   (with-temp-buffer
                     (insert (string-trim text))
                     (xml-parse-region (point-min) (point-max)))
                 (error (error "Body is not valid XML (%s)" (error-message-string err))))))
    (or (cl-find-if #'consp nodes) (error "Body is not valid XML"))))

(defun req--xml-to-value (text)
  "Convert XML or SOAP TEXT to a value, without its root element."
  (let ((node (req--xml-parse text))
        (local (lambda (n) (car (last (split-string (symbol-name (car n)) ":"))))))
    (when (equal (funcall local node) "Envelope")
      (let ((body (cl-find-if (lambda (n) (and (consp n) (equal (funcall local n) "Body")))
                              (xml-node-children node))))
        (setq node (or (cl-find-if #'consp (and body (xml-node-children body)))
                       (error "The SOAP body is empty")))))
    (setq req--xml-root (symbol-name (car node)))
    (let ((value (req--xml-value node)))
      (cond ((or (consp value) (vectorp value)) value)
            ((equal value "") nil)
            (t (list (cons (intern "#text") value)))))))

(defun req--value-to-xml (value soap)
  "Convert the object VALUE to XML; wrap it in an envelope if SOAP."
  (unless (listp value) (error "Only an object can become XML"))
  (let ((root (or req--xml-root req-xml-root)))
    (with-temp-buffer
      (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
      (when soap
        (insert "\n<soap:Envelope xmlns:soap=\"http://www.w3.org/2003/05/soap-envelope\">"
                "\n  <soap:Body>"))
      (req--xml-insert root value (if soap 2 0))
      (when soap (insert "\n  </soap:Body>\n</soap:Envelope>"))
      (buffer-string))))

(defun req--xml-token-end ()
  "Return the end of the XML markup that starts at point, or nil."
  (save-excursion
    (pcase (char-after (1+ (point)))
      ('nil nil)
      (?? (search-forward "?>" nil t))
      (?! (cond ((looking-at-p "<!--") (search-forward "-->" nil t))
                ((looking-at-p "<!\\[CDATA\\[") (search-forward "]]>" nil t))
                ((looking-at "<![^[>]*\\(?:\\[[^]]*\\][^>]*\\)?>") (match-end 0))))
      (_ (when (looking-at "</?[^] \t\r\n>/[]")
           ;; Quoted attribute values may contain ">".
           (skip-chars-forward "^>\"'")
           (while (memq (char-after) '(?\" ?'))
             (if (search-forward (string (char-after)) nil t 2)
                 (skip-chars-forward "^>\"'")
               (goto-char (point-max))))
           (and (not (eobp)) (1+ (point))))))))

(defun req--xml-format (text &optional compact)
  "Reindent XML TEXT, or remove the space between tags if COMPACT.
Only blank space between two tags changes; text is never touched."
  (with-temp-buffer
    (insert (string-trim text))
    (goto-char (point-min))
    (let ((depth 0) (previous nil) out)
      (while (not (eobp))
        (let* ((beg (point)) (next (char-after (1+ beg)))
               (end (and (eq (char-after) ?<) (req--xml-token-end)))
               (type (cond ((not end)
                            (forward-char 1)
                            (skip-chars-forward "^<")
                            (setq end (point))
                            (goto-char beg)
                            (skip-chars-forward " \t\r\n" end)
                            (if (= (point) end) 'blank 'text))
                           ((eq next ?/) 'close)
                           ((eq next ??) 'empty)
                           ((eq next ?!) (if (eq (char-after (+ beg 2)) ?\[) 'text 'empty))
                           ((eq (char-before (1- end)) ?/) 'empty)
                           (t 'open))))
          (goto-char end)
          (when (eq type 'close) (setq depth (max 0 (1- depth))))
          (unless (eq type 'blank)
            (when (and previous (not compact) (not (eq type 'text))
                       (not (eq previous 'text))
                       (not (and (eq previous 'open) (eq type 'close))))
              (push "\n" out)
              (push (make-string (* 2 depth) ?\s) out))
            (push (buffer-substring-no-properties beg end) out)
            (setq previous type))
          (when (eq type 'open) (cl-incf depth))))
      (apply #'concat (nreverse out)))))

(defun req--new-boundary ()
  "Return a fresh multipart boundary."
  (format "----req%012x%06x" (random #x1000000000000) (random #x1000000)))

(defun req--boundary (ctype)
  "Return the boundary parameter of CTYPE."
  (when (string-match "boundary=\"?\\([^\";]+\\)" (or ctype ""))
    (match-string 1 ctype)))

(defun req--to-value (text kind)
  "Read body TEXT of KIND into a value."
  (pcase kind
    ('json (req--json-read text))
    ('json-patch (req--patch-to-value (req--json-read text)))
    ('ndjson (vconcat (mapcar #'req--json-read (split-string text "[\r\n]+" t "[ \t]+"))))
    ('graphql `((query . ,(string-trim text))))
    ((or 'xml 'soap) (req--xml-to-value text))
    ('form (req--pairs-to-value (req--form-parse text)))
    ('multipart (req--pairs-to-value (req--multipart-parse text)))
    (_ (error "Do not know how to convert this body"))))

(defun req--from-value (value kind)
  "Write VALUE as a body of KIND."
  (pcase kind
    ('json (req--json-format (req--json-string value)))
    ('json-patch (req--json-format (req--json-string (req--value-to-patch value))))
    ('ndjson (mapconcat #'req--json-string (if (vectorp value) value (list value)) "\n"))
    ('graphql (let ((query (and (listp value) (alist-get 'query value))))
                (unless (stringp query) (error "There is no `query' to turn into GraphQL"))
                (when (cdr value) (error "GraphQL bodies cannot carry variables"))
                query))
    ('xml (req--value-to-xml value nil))
    ('soap (req--value-to-xml value t))))

(defun req--convert (text from to &optional boundary)
  "Convert body TEXT from kind FROM to kind TO.
BOUNDARY is needed when TO is `multipart'."
  (if (memq to '(form multipart))
      ;; Between forms there is no need to guess any structure.
      (let ((pairs (pcase from
                     ('form (req--form-parse text))
                     ('multipart (req--multipart-parse text))
                     (_ (req--value-to-pairs (req--to-value text from))))))
        (if (eq to 'form) (req--form-build pairs)
          (req--multipart-build pairs boundary)))
    (req--from-value (req--to-value text from) to)))

;;;; JSON formatting.  Works on tokens, so numbers are kept as written.

(defconst req--json-string-re
  "\"[^\"\\\n]*\\(?:\\\\.[^\"\\\n]*\\)*\"")

(defun req--json-format (text &optional compact)
  "Reindent JSON TEXT, or put it on one line if COMPACT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((depth 0) out)
      (cl-flet ((break-line ()
                  (unless compact
                    (push "\n" out)
                    (push (make-string (* 2 depth) ?\s) out))))
        (while (progn (skip-chars-forward " \t\r\n") (not (eobp)))
          (let ((beg (point)) (c (char-after)))
            (forward-char 1)
            (pcase c
              ((or ?\{ ?\[)
               (push (string c) out)
               (skip-chars-forward " \t\r\n")
               (if (memq (char-after) '(?\} ?\]))
                   (progn (push (string (char-after)) out) (forward-char 1))
                 (cl-incf depth)
                 (break-line)))
              ((or ?\} ?\])
               (setq depth (max 0 (1- depth)))
               (break-line)
               (push (string c) out))
              (?, (push "," out) (break-line))
              (?: (push (if compact ":" ": ") out))
              (_ (if (eq c ?\")
                     (progn (goto-char beg)
                            (goto-char (if (looking-at req--json-string-re)
                                           (match-end 0) (1+ beg))))
                   (skip-chars-forward "^][{}:,\" \t\r\n"))
                 (push (buffer-substring-no-properties beg (point)) out)))))
        (apply #'concat (nreverse out))))))

;;;; Automatic adaptation

(defvar-local req--baseline nil
  "Pending edit as (METHOD CONTENT-TYPE), with the values before it.")
(defvar-local req--originals nil
  "Alist of (KEY . ORIGINAL) that makes conversions reversible.")
(defvar-local req--body-edit nil
  "Non-nil if the body changed since the last command.")
(defvar-local req--timer nil)
(defvar req--inhibit nil "Non-nil while req-mode itself edits the buffer.")

(defun req--remember (key original)
  "Remember that the text identified by KEY came from ORIGINAL."
  (setf (alist-get key req--originals nil nil #'equal) original)
  (when (length> req--originals 40)
    (setq req--originals (take 40 req--originals))))

(defun req--recall (key)
  "Return the original stored under KEY."
  (cdr (assoc key req--originals)))

(defun req--split-url (url)
  "Split URL into (PATH . QUERY); QUERY may be nil."
  (let ((i (string-search "?" url)))
    (cons (substring url 0 i) (and i (substring url (1+ i))))))

(defun req--query-to-body ()
  "Move the query string into its body."
  (let* ((r (req--parse))
         (url (req--r-url r))
         (split (req--split-url url))
         (query (cdr split))
         (original (req--recall (list 'body url))))
    (unless (req--r-body-beg r)
      (if original
          (pcase-let ((`(,url* ,ctype ,length ,body) original))
            (req--set-url url*)
            (when ctype (req--set-header "Content-Type" ctype))
            (when length (req--set-header "Content-Length" length))
            (req--set-body body))
        (let* ((ctype (or (req--header r "Content-Type") req-default-content-type))
               (kind (req--kind ctype)))
          (when (and (eq kind 'multipart) (not (req--boundary ctype)))
            (setq ctype (concat ctype "; boundary=" (req--new-boundary))))
          (if (or (null query) (string-empty-p query))
              (req--set-header "Content-Type" ctype)
            (let ((body (pcase kind
                          ('form query) ; verbatim: payloads keep their encoding
                          ('nil (error "Query cannot become %s" ctype))
                          (_ (req--convert query 'form kind (req--boundary ctype))))))
              (req--remember (list 'query (car split) body) url)
              (req--set-url (car split))
              (req--set-header "Content-Type" ctype)
              (when req-add-content-length
                (req--set-header "Content-Length" "0"))
              (req--set-body body))))))))

(defun req--body-to-query ()
  "Move the body into its query string."
  (let* ((r (req--parse))
         (body (req--body r))
         (url (req--r-url r))
         (ctype (req--header r "Content-Type")))
    (when body
      (let* ((kind (req--detect body ctype))
             (query (if (eq kind 'form) (string-trim body)
                      (req--convert body kind 'form)))
             (new (or (req--recall (list 'query url body))
                      (concat url
                              (cond ((string-empty-p query) "")
                                    ((not (string-search "?" url)) "?")
                                    ((string-match-p "[?&]\\'" url) "")
                                    (t "&"))
                              query))))
        (req--remember (list 'body new) (list url ctype (req--header r "Content-Length") body))
        (req--set-url new)
        (req--set-body nil)))
    (req--set-header "Content-Type" nil)
    (req--set-header "Content-Length" nil)))

(defun req--adapt-body (old-ctype)
  "Convert the body from OLD-CTYPE to its Content-Type."
  (let* ((r (req--parse))
         (ctype (req--header r "Content-Type"))
         (to (req--kind ctype))
         (body (req--body r))
         (from (and body (req--detect body old-ctype)))
         (boundary (req--boundary ctype)))
    (when (and (eq to 'multipart) (not boundary))
      (setq boundary (or (and (eq from 'multipart)
                              (substring (car (split-string body "[\r\n]")) 2))
                         (req--new-boundary)))
      ;; Insert after the value, so point stays where the user left it.
      (save-excursion
        (goto-char (nth 2 (req--find-header r "Content-Type")))
        (skip-chars-backward "; \t")
        (delete-region (point) (line-end-position))
        (insert "; boundary=" boundary)))
    ;; A leftover boundary means nothing outside multipart.
    (when (and boundary (not (eq to 'multipart)))
      (req--set-header "Content-Type"
                       (replace-regexp-in-string
                        ";[ \t]*boundary=\\(?:\"[^\"]*\"\\|[^;]*\\)" "" ctype)))
    ;; An envelope is a valid body for the plain XML types too.
    (when (and body (not (eq from to))
               (not (and (eq from 'soap) (eq to 'xml) (not (eq (req--kind old-ctype) 'soap)))))
      (let* ((recalled (req--recall (list to body)))
             (new (cond ((eq to 'multipart) (req--convert body from to boundary))
                        (recalled)
                        (t (req--convert body from to)))))
        (req--remember (list from new) body)
        (req--set-body new)))))

(defun req--adapt (old-method old-ctype)
  "Adapt the request after a change from OLD-METHOD and OLD-CTYPE.
Return non-nil if something was rewritten."
  (let* ((r (req--parse))
         (method (req--r-method r))
         (ctype (req--header r "Content-Type"))
         (tick (buffer-chars-modified-tick))
         (req--inhibit t))
    (undo-boundary)
    (condition-case err
        (atomic-change-group
          (cond
           ((and (member old-method req--query-methods)
                 (member method req--body-methods))
            (req--query-to-body))
           ((and (not (member old-method req--query-methods))
                 (member method req--query-methods))
            (req--body-to-query))
           ((and (req--kind ctype)
                 (not (eq (req--kind ctype) (req--kind old-ctype))))
            (req--adapt-body old-ctype)))
          (unless (= tick (buffer-chars-modified-tick))
            (req--sync-content-length)))
      (error (message "req: parameters left as they were: %s"
                      (error-message-string err))))
    (/= tick (buffer-chars-modified-tick))))

(defun req--before-change (beg _end)
  "Record the method and Content-Type before an edit at BEG."
  (when (and req-auto-adapt (not req--inhibit) (not undo-in-progress)
             (not req--baseline))
    (when-let* ((r (req--parse))
                ((<= (req--r-line-beg r) beg (req--r-headers-end r))))
      (setq req--baseline (list (req--r-method r)
                                (req--header r "Content-Type"))))))

(defun req--after-change (beg end _len)
  "Note an edit in a body, and forget the pending header edit if needed.
That is the case when BEG..END came from undo or pasted lines."
  (if undo-in-progress
      (setq req--body-edit nil)
    (when (and req-auto-content-length (not req--inhibit) (not req--body-edit))
      (when-let* ((r (req--parse)))
        (setq req--body-edit (> beg (req--r-headers-end r))))))
  (when (and req--baseline (not req--inhibit)
             (or undo-in-progress
                 (save-match-data
                   (string-match-p "\n[^\n]*[^ \t\r\n]"
                                   (buffer-substring-no-properties beg end)))))
    (setq req--baseline nil)))

(defun req--settle ()
  "Adapt the request with a pending edit, if the edited values are complete."
  (when req--baseline
    (pcase-let* ((`(,old-method ,old-ctype) req--baseline)
                 (r (req--parse)))
      (if (not r)
          (setq req--baseline nil)
        (let* ((method (req--r-method r))
               (ctype (req--header r "Content-Type"))
               (method-ok (member method req-methods))
               (ctype-ok (or (null old-ctype) (req--kind ctype)
                             (member ctype req-content-types))))
          (when method-ok
            (req--adapt old-method (if ctype-ok old-ctype ctype))
            ;; Keep waiting only while Content-Type is missing or half-typed.
            (setq req--baseline
                  (unless ctype-ok (list method old-ctype)))))))))

(defun req--on-token-p ()
  "Non-nil if point is still on the method or the Content-Type line."
  (when-let* ((r (req--parse)))
    (or (<= (req--r-line-beg r) (point) (req--r-method-end r))
        (and (<= (req--r-headers-beg r) (point) (req--r-headers-end r))
             (let ((case-fold-search t))
               (save-excursion
                 (beginning-of-line)
                 (looking-at-p "content-type")))))))

(defun req--post-command ()
  "Update Content-Length, and settle a pending edit now or schedule it."
  (when (and req--body-edit (not completion-in-region-mode))
    ;; Same undo group as the edit itself, so both are undone together.
    (let ((req--inhibit t))
      (setq req--body-edit nil)
      (save-match-data (req--sync-content-length))))
  (when (timerp req--timer)
    (cancel-timer req--timer)
    (setq req--timer nil))
  (when req--baseline
    (save-match-data
      (cond ((not (req--on-token-p)) (req--settle))
            (req-adapt-delay
             (setq req--timer
                   (run-with-idle-timer req-adapt-delay nil #'req--idle-settle
                                        (current-buffer))))))))

(defun req--idle-settle (buffer)
  "Settle the pending edit of BUFFER unless a completion is in progress."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq req--timer nil)
      (unless buffer-read-only
        ;; An open popup means the user is still choosing, unless what is
        ;; written already is a complete new value.
        (when (and completion-in-region-mode (req--ready-p))
          (completion-in-region-mode -1))
        (unless completion-in-region-mode
          (req--settle))))))

(defun req--ready-p ()
  "Non-nil if the pending edit left a complete value that needs adapting."
  (when-let* ((req--baseline)
              (r (req--parse)))
    (let ((kind (req--kind (req--header r "Content-Type"))))
      (or (and (not (equal (req--r-method r) (car req--baseline)))
               (member (req--r-method r) req-methods))
          (and kind (not (eq kind (req--kind (cadr req--baseline)))))))))

(defun req-toggle-auto-adapt ()
  "Toggle automatic adaptation in this buffer."
  (interactive)
  (setq-local req-auto-adapt (not req-auto-adapt))
  (setq req--baseline nil)
  (message "Automatic adaptation %s" (if req-auto-adapt "on" "off")))

(defun req-change-method (method)
  "Change the method of the request to METHOD and adapt it."
  (interactive
   (list (let ((r (req--parse-or-error)))
           (req--prompt (format "Method (now %s): " (req--r-method r))
                        (remove (req--r-method r) req-methods) 'req-method))))
  (let* ((r (req--parse-or-error))
         (old-ctype (req--header r "Content-Type")))
    (undo-boundary)
    (let ((req--inhibit t)) (req--set-method method))
    (req--adapt (req--r-method r) old-ctype)
    (setq req--baseline nil)))

(defun req-change-content-type (ctype)
  "Change the Content-Type of the request to CTYPE and convert it."
  (interactive (list (req--prompt "Content-Type: " req-content-types 'req-value)))
  (let* ((r (req--parse-or-error))
         (old-ctype (req--header r "Content-Type")))
    (undo-boundary)
    (let ((req--inhibit t)) (req--set-header "Content-Type" ctype))
    (req--adapt (req--r-method r) old-ctype)
    (setq req--baseline nil)))

;;;; Completion

;; "json" should find application/json.  Your own `completion-styles' and
;; `completion-category-overrides' still take precedence.
(dolist (category '(req-value req-header))
  (add-to-list 'completion-category-defaults
               `(,category (styles basic substring))))

(defun req--table (candidates category)
  "Return a case-insensitive table for CANDIDATES that keeps their order.
CATEGORY is its completion category."
  (lambda (string pred action)
    (if (eq action 'metadata)
        `(metadata (category . ,category)
                   (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (let ((completion-ignore-case t))
        (complete-with-action action candidates string pred)))))

(defun req--prompt (prompt candidates category &optional require-match)
  "Read one of CANDIDATES with PROMPT, keeping their order.
CATEGORY and REQUIRE-MATCH are as usual.  Emacs 31 lists them right away."
  (completing-read
   prompt
   (lambda (string pred action)
     (if (eq action 'metadata)
         `(metadata (category . ,category)
                    (display-sort-function . identity)
                    (cycle-sort-function . identity)
                    (eager-display . t)
                    (eager-update . t))
       (let ((completion-ignore-case t))
         (complete-with-action action candidates string pred))))
   nil require-match))

(defun req--complete-header-exit (_candidate status)
  "Add the colon after a header name when STATUS says it is complete."
  (when (memq status '(finished sole))
    (if (looking-at ":[ \t]*")
        (goto-char (match-end 0))
      (insert ": ")
      ;; Go straight to the values.
      (when (bound-and-true-p corfu-mode)
        (let ((buffer (current-buffer)) (pos (point)))
          (run-at-time 0 nil
                       (lambda ()
                         (when (and (eq buffer (window-buffer)) (= pos (point))
                                    (not completion-in-region-mode))
                           ;; Corfu draws its popup after a command, and a
                           ;; timer is not one.
                           (let ((this-command #'completion-at-point))
                             (completion-at-point)
                             (run-hooks 'post-command-hook))))))))))

(defun req--complete-settle (_candidate status)
  "Adapt the request as soon as STATUS says a value was accepted."
  (when (memq status '(finished sole))
    (req--settle)))

(defun req--open-tag (beg end)
  "Return the innermost XML element left open between BEG and END."
  (save-excursion
    (goto-char beg)
    (let (stack)
      (while (search-forward "<" end t)
        (backward-char)
        (let ((token (buffer-substring-no-properties
                      (point) (min end (or (req--xml-token-end) (1+ (point)))))))
          (forward-char (length token))
          (cond ((string-prefix-p "</" token) (pop stack))
                ((or (string-match-p "\\`<[?!]" token) (string-suffix-p "/>" token)))
                ((string-match "\\`<\\([^ \t\r\n>/]+\\)" token)
                 (push (match-string 1 token) stack)))))
      (car stack))))

(defun req-completion-at-point ()
  "Complete methods, header names, header values and closing XML tags."
  (save-match-data
    (let ((bol (line-beginning-position)) (eol (line-end-position))
          (pt (point)) (r (req--parse)) (case-fold-search t))
      (cond
       ;; Closing XML tag
       ((and r (req--r-body-beg r) (> pt (req--r-body-beg r))
             (save-excursion (re-search-backward "</\\([-:._[:alnum:]]*\\)\\=" bol t)))
        (let* ((beg (match-beginning 1))
               (tag (req--open-tag (req--r-body-beg r) (- beg 2))))
          (when tag
            (list beg pt (req--table (list tag) 'req-tag)
                  :company-prefix-length t
                  :exit-function (lambda (_ status)
                                   (when (and (memq status '(finished sole))
                                              (not (eq (char-after) ?>)))
                                     (insert ">")))))))
       ;; Request line
       ((or (and (null r) (string-match-p "\\`[a-z]*\\'" (buffer-substring bol pt)))
            (and r (= bol (req--r-line-beg r)) (<= pt (req--r-method-end r))))
        (list bol (if r (req--r-method-end r) pt)
              (req--table req-methods 'req-method)
              :company-kind (lambda (_) 'method)
              :company-prefix-length t
              :exclusive 'no
              :exit-function
              (lambda (candidate status)
                (when (and (memq status '(finished sole)) (eolp))
                  (insert " "))
                (req--complete-settle candidate status))))
       ((and r (= bol (req--r-line-beg r)))
        (when-let* ((beg (save-excursion
                           (skip-chars-backward "HTPhtp/0-9." bol)
                           (and (> (point) (1+ (req--r-method-end r)))
                                (looking-at-p "H") (memq (char-before) '(?\s ?\t))
                                (point)))))
          (list beg eol
                (req--table '("HTTP/1.1" "HTTP/2" "HTTP/1.0") 'req-version)
                :exclusive 'no)))
       ;; Header name
       ((and r (<= (req--r-headers-beg r) pt (req--r-headers-end r))
             (string-match-p "\\`[-a-z0-9]*\\'" (buffer-substring bol pt)))
        (let* ((end (save-excursion (skip-chars-forward "-a-zA-Z0-9") (point)))
               (here (buffer-substring-no-properties bol end))
               (used (delete here (mapcar #'car (req--headers r)))))
          (list bol end
                (req--table (cl-remove-if
                             (lambda (h) (cl-member h used :test #'string-equal-ignore-case))
                             (mapcar #'car req-headers))
                            'req-header)
                :annotation-function
                (lambda (c) (concat "  " (cdr (assoc c req-headers))))
                :company-kind (lambda (_) 'property)
                :exclusive 'no
                :exit-function #'req--complete-header-exit)))
       ;; Header value
       ((and r (<= (req--r-headers-beg r) pt (req--r-headers-end r))
             (save-excursion (goto-char bol) (looking-at req--header-re))
             (>= pt (match-beginning 2)))
        (let* ((name (downcase (match-string-no-properties 1)))
               (listp (member name req--list-headers))
               (beg (save-excursion
                      (goto-char pt)
                      (if (and listp (re-search-backward ",[ \t]*" (match-beginning 2) t))
                          (progn (goto-char (match-end 0)) (min pt (point)))
                        (goto-char bol) (looking-at req--header-re)
                        (match-beginning 2))))
               (end (if listp (save-excursion (skip-chars-forward "^,\r\n") (point))
                      (save-excursion (goto-char bol) (looking-at req--header-re)
                                      (max pt (match-end 2)))))
               (values (if (equal name "content-type") req-content-types
                         (cdr (assoc name req-header-values)))))
          (when values
            (list beg end (req--table values 'req-value)
                  :company-kind (lambda (_) 'value)
                  :company-prefix-length t
                  :exclusive 'no
                  :exit-function
                  (and (equal name "content-type") #'req--complete-settle)))))))))

(defun req--eldoc (callback &rest _)
  "Describe the header at point through CALLBACK."
  (save-excursion
    (beginning-of-line)
    (save-match-data
      (when-let* (((looking-at req--header-re))
                  (name (match-string-no-properties 1))
                  (r (req--parse))
                  ((<= (req--r-headers-beg r) (point) (req--r-headers-end r)))
                  (doc (cdr (cl-assoc name req-headers
                                      :test #'string-equal-ignore-case))))
        (funcall callback doc :thing name :face 'req-header-name)))))

;;;; Highlighting

(defun req--paint (beg end face)
  "Put FACE on BEG..END."
  (when (and beg end (< beg end))
    (put-text-property beg end 'face face)))

(defun req--paint-params (beg end)
  "Highlight name=value pairs between BEG and END."
  (goto-char beg)
  (while (and (< (point) end)
              (re-search-forward "\\([^=&\n]*\\)\\(=?\\)\\([^&\n]*\\)\\(&?\\)" end t))
    (if (= (match-beginning 0) (match-end 0))
        (forward-char 1)
      (req--paint (match-beginning 1) (match-end 1) 'req-param-name)
      (req--paint (match-beginning 2) (match-end 2) 'req-delimiter)
      (req--paint (match-beginning 3) (match-end 3) 'req-param-value)
      (req--paint (match-beginning 4) (match-end 4) 'req-delimiter))))

(defun req--paint-json (beg end)
  "Highlight JSON between BEG and END."
  (goto-char beg)
  (let ((re (concat "\\(" req--json-string-re "\\)\\([ \t]*:\\)?"
                    "\\|\\_<\\(?:true\\|false\\|null\\)\\_>"
                    "\\|-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][-+]?[0-9]+\\)?")))
    (while (re-search-forward re end t)
      (if (match-beginning 1)
          (req--paint (match-beginning 1) (match-end 1)
                      (if (match-beginning 2) 'req-param-name 'req-param-value))
        (req--paint (match-beginning 0) (match-end 0) 'req-literal)))))

(defun req--paint-markup (beg end)
  "Highlight XML or HTML between BEG and END."
  (goto-char beg)
  (while (re-search-forward
          (concat "</?\\([-:._[:alnum:]]+\\)"
                  "\\|[ \t]\\([-:._[:alnum:]]+\\)=\\(\"[^\"\n]*\"\\|'[^'\n]*'\\)"
                  "\\|\\(&#?[[:alnum:]]+;\\)"
                  "\\|\\(<[?!][^>\n]*>?\\)")
          end t)
    (req--paint (match-beginning 1) (match-end 1) 'font-lock-function-name-face)
    (req--paint (match-beginning 2) (match-end 2) 'req-param-name)
    (req--paint (match-beginning 3) (match-end 3) 'req-param-value)
    (req--paint (match-beginning 4) (match-end 4) 'req-literal)
    (req--paint (match-beginning 5) (match-end 5) 'req-delimiter)))

(defun req--paint-graphql (beg end)
  "Highlight GraphQL between BEG and END."
  (goto-char beg)
  (while (re-search-forward
          "\\_<\\(query\\|mutation\\|subscription\\|fragment\\|on\\)\\_>\\|\\(\"[^\"\n]*\"\\)\\|\\($[_[:alnum:]]+\\)"
          end t)
    (req--paint (match-beginning 1) (match-end 1) 'font-lock-keyword-face)
    (req--paint (match-beginning 2) (match-end 2) 'req-param-value)
    (req--paint (match-beginning 3) (match-end 3) 'font-lock-variable-name-face)))

(defun req--paint-multipart (beg end)
  "Highlight multipart delimiters and part headers between BEG and END."
  (goto-char beg)
  (let ((case-fold-search t))
    (while (re-search-forward
            "^\\(--.+\\)$\\|^\\(content-[-a-z]+\\):\\|[; ]\\(?:file\\)?name=\\(\"[^\"\n]*\"\\)"
            end t)
      (req--paint (match-beginning 1) (match-end 1) 'req-delimiter)
      (req--paint (match-beginning 2) (match-end 2) 'req-header-name)
      (req--paint (match-beginning 3) (match-end 3) 'req-param-name))))

(defun req--paint-headers (beg end)
  "Highlight header lines between BEG and END."
  (goto-char beg)
  (beginning-of-line)
  (while (< (point) end)
    (skip-chars-forward " \t")
    (when (looking-at req--header-re)
      (req--paint (match-beginning 1) (match-end 1) 'req-header-name)
      (req--paint (match-beginning 2) (match-end 2) 'req-header-value))
    (forward-line 1)))

(defun req--paint-body (family beg end)
  "Highlight BEG..END, part of a body with the syntax of FAMILY."
  (when (< beg end)
    (pcase family
      ('json (req--paint-json beg end))
      ('xml (req--paint-markup beg end))
      ('multipart (req--paint-multipart beg end))
      ('graphql (req--paint-graphql beg end))
      ('form
       (req--paint-params beg end)
       (when (and req-pretty-forms
                  ;; Only in a buffer the user sees.  Org highlights its blocks
                  ;; in a hidden one, where this mode is off, and would copy
                  ;; the line breaks from it.
                  font-lock-mode)
         (goto-char beg)
         (while (search-forward "&" end t)
           (put-text-property (1- (point)) (point) 'display "&\n")))))))

(defun req--fontify (limit)
  "Font-lock matcher that highlights up to LIMIT by itself and returns nil."
  (let ((from (line-beginning-position)))
    (when-let* ((r (req--parse)))
      (when (<= from (req--r-line-beg r) limit)
        (if (string-prefix-p "HTTP/" (req--r-method r))
            (progn
              (req--paint (req--r-line-beg r) (req--r-method-end r) 'req-version)
              (req--paint (req--r-url-beg r) (req--r-url-end r)
                          (pcase (string-to-char (req--r-url r))
                            (?2 'req-status-ok)
                            ((or ?1 ?3) 'req-status-other)
                            (_ 'req-status-error))))
          (req--paint (req--r-line-beg r) (req--r-method-end r)
                      (if (member (req--r-method r) req-methods)
                          'req-method 'req-unknown-method))
          (req--paint (req--r-url-beg r) (req--r-url-end r) 'req-url))
        (when-let* ((i (string-search "?" (req--r-url r)))
                    (q (+ (req--r-url-beg r) i)))
          (req--paint q (1+ q) 'req-delimiter)
          (req--paint-params (1+ q) (req--r-url-end r)))
        (when-let* ((v (req--r-version-beg r)))
          (req--paint v (+ v (length (req--r-version r))) 'req-version)))
      (req--paint-headers (max from (req--r-headers-beg r))
                          (min limit (req--r-headers-end r)))
      (when-let* ((body (req--r-body-beg r)))
        (req--paint-body (req--body-family r) (max from body) (min limit (req--r-body-end r)))))
    (goto-char limit)
    nil))

;;;; curl import and export

(defun req--shell-quote (string)
  "Quote STRING for a POSIX shell, readably.  Use $\\='...\\=' if needed."
  (if (string-match-p "[\x00-\x09\x0b-\x1f\x7f]" string)
      (concat "$'"
              (mapconcat (lambda (c)
                           (pcase c
                             (?\n "\\n") (?\r "\\r") (?\t "\\t")
                             (?\\ "\\\\") (?' "\\'")
                             ((pred (lambda (c) (or (< c 32) (= c 127))))
                              (format "\\x%02x" c))
                             (_ (string c))))
                         string "")
              "'")
    (concat "'" (string-replace "'" "'\\''" string) "'")))

(defun req-copy-as-curl ()
  "Copy the request as a curl command."
  (interactive)
  (req--settle)
  (let* ((r (req--parse-or-error))
         (method (req--r-method r)) (target (req--r-url r))
         (headers (req--headers r)) (body (req--body r))
         (host (cdr (assoc-string "host" headers t)))
         (url (cond ((string-match-p "\\`https?://" target) target)
                    ((member host '(nil "")) (user-error "There is no Host header"))
                    (t (concat req-default-scheme "://" host
                               (if (string-prefix-p "/" target) target "/")))))
         (lines (list (concat "curl " (req--shell-quote url)))))
    (cl-flet ((add (option &optional value)
                (push (if value (concat option " " (req--shell-quote value)) option)
                      lines)))
      (cond ((equal method "HEAD") (add "--head"))
            ((or body (not (equal method "GET"))) (add "-X" method)))
      (pcase (req--r-version r)
        ("HTTP/1.0" (add "--http1.0"))
        ("HTTP/1.1" (add "--http1.1"))
        ((or "HTTP/2" "HTTP/2.0") (add "--http2")))
      (when (string-match-p "/\\.\\.?\\(?:/\\|\\'\\|[?]\\)" url) (add "--path-as-is"))
      (when (string-match-p "[][{}]" url) (add "--globoff"))
      (when (equal target "*") (add "--request-target" "*"))
      (when (assoc-string "accept-encoding" headers t) (add "--compressed"))
      (pcase-dolist (`(,name . ,value) headers)
        ;; curl computes the length itself.
        (unless (string-equal-ignore-case name "content-length")
          (add "-H" (if (string-empty-p value) (concat name ";")
                      (concat name ": " value)))))
      (when body
        (add "--data-raw" (if (eq (req--kind (req--header r "Content-Type")) 'multipart)
                              (concat (string-replace
                                       "\n" "\r\n" (string-replace "\r\n" "\n" body))
                                      "\r\n")
                            body))))
    (kill-new (string-join (nreverse lines) " \\\n  "))
    (message "Copied as curl")))

(defun req--shell-split (string)
  "Split STRING into words like a POSIX shell, including $\\='...\\='."
  (with-temp-buffer
    (insert (replace-regexp-in-string "\\\\\r?\n" " " string))
    (goto-char (point-min))
    (let (words word)
      (while (not (eobp))
        (cond
         ((looking-at "[ \t\r\n]+")
          (when word (push word words) (setq word nil))
          (goto-char (match-end 0)))
         ((looking-at "'\\([^']*\\)'")
          (setq word (concat word (match-string 1)))
          (goto-char (match-end 0)))
         ((looking-at "\\$'\\([^'\\]*\\(?:\\\\\\(?:.\\|\n\\)[^'\\]*\\)*\\)'")
          (let ((end (match-end 0)) (raw (match-string 1)))
            (setq word
                  (concat word
                          (replace-regexp-in-string
                           "\\\\\\(?:x[[:xdigit:]]\\{1,2\\}\\|u[[:xdigit:]]\\{4\\}\\|.\\)"
                           (lambda (m)
                             (pcase (aref m 1)
                               ((or ?x ?u)
                                (if (length> m 2)
                                    (string (string-to-number (substring m 2) 16)) m))
                               (?n "\n") (?r "\r") (?t "\t") (?0 "\0")
                               (c (string c))))
                           raw t t)))
            (goto-char end)))
         ((looking-at "\"\\([^\"\\]*\\(?:\\\\\\(?:.\\|\n\\)[^\"\\]*\\)*\\)\"")
          (let ((end (match-end 0)) (raw (match-string 1)))
            (setq word (concat word (replace-regexp-in-string
                                     "\\\\\\([\"\\$`]\\)" "\\1" raw t)))
            (goto-char end)))
         ((looking-at "\\\\\\(.\\)")
          (setq word (concat word (match-string 1)))
          (goto-char (match-end 0)))
         ((memq (char-after) '(?' ?\")) (user-error "Unbalanced quotes"))
         (t (setq word (concat word (string (char-after))))
            (forward-char 1))))
      (when word (push word words))
      (nreverse words))))

(defconst req--curl-ignored-with-value
  '("-o" "--output" "-m" "--max-time" "--connect-timeout" "-w" "--write-out"
    "--retry" "-c" "--cookie-jar" "--cacert" "-E" "--cert" "--key" "--resolve"
    "--ciphers" "-x" "--proxy" "-K" "--config" "-T" "--upload-file")
  "Options of curl that take a value and are skipped when importing.")

(defun req--from-curl (command)
  "Translate the curl COMMAND to request text."
  (let ((words (req--shell-split command))
        method url headers data form get skipped compressed
        (version "HTTP/1.1"))
    (unless (and words (string-match-p "\\`\\(?:.*/\\)?curl\\(?:\\.exe\\)?\\'" (pop words)))
      (user-error "That does not look like a curl command"))
    ;; Normalize --opt=value and -XPOST.
    (setq words
          (cl-loop for w in words
                   if (string-match "\\`-\\([XHdFbAeux]\\)\\(.+\\)" w)
                   append (list (concat "-" (match-string 1 w)) (match-string 2 w))
                   else collect w))
    (while words
      (let ((w (pop words)))
        (pcase w
          ((or "-X" "--request") (setq method (pop words)))
          ((or "-H" "--header")
           (let ((h (pop words)))
             (if (string-match "\\`\\([^:;]+\\);\\'" h)
                 (push (cons (match-string 1 h) "") headers)
               (when (string-match "\\`\\([^:]+\\):[ \t]*\\(\\(?:.\\|\n\\)*\\)\\'" h)
                 (push (cons (match-string 1 h) (match-string 2 h)) headers)))))
          ((or "-d" "--data" "--data-raw" "--data-binary" "--data-ascii")
           (push (pop words) data))
          ("--json"
           (push (pop words) data)
           (push '("Content-Type" . "application/json") headers)
           (push '("Accept" . "application/json") headers))
          ("--data-urlencode"
           (let* ((v (pop words)) (i (string-search "=" v)))
             (push (if i (concat (substring v 0 i) (if (= i 0) "" "=")
                                 (url-hexify-string (substring v (1+ i))))
                     (url-hexify-string v))
                   data)))
          ((or "-F" "--form" "--form-string")
           (let* ((v (pop words)) (i (or (string-search "=" v) (length v))))
             (push (cons (substring v 0 i)
                         (substring v (min (length v) (1+ i))))
                   form)))
          ((or "-b" "--cookie") (push (cons "Cookie" (pop words)) headers))
          ((or "-A" "--user-agent") (push (cons "User-Agent" (pop words)) headers))
          ((or "-e" "--referer") (push (cons "Referer" (pop words)) headers))
          ((or "-u" "--user")
           (push (cons "Authorization"
                       (concat "Basic " (base64-encode-string
                                         (encode-coding-string (pop words) 'utf-8) t)))
                 headers))
          ((or "-G" "--get") (setq get t))
          ((or "-I" "--head") (setq method "HEAD"))
          ("--http2" (setq version "HTTP/2"))
          ("--url" (setq url (pop words)))
          ("--compressed" (setq compressed t))
          ((pred (lambda (w) (member w req--curl-ignored-with-value)))
           (push w skipped) (pop words))
          ((pred (string-prefix-p "-")) (push w skipped))
          (_ (setq url w)))))
    (unless url (user-error "The curl command has no URL"))
    (unless (string-match-p "\\`[a-z]+://" url) (setq url (concat "http://" url)))
    (when (and compressed (not (assoc-string "accept-encoding" headers t)))
      (push '("Accept-Encoding" . "gzip, deflate") headers))
    (setq headers (nreverse headers)
          data (and data (string-join (nreverse data) "&")))
    (when (and get data)
      (setq url (concat url (if (string-search "?" url) "&" "?") data) data nil))
    (string-match "\\`\\([a-z]+\\)://\\([^/?#]+\\)\\([^#]*\\)" url)
    (let* ((host (match-string 2 url)) (target (match-string 3 url))
           (boundary (and form (req--new-boundary))))
      (unless (string-prefix-p "/" target) (setq target (concat "/" target)))
      (when form
        (setq headers (append headers
                              (list (cons "Content-Type"
                                          (concat "multipart/form-data; boundary=" boundary))))
              data (req--multipart-build (nreverse form) boundary)))
      (when (and data (not (assoc-string "content-type" headers t)))
        (setq headers (append headers (list (cons "Content-Type" "application/x-www-form-urlencoded")))))
      (unless (assoc-string "host" headers t)
        (push (cons "Host" host) headers))
      (when (cl-set-difference skipped '("-s" "-S" "-sS" "-i" "-v" "-k" "--insecure" "-L" "--location"
                                         "--globoff" "-g" "--path-as-is" "--http1.1")
                               :test #'equal)
        (message "req: ignored curl options: %s" (string-join (nreverse skipped) " ")))
      (concat (format "%s %s %s\n" (or method (if data "POST" "GET")) target version)
              (mapconcat (lambda (h) (format "%s: %s\n" (car h) (cdr h))) headers "")
              "\n" data))))

(defun req-import-curl (command)
  "Insert the curl COMMAND, by default from the kill ring, as the request."
  (interactive
   (list (let ((kill (ignore-errors (current-kill 0))))
           (if (and kill (string-match-p "\\`[ \t\n]*[^ \t\n]*curl\\b" kill))
               kill (read-string "curl command: ")))))
  (req--insert-request (req--from-curl command)))

(defun req--insert-request (text)
  "Make TEXT the contents of the buffer, asking before replacing a request."
  (unless (or (string-blank-p (buffer-string))
              (y-or-n-p "Replace the current request? "))
    (user-error "Nothing changed"))
  (let ((req--inhibit t))
    (setq req--baseline nil)
    (erase-buffer)
    (insert text)
    (req--sync-content-length)
    (goto-char (req--r-url-beg (req--parse)))))

;;;; Editing helpers

(defun req--graphql-tokens (text)
  "Split GraphQL TEXT into tokens, without blank space and commas."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (tokens)
      (while (progn (skip-chars-forward " \t\r\n,") (not (eobp)))
        (let ((beg (point)))
          (cond ((looking-at "\"\"\"")
                 (goto-char (match-end 0))
                 (unless (search-forward "\"\"\"" nil t) (error "Unfinished string")))
                ((looking-at req--json-string-re) (goto-char (match-end 0)))
                ((looking-at "#.*") (goto-char (match-end 0)))
                ((looking-at "\\.\\.\\.\\|[$@]?[-+._[:alnum:]]+") (goto-char (match-end 0)))
                ((looking-at "[][(){}:=!|&]") (forward-char 1))
                (t (error "Not valid GraphQL")))
          (push (buffer-substring beg (point)) tokens)))
      (nreverse tokens))))

(defun req--graphql-format (text &optional compact)
  "Reindent GraphQL TEXT, or put it on one line if COMPACT."
  (let ((depth 0) (parens 0) (previous nil) (before nil) (out nil))
    (dolist (token (req--graphql-tokens text))
      (let* ((comment (string-prefix-p "#" token))
             (glue
              (cond
               ((null previous) "")
               ((and compact (or comment (string-prefix-p "#" previous)))
                (error "GraphQL with comments cannot go on one line"))
               ((string-prefix-p "#" previous) 'line)
               ;; Arguments, variables and values stay on one line.
               ((> parens 0)
                (cond ((or (member token '(")" "]" "}" ":" "!"))
                           (member previous '("(" "[" "{")))
                       "")
                      ((member previous '(":" "=" "|" "&")) " ")
                      ((member token '("=" "|" "&")) " ")
                      (t ", ")))
               ((member token '("(" ":" "!")) "")
               ((equal token "{") " ")
               ((equal token "}") 'line)
               ((equal previous "{") 'line)
               ((= depth 0) (if (equal previous "}") 'blank " "))
               (comment 'line)
               ((or (equal previous ":") (string-prefix-p "@" token)) " ")
               ((equal previous "...") (if (equal token "on") " " ""))
               ((and (equal previous "on") (equal before "...")) " ")
               (t 'line))))
        (when (member token '("}" ")" "]"))
          (if (> parens 0) (cl-decf parens)
            (unless (and (equal token "}") (> depth 0)) (error "Unbalanced GraphQL"))
            (cl-decf depth)))
        (push (cond ((stringp glue) glue)
                    (compact " ")
                    (t (concat (if (eq glue 'blank) "\n\n" "\n")
                               (make-string (* 2 depth) ?\s))))
              out)
        (push token out)
        (cond ((member token '("(" "[")) (cl-incf parens))
              ((equal token "{") (if (> parens 0) (cl-incf parens) (cl-incf depth))))
        (setq before previous previous token)))
    (unless (= 0 depth parens) (error "Unbalanced GraphQL"))
    (apply #'concat (nreverse out))))

(defun req--multipart-format (text compact)
  "Format the parts of multipart TEXT that declare a structured type.
COMPACT is as in `req--format'."
  (let* ((delimiter (car (split-string text "\r?\n")))
         (re (concat "^" (regexp-quote delimiter) "\\(?:--\\)?[ \t\r]*$")))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        (forward-line 1)
        (let ((beg (point)) (case-fold-search t) kind)
          (when (re-search-forward "^[ \t\r]*\n" nil t)
            (let ((body (copy-marker (point)))
                  (end (save-excursion
                         (and (re-search-forward re nil t)
                              (copy-marker (1- (match-beginning 0)))))))
              (goto-char beg)
              (when (re-search-forward "^content-type:[ \t]*\\(.*\\)$" body t)
                (setq kind (req--kind (match-string 1))))
              (when (and end kind (< body end) (not (eq kind 'multipart)))
                (let* ((old (buffer-substring body end))
                       (new (ignore-errors (req--format old kind compact))))
                  (when (and new (not (equal old new)))
                    (goto-char body)
                    (delete-region body end)
                    (insert new))))
              (goto-char body)))))
      (buffer-string))))

(defun req--format (text kind &optional compact)
  "Return body TEXT of KIND in its own style, or minified if COMPACT.
Signal an error if TEXT is not valid."
  (pcase kind
    ((or 'json 'json-patch)
     (req--json-read text)
     (req--json-format text compact))
    ('ndjson
     (mapconcat (lambda (line) (req--json-read line) (req--json-format line t))
                (split-string text "[\r\n]+" t "[ \t]+") "\n"))
    ((or 'xml 'soap)
     (req--xml-parse text)
     (req--xml-format text compact))
    ('graphql (req--graphql-format text compact))
    ('multipart (req--multipart-format text compact))
    ('form (string-trim text))
    (_ (error "There is no format for this body"))))

(defun req--replace-body (new)
  "Replace the body with NEW, which differs only in blank space.
Point stays on the same character.  So do markers and the window, unless the
body is so long that computing a minimal edit would make saving slow."
  (let* ((r (req--parse)) (beg (req--r-body-beg r)) (end (req--r-body-end r))
         (count (and (<= beg (point) end) (req--count-ink beg (point)))))
    (if (> (- end beg) 100000)
        (req--set-body new)
      ;; Emacs 31 takes the text itself and deprecates passing a function.
      (replace-region-contents beg end
                               (if (>= emacs-major-version 31) new (lambda () new))
                               0.2))
    (when count
      (goto-char beg)
      (while (> count 0)
        (skip-chars-forward " \t\r\n")
        (setq count (- count (skip-chars-forward "^ \t\r\n" (min (point-max)
                                                                (+ (point) count)))))))))

(defun req--count-ink (beg end)
  "Count the characters between BEG and END that are not blank."
  (save-excursion
    (goto-char beg)
    (let ((count 0))
      (while (< (point) end)
        (skip-chars-forward " \t\r\n" end)
        (cl-incf count (skip-chars-forward "^ \t\r\n" end)))
      count)))

(defun req-format-body (&optional compact)
  "Format the body in the style of its type, or minify it if COMPACT.
Minifying also turns off `req-format-on-save' in this buffer, since saving
would undo it."
  (interactive "P")
  (let* ((r (req--parse-or-error))
         (body (or (req--body r) (user-error "The request has no body")))
         (kind (req--detect body (req--header r "Content-Type")))
         (new (condition-case err (req--format body kind compact)
                (error (user-error "%s" (error-message-string err)))))
         (req--inhibit t))
    (unless (equal new body) (req--replace-body new))
    (req--sync-content-length)
    (when (and compact req-format-on-save (not req--response))
      (setq-local req-format-on-save nil)
      (message "Minified; format on save is now off in this buffer"))))

(defun req--format-before-save ()
  "Format the body if it is valid and matches its Content-Type."
  (when-let* ((req-format-on-save)
              (r (req--parse))
              (body (req--body r))
              (ctype (req--header r "Content-Type"))
              (kind (req--detect body ctype))
              ((eq (req--family kind) (req--family (req--kind ctype))))
              (new (ignore-errors (req--format body kind)))
              ((not (equal new body))))
    (let ((req--inhibit t)
          ;; A length that was already wrong is wrong on purpose.
          (right (equal (req--header r "Content-Length")
                        (number-to-string (req--content-length r)))))
      (undo-boundary)
      (req--replace-body new)
      (when right (req--sync-content-length)))))

(defun req-toggle-format-on-save ()
  "Toggle formatting on save in this buffer."
  (interactive)
  (setq-local req-format-on-save (not req-format-on-save))
  (message "Format on save %s" (if req-format-on-save "on" "off")))

(defun req-update-content-length ()
  "Set Content-Length to the size of the body, adding the header if missing."
  (interactive)
  (let ((r (req--parse-or-error)) (req--inhibit t))
    (req--set-header "Content-Length"
                     (number-to-string (req--content-length r)))))

(defvar req-templates
  '(("GET" . "GET / HTTP/1.1\nHost: HOST\nAccept: */*\n")
    ("POST form" . "POST / HTTP/1.1\nHost: HOST\nContent-Type: application/x-www-form-urlencoded\nContent-Length: 0\n\nname=value\n")
    ("POST JSON" . "POST / HTTP/1.1\nHost: HOST\nContent-Type: application/json\nContent-Length: 0\n\n{\n  \"name\": \"value\"\n}\n")
    ("POST XML" . "POST / HTTP/1.1\nHost: HOST\nContent-Type: application/xml\nContent-Length: 0\n\n<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<root>\n  <name>value</name>\n</root>\n")
    ("POST SOAP" . "POST / HTTP/1.1\nHost: HOST\nContent-Type: application/soap+xml\nContent-Length: 0\n\n<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<soap:Envelope xmlns:soap=\"http://www.w3.org/2003/05/soap-envelope\">\n  <soap:Body>\n    <Operation/>\n  </soap:Body>\n</soap:Envelope>\n")
    ("POST GraphQL" . "POST /graphql HTTP/1.1\nHost: HOST\nContent-Type: application/json\nContent-Length: 0\n\n{\n  \"query\": \"query { __typename }\",\n  \"variables\": {}\n}\n")
    ("POST file upload" . "POST /upload HTTP/1.1\nHost: HOST\nContent-Type: multipart/form-data; boundary=----reqUpload\nContent-Length: 0\n\n------reqUpload\nContent-Disposition: form-data; name=\"file\"; filename=\"test.txt\"\nContent-Type: text/plain\n\ncontent\n------reqUpload--\n")
    ("PUT JSON" . "PUT /items/1 HTTP/1.1\nHost: HOST\nContent-Type: application/json\nContent-Length: 0\n\n{\n  \"name\": \"value\"\n}\n")
    ("PUT text file" . "PUT /file.txt HTTP/1.1\nHost: HOST\nContent-Type: text/plain\nContent-Length: 0\n\ncontent\n")
    ("PATCH merge" . "PATCH /items/1 HTTP/1.1\nHost: HOST\nContent-Type: application/merge-patch+json\nContent-Length: 0\n\n{\n  \"name\": \"value\"\n}\n")
    ("PATCH JSON Patch" . "PATCH /items/1 HTTP/1.1\nHost: HOST\nContent-Type: application/json-patch+json\nContent-Length: 0\n\n[\n  {\n    \"op\": \"replace\",\n    \"path\": \"/name\",\n    \"value\": \"value\"\n  }\n]\n")
    ("DELETE" . "DELETE /items/1 HTTP/1.1\nHost: HOST\n")
    ("OPTIONS CORS preflight" . "OPTIONS / HTTP/1.1\nHost: HOST\nOrigin: https://example.org\nAccess-Control-Request-Method: PUT\nAccess-Control-Request-Headers: content-type\n")
    ("PROPFIND WebDAV" . "PROPFIND / HTTP/1.1\nHost: HOST\nDepth: 1\nContent-Type: application/xml\nContent-Length: 0\n\n<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<propfind xmlns=\"DAV:\">\n  <allprop/>\n</propfind>\n")
    ("MOVE WebDAV" . "MOVE /a.txt HTTP/1.1\nHost: HOST\nDestination: /b.txt\nOverwrite: F\n")
    ("WebSocket upgrade" . "GET /ws HTTP/1.1\nHost: HOST\nConnection: Upgrade\nUpgrade: websocket\nSec-WebSocket-Version: 13\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\n"))
  "Alist of (NAME . TEXT) offered by `req-insert-template'.
HOST becomes the Host of the request being replaced.")

(defun req-insert-template (name)
  "Start the request from the template NAME."
  (interactive (list (req--prompt "Template: " req-templates 'req-template t)))
  (let* ((text (string-remove-suffix "\n" (cdr (assoc name req-templates))))
         (r (req--parse))
         (host (or (and r (req--header r "Host")) "example.com")))
    (req--insert-request
     (concat (string-replace "Host: HOST" (concat "Host: " host) text)
             (unless (string-search "\n\n" text) "\n\n")))))

;;;; Decoding and encoding

(defconst req--value-chars "^ \t\r\n&=?;,\"'<>"
  "Characters of a value, for `skip-chars-forward'.")

(defvar mm-url-html-entities)

(defun req--bytes-to-text (bytes)
  "Decode BYTES as UTF-8, or signal an error if they are not text."
  ;; The -unix variant keeps CRLF as it is.
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (when (string-match-p "[\x3fff80-\x3fffff]" text)
      (user-error "The result is binary, not text"))
    text))

(defun req--text-to-bytes (text)
  "Encode TEXT as UTF-8."
  (encode-coding-string text 'utf-8-unix))

(defun req--base64-decode (string)
  "Decode base64 STRING, which may be URL-safe, unpadded or percent-encoded."
  (let* ((text (if (string-search "%" string) (url-unhex-string string t) string))
         (text (replace-regexp-in-string "[ \t\r\n]+\\|=+[ \t\r\n]*\\'" "" text))
         (text (string-replace "_" "/" (string-replace "-" "+" text)))
         (text (concat text (make-string (mod (- (length text)) 4) ?=))))
    (req--bytes-to-text (condition-case nil (base64-decode-string text)
                          (error (user-error "Not valid base64"))))))

(defun req--base64-encode (string)
  "Encode STRING as base64."
  (base64-encode-string (req--text-to-bytes string) t))

(defun req--base64url-encode (string)
  "Encode STRING as URL-safe base64 without padding, as in a JWT."
  (base64url-encode-string (req--text-to-bytes string) t))

(defun req--html-decode (string)
  "Decode the HTML entities of STRING; unknown ones are left alone."
  (require 'mm-url)
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     "&\\(?:#\\([0-9]+\\)\\|#[xX]\\([[:xdigit:]]+\\)\\|\\([[:alpha:]][[:alnum:]]*\\)\\);"
     (lambda (m)
       (let ((code (cond ((match-string 1 m) (string-to-number (match-string 1 m)))
                         ((match-string 2 m) (string-to-number (match-string 2 m) 16))
                         ((equal m "&apos;") ?')
                         (t (alist-get (intern (match-string 3 m)) mm-url-html-entities)))))
         (req--code-to-string code m)))
     string t t)))

(defun req--html-encode (string)
  "Escape the characters of STRING that are special in HTML."
  (replace-regexp-in-string
   "[&<>\"']"
   (lambda (m) (pcase m ("&" "&amp;") ("<" "&lt;") (">" "&gt;") ("\"" "&quot;") (_ "&#39;")))
   string t t))

(defun req--code-to-string (code fallback)
  "Return the character CODE as a string, or FALLBACK if it is not valid."
  (if (and code (<= code #x10ffff) (not (<= #xd800 code #xdfff)))
      (string code) fallback))

(defun req--unicode-decode (string)
  "Decode the \\uXXXX and \\u{X} escapes of STRING, including surrogate pairs."
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     (concat "\\\\u\\(?:\\([dD][89abAB][[:xdigit:]]\\{2\\}\\)\\\\u\\([dD][c-fC-F][[:xdigit:]]\\{2\\}\\)"
             "\\|\\([[:xdigit:]]\\{4\\}\\)\\|{\\([[:xdigit:]]+\\)}\\)")
     (lambda (m)
       (let ((high (match-string 1 m)) (low (match-string 2 m))
             (single (or (match-string 3 m) (match-string 4 m))))
         (req--code-to-string
          (if high (+ #x10000 (ash (- (string-to-number high 16) #xd800) 10)
                      (- (string-to-number low 16) #xdc00))
            (string-to-number single 16))
          m)))
     string t t)))

(defun req--unicode-encode (string)
  "Write STRING with \\uXXXX escapes, except for ASCII letters and digits."
  (mapconcat (lambda (c)
               (cond ((or (<= ?a c ?z) (<= ?A c ?Z) (<= ?0 c ?9)) (string c))
                     ((< c #x10000) (format "\\u%04x" c))
                     (t (let ((c (- c #x10000)))
                          (format "\\u%04x\\u%04x" (+ #xd800 (ash c -10))
                                  (+ #xdc00 (logand c #x3ff)))))))
             string ""))

(defun req--hex-decode (string)
  "Decode hexadecimal STRING, such as 6162, 0x6162, \\x61\\x62 or 61 62."
  (let ((hex (replace-regexp-in-string "\\\\x\\|0x\\|[ \t\r\n:]+" "" string)))
    (unless (and (cl-evenp (length hex)) (string-match-p "\\`[[:xdigit:]]+\\'" hex))
      (user-error "Not valid hexadecimal"))
    (req--bytes-to-text
     (apply #'unibyte-string
            (cl-loop for i from 0 below (length hex) by 2
                     collect (string-to-number (substring hex i (+ i 2)) 16))))))

(defun req--hex-encode (string)
  "Write the UTF-8 bytes of STRING in hexadecimal."
  (mapconcat (lambda (b) (format "%02x" b)) (req--text-to-bytes string) ""))

(defvar req-codecs
  '(("URL" :decode req--decode :encode url-hexify-string)
    ("Base64" :decode req--base64-decode :encode req--base64-encode
     :chars "-A-Za-z0-9+/_%" :padded t)
    ("Base64 URL-safe" :encode req--base64url-encode)
    ;; Only the escapes change, so these can take a whole text with spaces.
    ("HTML entities" :decode req--html-decode :encode req--html-encode
     :chars "^\"<>\r\n")
    ("Unicode \\uXXXX" :decode req--unicode-decode :encode req--unicode-encode
     :chars "^\"<>&=\r\n")
    ("Hex" :decode req--hex-decode :encode req--hex-encode
     :chars "0-9A-Fa-fx\\\\"))
  "Formats offered by `req-decode' and `req-encode', as (NAME . PLIST).
:decode and :encode are functions from string to string; a format is only
offered for those it has.  :chars are the characters of an encoded value, for
`skip-chars-forward', and :padded means that it may end in `=' signs.")

(defun req--value-bounds (chars &optional padded)
  "Return (BEG . END) of the run of CHARS at point.
If PADDED, the run may end in `=' signs."
  (save-excursion
    ;; On the padding, or right after it, the text is behind point.
    (when (and padded (= 0 (save-excursion (skip-chars-forward chars))))
      (skip-chars-backward "="))
    (skip-chars-backward chars)
    (let ((beg (point)))
      (skip-chars-forward chars)
      (when (= beg (point)) (user-error "There is no value at point"))
      (when padded (skip-chars-forward "="))
      (cons beg (point)))))

(defun req--recode (action prompt)
  "Ask for a format with PROMPT and apply its ACTION, :decode or :encode.
Use the region if it is active, or else the value at point."
  (barf-if-buffer-read-only)
  (let* ((region (and (use-region-p) (cons (region-beginning) (region-end))))
         (name (req--prompt prompt
                            (cl-loop for (name . codec) in req-codecs
                                     when (plist-get codec action) collect name)
                            'req-codec t))
         (codec (or (cdr (assoc name req-codecs)) (user-error "No format chosen")))
         (bounds (or region
                     (if (eq action :decode)
                         (req--value-bounds (or (plist-get codec :chars) req--value-chars)
                                            (plist-get codec :padded))
                       (req--value-bounds req--value-chars))))
         (old (buffer-substring-no-properties (car bounds) (cdr bounds)))
         (new (funcall (plist-get codec action) old)))
    (if (equal old new)
        (message "%s: nothing to change" name)
      (req--replace-region (car bounds) (cdr bounds) new))))

(defun req-decode ()
  "Decode the region, or the value at point, from a format you choose.
See `req-codecs'."
  (interactive)
  (req--recode :decode "Decode: "))

(defun req-encode ()
  "Encode the region, or the value at point, in a format you choose.
See `req-codecs'."
  (interactive)
  (req--recode :encode "Encode: "))

;;;; Indentation

(defun req--indent-line ()
  "Indent a line of a JSON or XML body; leave everything else alone."
  (let* ((r (req--parse))
         (family (and r (req--r-body-beg r)
                      (> (line-beginning-position) (req--r-body-beg r))
                      (req--body-family r))))
    (when (memq family '(json xml))
      (let ((column
             (save-excursion
               (beginning-of-line)
               (let ((closing (looking-at-p (if (eq family 'json) "[ \t]*[]}]" "[ \t]*</"))))
                 (skip-chars-backward " \t\r\n")
                 (max 0 (+ (current-indentation)
                           (if (if (eq family 'json) (memq (char-before) '(?\{ ?\[))
                                 (req--xml-opens-p))
                               2 0)
                           (if closing -2 0)))))))
        (if (<= (current-column) (current-indentation))
            (indent-line-to column)
          (save-excursion (indent-line-to column)))))))

(defun req--xml-opens-p ()
  "Non-nil if this line starts more XML elements than it ends."
  (let ((n 0) (end (line-end-position)))
    (save-excursion
      (beginning-of-line)
      (skip-chars-forward " \t")
      ;; A leading closing tag already moved this line.
      (when (looking-at "</[^>]*>") (goto-char (match-end 0)))
      (while (re-search-forward "<\\(/\\)?[^?! \t\n>/][^>\n]*?\\(/\\)?>" end t)
        (cond ((match-beginning 1) (cl-decf n))
              ((not (match-beginning 2)) (cl-incf n)))))
    (> n 0)))

;;;; Diagnostics

(defun req--json-error-position (err beg)
  "Return the buffer position of the JSON error ERR in a body starting at BEG."
  (max beg
       (pcase (cdr err)
         ;; Emacs 29: the position is in bytes, but the column is not.
         (`(,(pred stringp) ,_ ,line ,column . ,_)
          (save-excursion
            (goto-char beg)
            (forward-line (1- line))
            (+ (point) column -1)))
         ;; Emacs 30 and later; 31 no longer gives the column.
         (`(,_ ,_ ,(and (pred integerp) position)) (+ beg position -1))
         (_ beg))))

(defun req--problems (r)
  "Return the problems of request R as a list of (BEG END TYPE MESSAGE)."
  (let* ((headers (req--headers r)) (body (req--body r))
         (ctype (req--header r "Content-Type")) (kind (req--kind ctype))
         (length (req--find-header r "Content-Length"))
         (chunked (req--header r "Transfer-Encoding"))
         (line (list (req--r-line-beg r) (req--r-url-end r)))
         out)
    (cl-flet ((add (beg end type text) (push (list beg end type text) out)))
      (when (and (not (string-match-p "\\`https?://" (req--r-url r)))
                 (not (assoc-string "host" headers t)))
        (add (car line) (cadr line) :warning "No Host header"))
      (when (and body (member (req--r-method r) req--query-methods))
        (add (car line) (cadr line) :note (format "%s with a body" (req--r-method r))))
      (when (and length chunked)
        (add (nth 3 length) (nth 2 length) :note
             "Content-Length together with Transfer-Encoding"))
      (when (and length (not chunked))
        (let ((size (number-to-string (req--content-length r))))
          (unless (equal size (car length))
            (add (nth 3 length) (nth 2 length) :warning
                 (format "Content-Length is %s but the body has %s bytes"
                         (car length) size)))))
      (let (seen)
        (req--map-headers
         (lambda ()
           (let ((name (downcase (match-string-no-properties 1))))
             (when (member name seen)
               (add (match-beginning 1) (match-end 1) :note "Repeated header"))
             (push name seen)))
         r))
      (when body
        (let ((beg (req--r-body-beg r)) (end (req--r-body-end r))
              (actual (req--detect body ctype)))
          (cond
           ((and kind actual (not (eq (req--family kind) (req--family actual))))
            (add beg (min end (save-excursion (goto-char beg) (line-end-position)))
                 :warning (format "Content-Type says %s but the body looks like %s"
                                  kind actual)))
           ((eq (req--family kind) 'json)
            (condition-case err
                (if (eq kind 'ndjson) (req--to-value body 'ndjson)
                  (ignore (json-parse-string body)))
              (json-error
               (let ((pos (min (1- end) (req--json-error-position err beg))))
                 (add pos (1+ pos) :error
                      (if (stringp (cadr err)) (format "Invalid JSON: %s" (cadr err))
                        (or (get (car err) 'error-message) "Invalid JSON")))))
              (error (add beg end :error "Invalid NDJSON"))))
           ((and (eq (req--family kind) 'xml) (not (string-search "<!DOCTYPE" body)))
            (condition-case err (req--xml-parse body)
              (error (add beg end :error (error-message-string err))))))))
      (save-excursion
        (goto-char (req--r-headers-beg r))
        (while (< (point) (req--r-headers-end r))
          (unless (looking-at-p req--header-re)
            (add (point) (line-end-position) :error "Not a header"))
          (forward-line 1))))
    (nreverse out)))

(declare-function flymake-make-diagnostic "flymake")

(defun req-flymake (report-fn &rest _)
  "Flymake backend: check the request and call REPORT-FN."
  (funcall report-fn
           (save-match-data
             (mapcar (lambda (p)
                       (pcase-let ((`(,beg ,end ,type ,text) p))
                         (flymake-make-diagnostic (current-buffer) beg
                                                  (max end (min (1+ beg) (point-max)))
                                                  type
                                                  ;; Emacs 31 can show who reports it.
                                                  (if (>= emacs-major-version 31)
                                                      (list "req" nil text) text))))
                     (when-let* ((r (req--parse))) (req--problems r))))))

;;;; Mode

(defvar-keymap req-mode-map
  :doc "Keymap for `req-mode'."
  "C-c C-l" #'req-update-content-length
  "C-c C-o" #'req-insert-template
  "C-c C-v" #'req-change-method
  "C-c C-t" #'req-change-content-type
  "C-c C-a" #'req-toggle-auto-adapt
  "C-c C-f" #'req-format-body
  "C-c C-s" #'req-toggle-format-on-save
  "C-c d" #'req-decode
  "C-c e" #'req-encode
  "C-c C-w" #'req-copy-as-curl
  "C-c C-y" #'req-import-curl)

(defvar req-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Raw requests are full of unbalanced quotes; colouring is done by hand.
    (modify-syntax-entry ?\" "." table)
    (modify-syntax-entry ?' "." table)
    (modify-syntax-entry ?- "_" table)
    table)
  "Syntax table for `req-mode'.")

(defun req--setup ()
  "Set what requests and responses have in common."
  (setq-local indent-line-function #'req--indent-line
              ;; Saving must not add or remove bytes of the request.
              require-final-newline nil
              delete-trailing-lines nil
              ;; KEYWORDS-ONLY is nil so that jit-lock refreshes what follows an
              ;; edit; the syntax table has no strings or comments to paint.
              font-lock-defaults '(((req--fontify)) nil)
              font-lock-extra-managed-props '(display)
              ;; Copied text must not carry the visual line breaks of forms.
              filter-buffer-substring-function
              (lambda (beg end &optional delete)
                (substring-no-properties
                 (buffer-substring--filter beg end delete)))))

;;;###autoload
(define-derived-mode req-mode prog-mode "Req"
  "Major mode for editing raw HTTP requests.

\\{req-mode-map}"
  (req--setup)
  (add-hook 'before-save-hook #'req--format-before-save nil t)
  (add-hook 'completion-at-point-functions #'req-completion-at-point nil t)
  (add-hook 'flymake-diagnostic-functions #'req-flymake nil t)
  (add-hook 'eldoc-documentation-functions #'req--eldoc nil t)
  (add-hook 'before-change-functions #'req--before-change nil t)
  (add-hook 'after-change-functions #'req--after-change nil t)
  (add-hook 'post-command-hook #'req--post-command nil t))

(defvar-keymap req-response-mode-map
  :doc "Keymap for `req-response-mode'."
  "C-c C-f" #'req-format-body
  "C-c d" #'req-decode
  "C-c e" #'req-encode)

;;;###autoload
(define-derived-mode req-response-mode prog-mode "Req-Response"
  "Major mode for raw HTTP responses, or only their bodies.

\\{req-response-mode-map}"
  :syntax-table req-mode-syntax-table
  (setq req--response t)
  ;; A response is a record of what the server said.
  (setq-local req-auto-content-length nil)
  (req--setup))

;;;###autoload
(defun req-scratch ()
  "Open a scratch buffer for requests."
  (interactive)
  (pop-to-buffer (get-buffer-create "*req*"))
  (unless (derived-mode-p 'req-mode) (req-mode))
  (when (= (buffer-size) 0)
    (insert "GET / HTTP/1.1\nHost: example.com\nAccept: */*\n\n")
    (goto-char (+ (point-min) 5))
    (setq req--baseline nil)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.req\\'" . req-mode))

(provide 'req-mode)
;;; req-mode.el ends here
