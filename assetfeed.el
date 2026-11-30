;;; assetfeed.el --- Check text for AI writing with the AssetFeed AI Detector -*- lexical-binding: t; -*-

;; Copyright (C) 2026 AssetFeed

;; Author: AssetFeed <support@assetfeed.com>
;; Assisted-by: Claude:claude-opus-5-5
;; URL: https://github.com/assetfeed/assetfeed.el
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: convenience, wp

;; SPDX-License-Identifier: MIT

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `assetfeed-check' sends the active region, or the whole buffer, to the
;; AssetFeed AI Detector.  It shows the AI-written share and the verdict in a
;; result buffer and highlights the paragraphs the detector flagged.
;; `assetfeed-clear' removes the highlights.
;;
;; The detector reads English text only and needs at least 50 words.  The
;; result is a probabilistic estimate, not proof.
;;
;; Set `assetfeed-api-key' or the ASSETFEED_API_KEY environment variable.
;; Create a key at https://assetfeed.com/api-keys.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)

(defgroup assetfeed nil
  "Check text for AI writing with the AssetFeed AI Detector."
  :group 'convenience
  :prefix "assetfeed-"
  :link '(url-link "https://assetfeed.com/ai-content-detector"))

(defcustom assetfeed-api-key nil
  "AssetFeed API key.
When nil, the ASSETFEED_API_KEY environment variable is used."
  :type '(choice (const :tag "Use ASSETFEED_API_KEY" nil) string))

(defcustom assetfeed-timeout 60
  "Seconds to wait for the detector's response."
  :type 'integer)

(defface assetfeed-ai
  '((t :inherit warning))
  "Face for paragraphs the detector marked as likely AI-written.")

(defface assetfeed-unsure
  '((t :inherit shadow))
  "Face for paragraphs the detector was unsure about.")

(defconst assetfeed--endpoint "https://api.assetfeed.com/api/v1/ai-detector/checks"
  "AI Detector endpoint.")

(defconst assetfeed--http-messages
  '((401 . "The AI check needs a valid AssetFeed API key.")
    (402 . "Not enough credits for this check.")
    (429 . "Too many checks at once. Try again in a minute.")
    (503 . "The detector is busy. Try again in a minute."))
  "Messages for HTTP error statuses.")

(defconst assetfeed--verdicts
  '(("AI" . "Likely AI-written")
    ("HUMAN" . "Likely human-written")
    ("UNSURE" . "Unsure"))
  "Labels for the detector's verdicts.")

(defconst assetfeed--rank '(("HUMAN" . 0) ("UNSURE" . 1) ("AI" . 2))
  "Order of verdicts, weakest first.")

(defconst assetfeed--space "[\t\n\v\f\r \u00A0\u0085\u2028\u2029]+"
  "Characters the detector treats as a line break or collapses to a space.
The detector splits its input into paragraphs at line breaks, so each
paragraph sent must be a single line without any of these.")

(defvar assetfeed--latest (make-hash-table :test #'eq :weakness 'key)
  "Map from a buffer to the token of the latest check started in it.
Kept outside the buffer so a mode change or a killed buffer does not lose it.")

;;;; Pure helpers

(defun assetfeed--paragraphs (start end)
  "Return blank-line separated paragraphs between START and END.
Each item is a plist (:start POS :end POS :text STRING) with whitespace
collapsed in :text, the same way the detector does.  Paragraphs with no
text left are skipped, so indexes match the detector's paragraph numbers."
  (let (out)
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (skip-chars-forward " \t\n" end)
        (when (< (point) end)
          (let ((pstart (point)))
            (if (re-search-forward "\n[ \t]*\n" end 'move)
                (goto-char (match-beginning 0))
              (goto-char end))
            (skip-chars-backward " \t\n" pstart)
            ;; The detector's trim also strips NUL at both ends.
            (let ((text (string-trim
                         (replace-regexp-in-string
                          assetfeed--space " "
                          (buffer-substring-no-properties pstart (point)))
                         "[ \0]+" "[ \0]+")))
              (unless (string-empty-p text)
                (push (list :start pstart :end (point) :text text) out)))))))
    (nreverse out)))

(defun assetfeed--clamp (n)
  "Clamp number N to 0..1, or return nil if N is not a number."
  (and (numberp n) (min 1.0 (max 0.0 n))))

(defun assetfeed--verdict (v)
  "Return V upcased if it is a known verdict, else nil."
  (and (stringp v) (assoc (upcase v) assetfeed--rank) (upcase v)))

(defun assetfeed--parse (status body)
  "Turn HTTP STATUS and response BODY into a result plist.
Return (:error MESSAGE) when the check failed."
  (let* ((json (ignore-errors
                 ;; json.el works in every Emacs build; json-parse-string needs libjansson before Emacs 30.
                 (let ((json-object-type 'alist) (json-array-type 'list)
                       (json-key-type 'symbol) (json-null nil) (json-false nil))
                   (json-read-from-string body))))
         (data (and (consp json) (alist-get 'data json)))
         (state (and (consp data) (alist-get 'status data))))
    (if (>= status 400)
        (let* ((err (and (consp json) (alist-get 'error json)))
               (msg (and (consp err) (alist-get 'message err))))
          (list :error (or (alist-get status assetfeed--http-messages)
                           (and (stringp msg) (not (string-empty-p (string-trim msg)))
                                (string-trim msg))
                           "The AI check failed.")))
      (cond
       ((not (stringp state)) (list :error "The AI check failed."))
       ((equal state "too_short")
        (list :error "The text is too short. The detector needs at least 50 words."))
       ((equal state "unsupported_language")
        (list :error "The detector supports English text only."))
       ((not (equal state "ok"))
        (list :error "The detector could not score this text."))
       (t
        (list :verdict (assetfeed--verdict (alist-get 'verdict data))
              :ai-fraction (or (assetfeed--clamp (alist-get 'ai_fraction data)) 0.0)
              :words (let ((w (alist-get 'words data)))
                       (if (numberp w) (max 0 (floor w)) 0))
              :segments
              (delq nil
                    (mapcar
                     (lambda (w)
                       (let ((v (and (listp w) (assetfeed--verdict (alist-get 'verdict w)))))
                         (when v
                           (list :verdict v
                                 :score (assetfeed--clamp (alist-get 'score w))
                                 :paragraphs (seq-filter #'natnump
                                                         (let ((p (alist-get 'paragraphs w)))
                                                           (and (listp p) p)))))))
                     (let ((ws (alist-get 'windows data))) (and (listp ws) ws))))))))))

(defun assetfeed--flagged (segments)
  "Return (INDEX . SEGMENT) for paragraphs flagged by AI or unsure SEGMENTS.
Each paragraph keeps its strongest segment; the list is sorted by INDEX."
  (let (best)
    (dolist (s segments)
      (let ((v (plist-get s :verdict)))
        (unless (equal v "HUMAN")
          (dolist (i (plist-get s :paragraphs))
            (let ((cur (alist-get i best)))
              (when (or (not cur)
                        (let ((r (alist-get v assetfeed--rank nil nil #'equal))
                              (rc (alist-get (plist-get cur :verdict) assetfeed--rank nil nil #'equal)))
                          (or (> r rc)
                              (and (= r rc)
                                   (> (or (plist-get s :score) 0)
                                      (or (plist-get cur :score) 0))))))
                (setf (alist-get i best) s)))))))
    (sort best (lambda (a b) (< (car a) (car b))))))

(defun assetfeed--describe (segment)
  "One line describing a flagged SEGMENT."
  (let ((label (cdr (assoc (plist-get segment :verdict) assetfeed--verdicts)))
        (score (plist-get segment :score)))
    (if score
        (format "%s. AI score %d%%" label (round (* 100 score)))
      label)))

(defun assetfeed--summary (result paragraphs)
  "Text for the result buffer from RESULT and the checked PARAGRAPHS."
  (let* ((verdict (plist-get result :verdict))
         (lines
          (append
           (list "AI writing check" ""
                 (format "AI-written share: %d%%" (round (* 100 (plist-get result :ai-fraction)))))
           ;; No verdict in the response: leave the line out rather than guess one.
           (and verdict
                (list (format "Verdict: %s" (cdr (assoc verdict assetfeed--verdicts)))))
           (list (format "Words checked: %d" (plist-get result :words))
                 "" "Flagged paragraphs")))
         (shown 0))
    (dolist (item (assetfeed--flagged (plist-get result :segments)))
      (let ((p (nth (car item) paragraphs)))
        (when p
          (setq shown (1+ shown))
          (setq lines (append lines
                              (list (format "Lines %d-%d: %s."
                                            (plist-get p :first-line)
                                            (plist-get p :last-line)
                                            (assetfeed--describe (cdr item)))))))))
    (when (zerop shown)
      (setq lines (append lines (list "No paragraphs were flagged."))))
    (string-join (append lines (list "" "This is a probabilistic estimate, not proof."))
                 "\n")))

;;;; Network

(defun assetfeed--api-key ()
  "Return the API key, or nil when none is set."
  (let ((key (string-trim (or (and (stringp assetfeed-api-key) assetfeed-api-key)
                              (getenv "ASSETFEED_API_KEY")
                              ""))))
    ;; The key goes into an HTTP header; refuse control characters.
    (unless (or (string-empty-p key) (string-match-p "[[:cntrl:]]" key))
      key)))

(defun assetfeed--request (key text callback)
  "POST TEXT to the detector with KEY and call CALLBACK with STATUS and BODY.
STATUS is 0 when the host could not be reached.  Return the buffer of the
request."
  (let ((url-request-method "POST")
        (url-request-extra-headers
         `(("Content-Type" . "application/json")
           ("Accept" . "application/json")
           ("Authorization" . ,(concat "Bearer " key))))
        (url-request-data (encode-coding-string (json-encode `((text . ,text))) 'utf-8)))
    (url-retrieve
     assetfeed--endpoint
     (lambda (_events)
       (let ((status (or (bound-and-true-p url-http-response-status) 0))
             body)
         (goto-char (point-min))
         (when (re-search-forward "\r?\n\r?\n" nil t)
           (setq body (decode-coding-string
                       (buffer-substring-no-properties (point) (point-max)) 'utf-8)))
         (kill-buffer (current-buffer))
         (funcall callback status (or body ""))))
     nil t t)))

;;;; Commands

(defun assetfeed--overlays-clear (&optional buffer)
  "Remove AssetFeed highlights from BUFFER, or the current buffer."
  (with-current-buffer (or buffer (current-buffer))
    (remove-overlays (point-min) (point-max) 'assetfeed t)))

(defun assetfeed--release (paragraphs)
  "Detach the markers of PARAGRAPHS so they stop slowing down edits."
  (dolist (p paragraphs)
    (set-marker (plist-get p :start) nil)
    (set-marker (plist-get p :end) nil)))

;;;###autoload
(defun assetfeed-check (start end)
  "Check the region from START to END for AI writing.
Without an active region, check the whole buffer."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (list (point-min) (point-max))))
  (let ((buffer (current-buffer))
        (paragraphs (assetfeed--paragraphs start end))
        (key (assetfeed--api-key)))
    (cond
     ((null paragraphs) (user-error "AssetFeed: There is no text to check"))
     ((null key)
      (user-error "AssetFeed: Add your AssetFeed API key: set `assetfeed-api-key' or ASSETFEED_API_KEY"))
     (t
      (dolist (p paragraphs)
        (plist-put p :first-line (line-number-at-pos (plist-get p :start)))
        (plist-put p :last-line (line-number-at-pos (plist-get p :end)))
        ;; Markers keep the highlights on the right text if the buffer is edited while waiting.
        (plist-put p :start (copy-marker (plist-get p :start)))
        (plist-put p :end (copy-marker (plist-get p :end))))
      (assetfeed--overlays-clear buffer)
      (message "AssetFeed: Checking for AI writing...")
      (let* ((token (list 'check))
             (state (list :done nil :timer nil :request nil))
             (finish
              (lambda (result)
                (unless (plist-get state :done)
                  (plist-put state :done t)
                  (when (plist-get state :timer) (cancel-timer (plist-get state :timer)))
                  ;; A newer check in the same buffer supersedes this one.
                  (when (eq (gethash buffer assetfeed--latest) token)
                    (remhash buffer assetfeed--latest)
                    (assetfeed--show buffer paragraphs result))
                  (assetfeed--release paragraphs)))))
        (puthash buffer token assetfeed--latest)
        (plist-put state :timer
                   (run-at-time assetfeed-timeout nil
                                (lambda ()
                                  ;; Finish first: deleting the process runs its sentinel, which calls back.
                                  (funcall finish (list :error (alist-get 503 assetfeed--http-messages)))
                                  (let ((req (plist-get state :request)))
                                    (when (buffer-live-p req)
                                      (let ((proc (get-buffer-process req)))
                                        (when proc
                                          ;; Without its sentinel url-http cannot resend the request.
                                          (set-process-sentinel proc #'ignore)
                                          (delete-process proc)))
                                      (kill-buffer req))))))
        (condition-case nil
            (plist-put state :request
                       (assetfeed--request
                        key
                        (mapconcat (lambda (p) (plist-get p :text)) paragraphs "\n")
                        (lambda (status body)
                          (funcall finish
                                   (if (zerop status)
                                       (list :error "Could not reach the AI detector.")
                                     (assetfeed--parse status body))))))
          (error (funcall finish (list :error "Could not reach the AI detector.")))))))))

(defun assetfeed--show (buffer paragraphs result)
  "Highlight flagged PARAGRAPHS in BUFFER and display RESULT."
  (if-let* ((err (plist-get result :error)))
      (message "AssetFeed: %s" err)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (dolist (item (assetfeed--flagged (plist-get result :segments)))
          (let ((p (nth (car item) paragraphs)))
            (when (and p (< (plist-get p :start) (plist-get p :end)))
              (let ((ov (make-overlay (plist-get p :start) (plist-get p :end))))
                (overlay-put ov 'assetfeed t)
                (overlay-put ov 'face (if (equal (plist-get (cdr item) :verdict) "AI")
                                          'assetfeed-ai
                                        'assetfeed-unsure))
                (overlay-put ov 'help-echo (assetfeed--describe (cdr item)))))))))
    (with-current-buffer (get-buffer-create "*AssetFeed*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (assetfeed--summary result paragraphs) "\n"))
      (special-mode)
      (display-buffer (current-buffer)))))

;;;###autoload
(defun assetfeed-clear ()
  "Remove AssetFeed highlights from the current buffer."
  (interactive)
  (assetfeed--overlays-clear))

(provide 'assetfeed)
;;; assetfeed.el ends here
