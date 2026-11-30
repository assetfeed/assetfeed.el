;;; assetfeed-test.el --- Tests for assetfeed.el -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'assetfeed)

(defconst assetfeed-test--ok
  "{\"data\":{\"status\":\"ok\",\"verdict\":\"ai\",\"ai_fraction\":0.62,\"words\":120,
    \"windows\":[{\"paragraphs\":[0],\"score\":0.2,\"verdict\":\"HUMAN\"},
                 {\"paragraphs\":[1,2],\"score\":0.55,\"verdict\":\"UNSURE\"},
                 {\"paragraphs\":[2],\"score\":0.91,\"verdict\":\"AI\"}]}}")

(ert-deftest assetfeed-test-paragraphs ()
  (with-temp-buffer
    (insert "First  line\nstill first.\n\n  \nSecond.\n\n\nThird\n")
    (let ((ps (assetfeed--paragraphs (point-min) (point-max))))
      (should (equal (mapcar (lambda (p) (plist-get p :text)) ps)
                     '("First line still first." "Second." "Third"))))))

(ert-deftest assetfeed-test-parse-ok ()
  (let ((r (assetfeed--parse 200 assetfeed-test--ok)))
    (should (equal (plist-get r :verdict) "AI"))
    (should (= (plist-get r :words) 120))
    (should (= (length (plist-get r :segments)) 3))
    (let ((flagged (assetfeed--flagged (plist-get r :segments))))
      (should (equal (mapcar #'car flagged) '(1 2)))
      (should (equal (plist-get (cdr (assq 2 flagged)) :verdict) "AI"))
      (should (equal (assetfeed--describe (cdr (assq 2 flagged))) "Likely AI-written. AI score 91%")))))

(ert-deftest assetfeed-test-parse-errors ()
  (should (string-match-p "valid AssetFeed API key" (plist-get (assetfeed--parse 401 "") :error)))
  (should (string-match-p "credits" (plist-get (assetfeed--parse 402 "") :error)))
  (should (equal (plist-get (assetfeed--parse 500 "") :error) "The AI check failed."))
  (should (string-match-p "50 words"
                          (plist-get (assetfeed--parse 200 "{\"data\":{\"status\":\"too_short\"}}") :error)))
  (should (string-match-p "English"
                          (plist-get (assetfeed--parse 200 "{\"data\":{\"status\":\"unsupported_language\"}}") :error)))
  (should (equal (plist-get (assetfeed--parse 200 "not json") :error) "The AI check failed.")))

(ert-deftest assetfeed-test-summary ()
  (let* ((r (assetfeed--parse 200 assetfeed-test--ok))
         (ps (list (list :first-line 1 :last-line 1) (list :first-line 3 :last-line 4)
                   (list :first-line 6 :last-line 6)))
         (s (assetfeed--summary r ps)))
    (should (string-match-p "AI-written share: 62%" s))
    (should (string-match-p "Lines 6-6: Likely AI-written. AI score 91%." s))
    (should (string-match-p "Lines 3-4: Unsure. AI score 55%." s))
    (should (string-match-p "not proof" s))))

(ert-deftest assetfeed-test-check-highlights ()
  (with-temp-buffer
    (insert "Para one.\n\nPara two.\n\nPara three.\n")
    (let ((assetfeed-api-key "k")
          (sent nil))
      (cl-letf (((symbol-function 'assetfeed--request)
                 (lambda (key text cb) (setq sent (list key text)) (funcall cb 200 assetfeed-test--ok)))
                ((symbol-function 'display-buffer) #'ignore))
        (assetfeed-check (point-min) (point-max)))
      (should (equal sent '("k" "Para one.\nPara two.\nPara three.")))
      (let ((ovs (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                             (overlays-in (point-min) (point-max)))))
        (should (= (length ovs) 2)))
      (assetfeed-clear)
      (should-not (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                              (overlays-in (point-min) (point-max)))))))

(ert-deftest assetfeed-test-api-key ()
  (let ((assetfeed-api-key " abc "))
    (should (equal (assetfeed--api-key) "abc")))
  (let ((assetfeed-api-key "a\nb"))
    (should-not (assetfeed--api-key))))

(ert-deftest assetfeed-test-paragraphs-server-whitespace ()
  ;; The detector splits at \r, \f, NEL, LS, PS and collapses NBSP; none may survive in a paragraph.
  (with-temp-buffer
    (insert "One\fstill one and one.\n\n \n\nTwo\rtwo.\n")
    (let ((ps (assetfeed--paragraphs (point-min) (point-max))))
      (should (equal (mapcar (lambda (p) (plist-get p :text)) ps)
                     '("One still one and one." "Two two."))))))

(ert-deftest assetfeed-test-parse-error-body ()
  (should (equal (plist-get (assetfeed--parse 422 "{\"error\":{\"message\":\"The text is too long.\"}}") :error)
                 "The text is too long."))
  (should (string-match-p "valid AssetFeed API key"
                          (plist-get (assetfeed--parse 401 "{\"error\":{\"message\":\"x\"}}") :error)))
  (should (equal (plist-get (assetfeed--parse 403 "{\"error\":{\"message\":5}}") :error)
                 "The AI check failed.")))

(ert-deftest assetfeed-test-flagged-tie-and-negative ()
  (let ((f (assetfeed--flagged (list (list :verdict "AI" :score 0.7 :paragraphs '(0))
                                     (list :verdict "AI" :score 0.9 :paragraphs '(0))))))
    (should (= (plist-get (cdr (assq 0 f)) :score) 0.9)))
  (let ((r (assetfeed--parse 200 "{\"data\":{\"status\":\"ok\",\"windows\":[{\"paragraphs\":[-1,0],\"verdict\":\"AI\"}]}}")))
    (should (equal (plist-get (car (plist-get r :segments)) :paragraphs) '(0)))
    (should-not (string-match-p "Verdict" (assetfeed--summary r (list (list :first-line 1 :last-line 1)))))))

(ert-deftest assetfeed-test-check-edit-and-supersede ()
  (with-temp-buffer
    (insert "Para one.\n\nPara two.\n\nPara three.\n")
    (let ((assetfeed-api-key "k") (cbs nil))
      (cl-letf (((symbol-function 'assetfeed--request)
                 (lambda (_key _text cb) (push cb cbs) nil))
                ((symbol-function 'display-buffer) #'ignore))
        (assetfeed-check (point-min) (point-max))
        ;; Text inserted before the paragraphs while the first check waits.
        (goto-char (point-min))
        (insert "New.\n\n")
        (funcall (car cbs) 200 assetfeed-test--ok)
        (let ((ov (car (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                                   (overlays-in (point-min) (point-max))))))
          (should ov))
        (should (equal (buffer-substring (point-min) (point-max))
                       "New.\n\nPara one.\n\nPara two.\n\nPara three.\n"))
        (let ((ai (seq-find (lambda (o) (eq (overlay-get o 'face) 'assetfeed-ai))
                            (overlays-in (point-min) (point-max)))))
          (should (equal (buffer-substring (overlay-start ai) (overlay-end ai)) "Para three.")))
        ;; Two checks: the late answer of the first one is ignored.
        (assetfeed-clear)
        (setq cbs nil)
        (assetfeed-check (point-min) (point-max))
        (assetfeed-check (point-min) (point-max))
        (funcall (cadr cbs) 200 assetfeed-test--ok)
        (should-not (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                                (overlays-in (point-min) (point-max))))
        (funcall (car cbs) 200 assetfeed-test--ok)
        (should (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                            (overlays-in (point-min) (point-max))))))))

(ert-deftest assetfeed-test-request-signals ()
  (with-temp-buffer
    (insert "Para one.\n")
    (let ((assetfeed-api-key "k") (msg nil))
      (cl-letf (((symbol-function 'assetfeed--request) (lambda (&rest _) (error "Boom")))
                ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (assetfeed-check (point-min) (point-max)))
      (should (equal msg "AssetFeed: Could not reach the AI detector.")))))

(ert-deftest assetfeed-test-mode-change-and-nul ()
  ;; A major-mode change while waiting must not drop the result.
  (with-temp-buffer
    (insert "Para one.\n\nPara two.\n\nPara three.\n")
    (let ((assetfeed-api-key "k") (cbs nil))
      (cl-letf (((symbol-function 'assetfeed--request) (lambda (_k _t cb) (push cb cbs) nil))
                ((symbol-function 'display-buffer) #'ignore))
        (assetfeed-check (point-min) (point-max))
        (text-mode)
        (funcall (car cbs) 200 assetfeed-test--ok)
        (should (seq-filter (lambda (o) (overlay-get o 'assetfeed))
                            (overlays-in (point-min) (point-max)))))))
  ;; The detector drops a line of only NUL; so must the paragraph list.
  (with-temp-buffer
    (insert "A.\n\n\0\0\n\nB.")
    (should (equal (mapcar (lambda (p) (plist-get p :text))
                           (assetfeed--paragraphs (point-min) (point-max)))
                   '("A." "B.")))))

(ert-deftest assetfeed-test-superseded-after-kill ()
  (let ((assetfeed-api-key "k") (cbs nil) (shown nil))
    (cl-letf (((symbol-function 'assetfeed--request) (lambda (_k _t cb) (push cb cbs) nil))
              ((symbol-function 'assetfeed--show) (lambda (&rest _) (setq shown (1+ (or shown 0))))))
      (with-temp-buffer
        (insert "Para one.\n")
        (assetfeed-check (point-min) (point-max))
        (assetfeed-check (point-min) (point-max)))
      (funcall (car cbs) 200 assetfeed-test--ok)
      (funcall (cadr cbs) 200 assetfeed-test--ok)
      (should (= shown 1)))))

(provide 'assetfeed-test)
;;; assetfeed-test.el ends here
