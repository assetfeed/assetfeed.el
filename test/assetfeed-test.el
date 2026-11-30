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

(provide 'assetfeed-test)
;;; assetfeed-test.el ends here
