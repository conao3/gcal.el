;;; gcal-tests.el --- Test for gcal                  -*- lexical-binding: t; -*-

;; Copyright (C) 2016  AKIYAMA Kouhei

;; Author: AKIYAMA Kouhei <misohena@gmail.com>
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/gcal.el

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test for gcal.

;;; Code:

(require 'ert)
(require 'gcal-org)

(ert-deftest gcal-test-query-string ()
  (should (equal (gcal-http-make-query-string '(("a" . "b") ("c" . "d")))
                 "a=b&c=d"))
  (should (equal (gcal-http-make-query-string '((a . "b") (c . "d")))
                 "a=b&c=d"))
  (should (equal (gcal-http-make-query-string '((a . "b") (c "d" "e")))
                 "a=b&c=d&c=e"))
  (should (equal (gcal-http-make-query-string nil) ""))
  (should (equal (gcal-http-make-query-url "https://example.invalid" nil)
                 "https://example.invalid"))
  (should (equal (gcal-http-make-query-url "https://example.invalid"
                                        '((q . "a & b")))
                 "https://example.invalid?q=a%20%26%20b")))

(ert-deftest gcal-test-time-helpers ()
  (should (equal (gcal-gtime-date-str '((date . "2025-05-28"))) "2025-05-28"))
  (should-not (gcal-gtime-date-str '((dateTime . "2025-05-28T11:00:00Z"))))
  (should (equal (gcal-gtime-date-time-str '((dateTime . "2025-05-28T11:00:00Z")))
                 "2025-05-28T11:00:00Z"))
  (should-not (gcal-gtime-date-time-str '((date . "2025-05-28"))))
  (let ((process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (set-time-zone-rule "EST5EDT,M3.2.0,M11.1.0")
          (should (equal (gcal-datetime 2025 1 15 12) "2025-01-15T12:00:00-05:00"))
          (should (equal (gcal-datetime 2025 7 15 12) "2025-07-15T12:00:00-04:00"))
          (should (equal (alist-get 'date (gcal-gtime 2025 7 15)) "2025-07-15"))
          (should (equal (gcal-ts-end-inclusive '(2025 3 7 nil nil)
                                                '(2025 3 10 nil nil))
                         '(2025 3 9 nil nil))))
      (set-time-zone-rule nil))))

(ert-deftest gcal-test-error-helpers ()
  (let ((err '((error (code . 404)))))
    (should (= (gcal-get-error-code err) 404))
    (should (gcal-failed-p err))
    (should-not (gcal-succeeded-p err))
    (should (gcal-succeeded-p '((items . []))))
    (should-not (gcal-failed-p nil))))

(defun gcal-test--http-buffer (status body &optional lf-only)
  "Return a synthetic HTTP response buffer for STATUS and BODY.
Use LF line endings when LF-ONLY is non-nil."
  (let ((buffer (generate-new-buffer " *gcal test response*"))
        (eol (if lf-only "\n" "\r\n")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (insert "HTTP/1.1 " status eol "Content-type:application/json" eol eol
              (encode-coding-string body 'utf-8)))
    buffer))

(ert-deftest gcal-test-http-response-format ()
  (dolist (lf-only '(nil t))
    (let ((buffer (gcal-test--http-buffer "200 OK" "{\"summary\":\"Café\"}" lf-only)))
      (unwind-protect
          (let ((response (gcal-http-parse-response-buffer buffer)))
            (should (equal (cl-subseq response 0 3)
                           '(200 "OK" (("Content-type" . "application/json")))))
            (should (equal (gcal-http-response-to-json response)
                           '((summary . "Café")))))
        (kill-buffer buffer))))
  (with-temp-buffer
    (insert "not an HTTP response\n")
    (should-error (gcal-http-parse-response-buffer) :type 'gcal-http-error))
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\nHeader: missing separator")
    (should-error (gcal-http-parse-response-buffer) :type 'gcal-http-error))
  (should-not (gcal-http-response-to-json '(204 "No Content" nil "")))
  (should (equal (gcal-http-response-to-json
                  '(404 "Not Found" nil "{\"error\":{\"code\":404,\"message\":\"Missing\"}}"))
                 '((error (code . 404) (message . "Missing")))))
  (should (= (gcal-get-error-code
              (gcal-http-response-to-json '(503 "Unavailable" nil "<html>")))
             503)))

(defmacro gcal-test--with-http (retriever &rest body)
  "Run BODY with a fake access token and RETRIEVER as the HTTP transport."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'gcal-access-token) (lambda () "test-token"))
             ((symbol-function 'url-retrieve-synchronously) ,retriever))
     ,@body))

(ert-deftest gcal-test-calendar-and-event-requests ()
  (let ((path "https://www.googleapis.com/calendar/v3")
        (calendar "x@example.invalid")
        (event "test/part?#%")
        (payload '((summary . "Café")))
        requests response)
    (gcal-test--with-http
        (lambda (url &rest _)
          (push (list url-request-method url url-request-extra-headers url-request-data)
                requests)
          (setq response (if (equal url-request-method "DELETE")
                             (gcal-test--http-buffer "204 No Content" "")
                           (gcal-test--http-buffer "200 OK" "{\"kind\":\"test\"}"))))
      (should (equal (gcal-calendar-list-list) '((kind . "test"))))
      (should (equal (gcal-events-list calendar '((q . "a & b"))) '((kind . "test"))))
      (gcal-events-get calendar event)
      (gcal-events-quick-add calendar "Lunch at noon")
      (gcal-events-insert calendar payload)
      (gcal-events-patch calendar event payload)
      (gcal-events-update calendar event payload)
      (should-not (gcal-events-delete calendar event))
      (should-not (buffer-live-p response)))
    (setq requests (nreverse requests))
    (should (equal (mapcar #'car requests)
                   '("GET" "GET" "GET" "POST" "POST" "PATCH" "PUT" "DELETE")))
    (should (equal (mapcar #'cadr requests)
                   (mapcar (lambda (suffix) (concat path suffix))
                           '("/users/me/calendarList"
                             "/calendars/x%40example.invalid/events?q=a%20%26%20b"
                             "/calendars/x%40example.invalid/events/test%2Fpart%3F%23%25"
                             "/calendars/x%40example.invalid/events/quickAdd?text=Lunch%20at%20noon"
                             "/calendars/x%40example.invalid/events"
                             "/calendars/x%40example.invalid/events/test%2Fpart%3F%23%25"
                             "/calendars/x%40example.invalid/events/test%2Fpart%3F%23%25"
                             "/calendars/x%40example.invalid/events/test%2Fpart%3F%23%25"))))
    (dolist (request requests)
      (should (equal (cdr (assoc "Authorization" (nth 2 request))) "Bearer test-token"))
      (if (nth 3 request)
          (progn
            (should (equal (cdr (assoc "Content-Type" (nth 2 request))) "application/json"))
            (should (equal (json-read-from-string (decode-coding-string (nth 3 request) 'utf-8))
                           payload)))
        (should-not (assoc "Content-Type" (nth 2 request)))))))

(ert-deftest gcal-test-calendar-transport-failures ()
  (let (response)
    (gcal-test--with-http (lambda (&rest _) nil)
      (should-error (gcal-events-get "primary" "test") :type 'gcal-http-error))
    (gcal-test--with-http
        (lambda (&rest _)
          (setq response (generate-new-buffer " *gcal broken response*")))
      (should-error (gcal-events-get "primary" "test") :type 'gcal-http-error)
      (should-not (buffer-live-p response)))
    (gcal-test--with-http
        (lambda (&rest _)
          (setq response (gcal-test--http-buffer "200 OK" "not JSON")))
      (should-error (gcal-events-get "primary" "test") :type 'gcal-http-error)
      (should-not (buffer-live-p response)))
    (gcal-test--with-http (lambda (&rest _) (ert-fail "Unexpected request"))
      (should-error (gcal-events-get "primary" "")))))

(ert-deftest gcal-test-all-events-pagination ()
  (let ((params '(("pageToken" . "resume") (q . "has spaces") (maxResults . 1)))
        (fixtures '("{\"items\":[{\"id\":\"one\"}],\"nextPageToken\":\"a&b\"}"
                    "{\"items\":[],\"nextPageToken\":\"last\"}"
                    "{\"items\":[{\"id\":\"two\"}],\"nextSyncToken\":\"finished\"}"))
        urls)
    (gcal-test--with-http
        (lambda (url &rest _)
          (push url urls)
          (gcal-test--http-buffer "200 OK" (pop fixtures)))
      (let ((response (gcal-events-list-all "primary" params)))
        (should (equal (mapcar (lambda (item) (alist-get 'id item))
                               (alist-get 'items response))
                       '("one" "two")))
        (should (equal (alist-get 'nextSyncToken response) "finished"))
        (should-not (alist-get 'nextPageToken response))))
    (should-not fixtures)
    (should (equal params '(("pageToken" . "resume") (q . "has spaces") (maxResults . 1))))
    (should (equal (mapcar (lambda (url) (cadr (split-string url "[?]")))
                           (nreverse urls))
                   '("pageToken=resume&q=has%20spaces&maxResults=1"
                     "pageToken=a%26b&q=has%20spaces&maxResults=1"
                     "pageToken=last&q=has%20spaces&maxResults=1")))))

(ert-deftest gcal-test-all-calendars-and-single-page-compatibility ()
  (let ((fixtures '("{\"items\":[{\"id\":\"one\"}],\"nextPageToken\":\"last\"}"
                    "{\"items\":[{\"id\":\"one\"}],\"nextPageToken\":\"last\"}"
                    "{\"items\":[{\"id\":\"two\"}]}"))
        urls)
    (gcal-test--with-http
        (lambda (url &rest _)
          (push url urls)
          (gcal-test--http-buffer "200 OK" (pop fixtures)))
      (should (equal (alist-get 'nextPageToken (gcal-calendar-list-list)) "last"))
      (should (= (length urls) 1))
      (should (equal (alist-get 'items (gcal-calendar-list-list-all '((minAccessRole . "owner"))))
                     '(((id . "one")) ((id . "two"))))))
    (should-not fixtures)
    (should (string-suffix-p "?pageToken=last&minAccessRole=owner" (car urls)))))

(ert-deftest gcal-test-pagination-rejects-invalid-and-repeated-tokens ()
  (dolist (body '("{\"nextPageToken\":\"again\"}"
                  "{\"nextPageToken\":42}"
                  "{\"items\":\"not a list\"}"
                  "{}"))
    (let ((requests 0))
      (gcal-test--with-http
          (lambda (&rest _)
            (cl-incf requests)
            (gcal-test--http-buffer "200 OK" body))
        (should-error (gcal-events-list-all "primary" '((pageToken . "again")))
                      :type 'gcal-http-error))
      (should (= requests 1)))))

(ert-deftest gcal-test-oauth-reuses-and-refreshes-cached-token ()
  (let ((cached (gcal-oauth-token-new :access "old-test-token"
                                      :expires (seconds-to-time 0)
                                      :refresh "test-refresh-token"))
        (reads 0) (requests 0) (saves 0))
    (cl-letf (((symbol-function 'gcal-oauth-load-token)
               (lambda (_) (cl-incf reads) cached))
              ((symbol-function 'gcal-oauth-save-token)
               (lambda (_ token) (cl-incf saves) (should (eq token cached))))
              ((symbol-function 'gcal-oauth-get)
               (lambda (&rest _) (ert-fail "Unexpected sign-in")))
              ((symbol-function 'gcal-retrieve-json-post-www-form)
               (lambda (url params)
                 (cl-incf requests)
                 (should (equal url "https://example.invalid/token"))
                 (should (equal (cdr (assoc "grant_type" params)) "refresh_token"))
                 (should (equal (cdr (assoc "refresh_token" params)) "test-refresh-token"))
                 '((access_token . "new-test-token") (expires_in . 3600)
                   (refresh_token . "new-test-refresh-token")))))
      (let ((gcal-token-file "not-read-or-written")
            (gcal-token-url "https://example.invalid/token")
            (gcal-oauth-token nil))
        (should (equal (gcal-access-token) "new-test-token"))
        (should (equal (gcal-access-token) "new-test-token"))
        (should (equal (gcal-oauth-token-refresh cached) "new-test-refresh-token"))))
    (should (= reads requests saves 1))))

(ert-deftest gcal-test-oauth-reads-refresh-token-field ()
  (cl-letf (((symbol-function 'browse-url) (lambda (&rest _) nil))
            ((symbol-function 'read-string) (lambda (&rest _) "test-code"))
            ((symbol-function 'gcal-retrieve-json-post-www-form)
             (lambda (&rest _)
               '((access_token . "test-token") (expires_in . 3600)
                 (refresh_token . "test-refresh-token")))))
    (let ((token (gcal-oauth-get "https://example.invalid/auth"
                                 "https://example.invalid/token"
                                 "test-client" "test-secret" "test-scope")))
      (should (equal (gcal-oauth-token-refresh token) "test-refresh-token")))))

(ert-deftest gcal-test-org-pull-failure-does-not-touch-cache ()
  (let ((fixtures '(("200 OK" . "{\"items\":[{\"id\":\"first\"}],\"nextPageToken\":\"next\"}")
                    ("503 Unavailable" . "offline"))))
    (gcal-test--with-http
        (lambda (&rest _) (let ((fixture (pop fixtures)))
                            (gcal-test--http-buffer (car fixture) (cdr fixture))))
      (cl-letf (((symbol-function 'gcal-oevents-load)
                 (lambda (&rest _) (ert-fail "Cache was read")))
                ((symbol-function 'gcal-oevents-save)
                 (lambda (&rest _) (ert-fail "Cache was written")))
                ((symbol-function 'gcal-oevents-diff)
                 (lambda (&rest _) (ert-fail "A partial result reached merge"))))
        (let ((result
               (should-error (gcal-org-pull-to-file "primary" "never.org" "Test" "never.cache")
                             :type 'gcal-http-error)))
          (should (equal result '(gcal-http-error "Calendar event listing failed" 503))))
        (dolist (params '(((pageToken . "next")) (("syncToken" . "delta"))
                          ((fields . "summary"))))
          (should-error (gcal-org-pull-to-file "primary" "never.org" "Test" "never.cache"
                                              params)
                        :type 'user-error))))
    (should-not fixtures)))

(ert-deftest gcal-test-org-pull-converts-pages ()
  (let ((fixtures '("{\"items\":[{\"id\":\"one\",\"summary\":\"First\",\"start\":{\"date\":\"2025-03-07\"},\"end\":{\"date\":\"2025-03-10\"}}],\"nextPageToken\":\"page2\"}"
                    "{\"items\":[{\"id\":\"ignored\",\"status\":\"cancelled\"},{\"id\":\"two\",\"start\":{\"date\":\"2025-04-01\"},\"end\":{\"date\":\"2025-04-02\"}}]}")))
    (gcal-test--with-http
        (lambda (&rest _) (gcal-test--http-buffer "200 OK" (pop fixtures)))
      (let ((events (gcal-org-pull-oevents "primary")))
        (should (equal (mapcar #'gcal-oevent-id events) '("one" "two")))
        (should (equal (mapcar #'gcal-oevent-summary events) '("First" "")))
        (should (equal (gcal-oevent-ts-end (car events)) '(2025 3 9 nil nil)))))))

(ert-deftest gcal-test-org-buffer-to-calendar ()
  (let ((org-id-track-globally nil)
        (requests 0))
    (with-temp-buffer
      (org-mode)
      (insert "Outside any heading <2025-06-01 Sun>\n"
              "* Synthetic meeting\n"
              "SCHEDULED: <2025-06-01 Sun 10:00-11:00 +1w>\n"
              ":PROPERTIES:\n:ID: 00112233-4455-6677-8899-aabbccddeeff\n:END:\n"
              "Another date <2025-06-02 Mon>\n")
      (let* ((events (gcal-org-parse-buffer))
             (first (car events)))
        (should (equal (mapcar #'gcal-oevent-ord events) '(0 1)))
        (should (equal (gcal-oevent-id first) "00112233-4455-6677-8899-aabbccddeeff"))
        (should (equal (gcal-uuid-from-base32hex (gcal-oevent-gevent-id first))
                       (gcal-oevent-id first)))
        (should (equal (gcal-oevent-ts-start first) '(2025 6 1 10 0)))
        (should (equal (gcal-oevent-ts-end first) '(2025 6 1 11 0)))
        (should (equal (gcal-oevent-recurrence first) ["RRULE:FREQ=WEEKLY;INTERVAL=1"]))
        (goto-char (point-min))
        (re-search-forward "^\\* ")
        (should (equal (gcal-org-get-schedule-ts-range)
                       '((2025 6 1 10 0) (2025 6 1 11 0)
                         ["RRULE:FREQ=WEEKLY;INTERVAL=1"])))
        (gcal-test--with-http
            (lambda (url &rest _)
              (cl-incf requests)
              (should (equal url-request-method "POST"))
              (should (string-suffix-p "/calendars/primary/events" url))
              (should (equal (alist-get 'summary (json-read-from-string url-request-data))
                             "Synthetic meeting"))
              (gcal-test--http-buffer "200 OK" "{}"))
          (should (equal (gcal-org-push-oevents "primary" events nil) events))
          (should (equal (gcal-org-push-oevents "primary" (copy-tree events) events)
                         events))
          (should (= (length events) 2))
          (should (= requests 2)))))))

(ert-deftest gcal-test-org-inserts-id-without-skipping-timestamps ()
  (let ((org-id-track-globally nil)
        (id "00112233-4455-6677-8899-aabbccddeeff"))
    (with-temp-buffer
      (org-mode)
      (setq buffer-file-name "gcal-synthetic-unwritten.org")
      (insert "* No existing ID\nSCHEDULED: <2025-06-01 Sun>\n"
              "Another date <2025-06-02 Mon>\n")
      (cl-letf (((symbol-function 'org-id-new)
                 (lambda (&rest _) id))
                ((symbol-function 'org-id-add-location)
                 (lambda (&rest _) nil)))
        (let ((events (gcal-org-parse-buffer)))
          (should (equal (mapcar #'gcal-oevent-id events) (list id id)))
          (should (equal (mapcar #'gcal-oevent-ord events) '(0 1)))
          (goto-char (point-min))
          (should (equal (org-entry-get (point) "ID") id)))))))

(provide 'gcal-tests)
;;; gcal-tests.el ends here
