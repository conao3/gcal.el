;;; gcal.el --- Google Calendar Interface            -*- lexical-binding: t; -*-

;; Copyright (C) 2016  AKIYAMA Kouhei

;; Author: AKIYAMA Kouhei <misohena@gmail.com>
;; Version: 0.9.0
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/misohena/gcal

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

;; To use this package, add the following code to your init file.

;;   (require 'gcal)
;;   (setq gcal-client-id "xxxxxxxxx.apps.googleusercontent.com")
;;   (setq gcal-client-secret "xxxx-XxxxXxxXXXxx") ; API-KEY

;; The package provides the following calendar operations:

;;   ;; list my calendars
;;   (gcal-calendar-list-list) ;; First page of calendars

;;   ;; list events
;;   (gcal-events-list
;;    "example@gmail.com" ;;<- calendar-id
;;     `((timeMin . ,(gcal-datetime 2016 5 1))
;;       (timeMax . ,(gcal-datetime 2016 6 1))))

;;   ;; insert event
;;   (gcal-events-insert
;;    "example@gmail.com"
;;    `((start . ,(gcal-gtime 2016 5 27))
;;      (end . ,(gcal-gtime 2016 5 28))
;;     (summary . "My Special Holiday")))

;;   ;; delete event
;;   (gcal-events-delete "example@gmail.com" "xxx{event id}xxx")

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'format-spec)
(require 'url)
(require 'url-util)
(require 'json)
(require 'parse-time)

(defgroup gcal nil
  "Google Calendar Interface.

Reference: https://developers.google.com/calendar/v3/reference"
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/gcal.el"))

(defcustom gcal-client-id ""
  "Google Calendar API client-id.

Like 000000000000-xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.apps.googleusercontent.com"
  :group 'gcal
  :type 'string)

(defcustom gcal-client-secret ""
  "Google Calendar API client-secret.

Like xxxxxxxxxxxxxxxxxxxxxxxx"
  :group 'gcal
  :type 'string)

(defcustom gcal-token-file (locate-user-emacs-file ".gcal-token")
  "Path to access token file."
  :group 'gcal
  :type 'file)

(defcustom gcal-default-time-zone "America/New_York"
  "Default time zone, one of IANA Time Zone Database name."
  :group 'gcal
  :type 'string)

(defconst gcal-auth-url "https://accounts.google.com/o/oauth2/auth")
(defconst gcal-token-url "https://www.googleapis.com/oauth2/v3/token")
(defconst gcal-scope-url "https://www.googleapis.com/auth/calendar")
(defconst gcal-calendar-url "https://www.googleapis.com/calendar/v3")


;;;; HTTP

(defun gcal-http-make-query-string (params)
  "Build a URL query string from the alist PARAMS.
A list value is encoded as repeated occurrences of its key."
  (cl-flet ((concat-args
             (elm)
             (format "%s=%s"
                     (url-hexify-string (format "%s" (car elm)))
                     (url-hexify-string (format "%s" (cdr elm)))))
            (concat-seqs (sequence) (mapconcat 'identity sequence "&")))
    (thread-last params
      (mapcan (lambda (elm)
                (if (atom (cdr elm))
                    (list elm)
                  (mapcar (lambda (e) (cons (car elm) e)) (cdr elm)))))
      (mapcar #'concat-args)
      (concat-seqs))))

(defun gcal-http-make-query-url (url params)
  "Build URL with query PARAMS."
  (concat
   url
   (when params
     (concat "?" (gcal-http-make-query-string params)))))

(define-error 'gcal-http-error "Google Calendar HTTP error")

(defun gcal-http-parse-response-buffer (&optional buf)
  "Parse HTTP response BUF as (CODE STATUS HEADERS BODY)."
  (with-current-buffer (or buf (current-buffer))
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (unless (looking-at "^HTTP/[^ ]+ \\([0-9][0-9][0-9]\\) ?\\([^\r\n]*\\)\r?$")
          (signal 'gcal-http-error '("Invalid HTTP status line")))
        (let ((code (string-to-number (match-string 1)))
              (status (match-string-no-properties 2))
              headers)
          (forward-line)
          (while (and (not (eobp)) (not (looking-at "\r?$")))
            (when (looking-at "^\\([^:\r\n]+\\):[ \t]*\\([^\r\n]*\\)")
              (push (cons (match-string-no-properties 1)
                          (match-string-no-properties 2))
                    headers))
            (forward-line))
          (when (eobp)
            (signal 'gcal-http-error '("Missing HTTP header separator")))
          (forward-line)
          (list code status (nreverse headers)
                (buffer-substring-no-properties (point) (point-max))))))))

(defun gcal-http-response-to-json (response)
  "Convert HTTP RESPONSE to JSON, retaining structured API errors.
Return nil for HTTP 204.  An unsuccessful response without a Google
error object gets a synthetic error object containing its HTTP status."
  (let ((status (nth 0 response))
        (body (let ((body (nth 3 response)))
                (if (multibyte-string-p body)
                    body
                  (decode-coding-string body 'utf-8))))
        (json-array-type 'list)
        (json-object-type 'alist)
        (json-key-type 'symbol))
    (cond
     ((= status 204) nil)
     ((<= 200 status 299)
      (condition-case nil
          (json-read-from-string body)
        (json-error (signal 'gcal-http-error '("Invalid HTTP JSON response")))))
     (t
      (let ((json (ignore-errors (json-read-from-string body))))
        (if (ignore-errors (gcal-get-error-code json))
            json
          (list (cons 'error (list (cons 'code status))))))))))

;;; request wrapper

(defun gcal-http-request (method url &optional params headers req-body)
  "Request URL via METHOD and parse response.

Optional:
  PARAMS alist: URL query
  HEADERS alist: Extra request headers
  REQ-BODY string: Request body"
  (declare (indent 2))
  (let ((url-request-method
         (cond
          ((stringp method) method)
          ((symbolp method)
           (if (keywordp method)
               (upcase (substring (symbol-name method) 1))
             (upcase (symbol-name method))))
          (t
           (error "Unknown type: %s" method))))
        (url-request-extra-headers headers)
        (url-request-data req-body))
    (let ((response (url-retrieve-synchronously
                     (gcal-http-make-query-url url params) t)))
      (unless (buffer-live-p response)
        (signal 'gcal-http-error '("No HTTP response")))
      (unwind-protect
          (gcal-http-parse-response-buffer response)
        (kill-buffer response)))))

(defun gcal-http-request-json (method url &optional params json)
  "Send request via METHOD (with PARAMS and JSON BODY) to URL."
  (declare (indent 2))
  (gcal-http-request method url
    params
    '(("Content-Type" . "application/json"))
    (encode-coding-string (json-encode json) 'utf-8)))

(defun gcal-http-post-www-form (url &optional params)
  "Send POST request (with x-www-form-url-encoded PARAMS) to URL."
  (declare (indent 1))
  (gcal-http-request "POST" url
    nil
    '(("Content-Type" . "application/x-www-form-urlencoded"))
    (gcal-http-make-query-string params)))

;;; request/response wrapper

(defun gcal-retrieve-json-request (method url &optional params headers req-body)
  "Send METHOD to URL and decode the JSON response.
Pass PARAMS, HEADERS and REQ-BODY to `gcal-http-request'."
  (declare (indent 2))
  (gcal-http-response-to-json
   (gcal-http-request method url params headers req-body)))

(defun gcal-retrieve-json-request-json (method url &optional params json)
  "Send METHOD to URL with PARAMS and a JSON body, then decode the response."
  (declare (indent 2))
  (gcal-http-response-to-json
   (gcal-http-request-json method url params json)))

(defun gcal-retrieve-json-post-www-form (url &optional params)
  "Send form-encoded PARAMS to URL by HTTP POST and decode the response."
  (declare (indent 1))
  (gcal-http-response-to-json
   (gcal-http-post-www-form url params)))


;;;; OAuth

(cl-defstruct (gcal-oauth-token
               (:constructor gcal-oauth-token-new)
               (:copier nil))
  access expires refresh url)

(defun gcal-oauth-get (auth-url token-url client-id client-secret scope)
  "Get oauth token, return `gcal-oauth-token'.

Arguments:
  AUTH-URL string: URL to auth
  TOKEN-URL string: URL to token
  CLIENT-ID string: client id
  CLIENT-SECRET string: client secret
  SCOPE string: scope"
  (let ((result (gcal-retrieve-json-post-www-form token-url
                  `(("client_id" . ,client-id)
                    ("client_secret" . ,client-secret)
                    ("redirect_uri" . "urn:ietf:wg:oauth:2.0:oob")
                    ("grant_type" . "authorization_code")
                    ("code" . ,(progn
                                 (browse-url
                                  (gcal-http-make-query-url
                                   auth-url
                                   `(("client_id" . ,client-id)
                                     ("response_type" . "code")
                                     ("redirect_uri" . "urn:ietf:wg:oauth:2.0:oob")
                                     ("scope" . ,scope))))
                                 (read-string "Enter the authentication code your browser displayed: ")))))))
    (let-alist result
      (unless (and (stringp .access_token) (numberp .expires_in))
        (signal 'gcal-http-error (list "OAuth token exchange failed"
                                       (gcal-get-error-code result))))
      (gcal-oauth-token-new
       :access .access_token
       :expires (time-add (current-time) (seconds-to-time .expires_in))
       :refresh .refresh_token
       :url token-url))))

(defun gcal--oauth-token-usable-p (token)
  "Return non-nil if TOKEN has a usable, unexpired access token."
  (and (gcal-oauth-token-p token)
       (stringp (gcal-oauth-token-access token))
       (not (string-empty-p (gcal-oauth-token-access token)))
       (gcal-oauth-token-expires token)
       (ignore-errors
         (time-less-p (current-time) (gcal-oauth-token-expires token)))))

(defun gcal-oauth-refresh (token token-url client-id client-secret)
  "Refresh TOKEN, return `gcal-oauth-token'.

See `gcal-oauth-get' for TOKEN-URL CLIENT-ID CLIENT-SECRET."
  (when (and (gcal-oauth-token-p token)
             (not (gcal--oauth-token-usable-p token))
             (stringp (gcal-oauth-token-refresh token))
             (not (string-empty-p (gcal-oauth-token-refresh token))))
    (let ((result (gcal-retrieve-json-post-www-form token-url
                    `(("client_id" . ,client-id)
                      ("client_secret" . ,client-secret)
                      ("redirect_uri" . "urn:ietf:wg:oauth:2.0:oob")
                      ("grant_type" . "refresh_token")
                      ("refresh_token" . ,(gcal-oauth-token-refresh token))))))
      (let-alist result
        (when (and (stringp .access_token) (numberp .expires_in))
          (setf (gcal-oauth-token-access token) .access_token)
          (setf (gcal-oauth-token-expires token)
                (time-add (current-time) (seconds-to-time .expires_in)))
          (when (stringp .refresh_token)
            (setf (gcal-oauth-token-refresh token) .refresh_token))
          token)))))

(defun gcal-oauth-save-token (file token)
  "Save TOKEN into FILE."
  (with-temp-file file
    (insert (pp-to-string token))))

(defun gcal-oauth-load-token (file)
  "Load token from FILE, return `gcal-oauth-token'."
  (ignore-errors
    (read
     (with-temp-buffer
       (insert-file-contents file)
       (buffer-string)))))

(defun gcal-oauth-token (token auth-url token-url client-id client-secret scope token-file)
  "Get an OAuth token using TOKEN in memory or the cache at TOKEN-FILE.
Use AUTH-URL, TOKEN-URL, CLIENT-ID, CLIENT-SECRET and SCOPE when needed."
  (if (gcal--oauth-token-usable-p token)
      token
    (let ((cached (or (and (gcal-oauth-token-p token) token)
                      (gcal-oauth-load-token token-file))))
      (if (gcal--oauth-token-usable-p cached)
          cached
        (let ((fresh (or (gcal-oauth-refresh cached token-url client-id client-secret)
                         (gcal-oauth-get auth-url token-url client-id client-secret scope))))
          (gcal-oauth-save-token token-file fresh)
          fresh)))))


;;;; Google Calendar OAuth

(defvar gcal-oauth-token nil
  "OAuth token cached in memory for subsequent Calendar requests.")

(defun gcal-access-token ()
  "Get Google Calendar access token."
  (setq gcal-oauth-token
        (gcal-oauth-token gcal-oauth-token
                          gcal-auth-url
                          gcal-token-url
                          gcal-client-id
                          gcal-client-secret
                          gcal-scope-url
                          gcal-token-file))
  (gcal-oauth-token-access gcal-oauth-token))

(defun gcal-access-token-params ()
  "Get Google Calendar access token param."
  `(("access_token" . ,(gcal-access-token))))


;;;; API URL Builder

(defun gcal-calendar-api-backend (method resource &rest args)
  "Get Google Calendar API method and URL.

Arguments:
  METHOD symbol: (:get :delete ...)
  RESOURCE symbol: (:acl :calendar-list :calendars :channels
                    :colors :events :freebusy :settings)
  ARGS (string): Arguments

Return:
  (METHOD URL)

See https://developers.google.com/calendar/v3/reference"
  (pcase-let
      ((`(,method ,url)
        (cl-case resource
          (:acl
           (cl-case method
             (:delete
              '(:delete "/calendars/%a/acl/%b"))
             (:get
              '(:get "/calendars/%a/acl/%b"))
             (:insert
              '(:post "/calendars/%a/acl"))
             (:list
              '(:get "/calendars/%a/acl"))
             (:patch
              '(:patch "/calendars/%a/acl/%b"))
             (:update
              '(:put "/calendars/%a/acl/%b"))
             (:watch
              '(:post  "/calendars/%a/acl/watch"))))

          (:calendar-list
           (cl-case method
             (:delete
              '(:delete "/users/me/calendarList/%a"))
             (:get
              '(:get "/users/me/calendarList/%a"))
             (:insert
              '(:post "/users/me/calendarList"))
             (:list
              '(:get "/users/me/calendarList"))
             (:patch
              '(:patch "/users/me/calendarList/%a"))
             (:update
              '(:update "/users/me/calendarList/%a"))
             (:watch
              '(:post "/users/me/calendarList/watch"))))

          (:calendars
           (cl-case method
             (:clear
              '(:post "/calendars/%a/clear"))
             (:delete
              '(:delete "/calendars/%a"))
             (:get
              '(:get "/calendars/%a"))
             (:insert
              '(:post "/calendars"))
             (:patch
              '(:patch "/calendars/%a"))
             (:update
              '(:put "/calendars/%a"))))

          (:channels
           (cl-case method
             (:stop
              '(:post "/channels/stop"))))

          (:colors
           (cl-case method
             (:get
              '(:get "/colors"))))

          (:events
           (cl-case method
             (:delete
              '(:delete "/calendars/%a/events/%b"))
             (:get
              '(:get "/calendars/%a/events/%b"))
             (:import
              '(:post "/calendars/%a/events/import"))
             (:insert
              '(:post "/calendars/%a/events"))
             (:instances
              '(:get "/calendars/%a/events/%b/instances"))
             (:list
              '(:get "/calendars/%a/events"))
             (:move
              '(:post "/calendars/%a/events/%b/move"))
             (:patch
              '(:patch "/calendars/%a/events/%b"))
             (:quick-add
              '(:post "/calendars/%a/events/quickAdd"))
             (:update
              '(:put "/calendars/%a/events/%b"))
             (:watch
              '(:post "/calendars/%a/events/watch"))))

          (:freebusy
           (cl-case method
             (:query
              '(:post "/freeBusy"))))

          (:settings
           (cl-case method
             (:get
              '(:get "/users/me/settings/%a"))
             (:list
              '(:get "/users/me/settings"))
             (:watch
              '(:post "/users/me/settings/watch")))))))
    (unless url
      (error "Unsupported Google Calendar method or resource"))
    (list
     method
     (concat gcal-calendar-url
             (format-spec
              url
              (cl-loop for field in '(?a ?b ?c ?d ?e)
                       for arg in args
                       collect
                       (cons field
                             (if (and (stringp arg) (not (string-empty-p arg)))
                                 (url-hexify-string arg)
                               (error "Calendar resource ID must be a nonempty string")))))))))

;;;; API Wrapper

(defun gcal--calendar-request (method resource ids &optional params data)
  "Call METHOD on RESOURCE with path IDS, query PARAMS, and JSON DATA."
  (pcase-let* ((`(,http-method ,url)
                (apply #'gcal-calendar-api-backend method resource ids))
               (headers (list (cons "Authorization"
                                    (concat "Bearer " (gcal-access-token))))))
    (gcal-retrieve-json-request http-method url params
      (if data (cons '("Content-Type" . "application/json") headers) headers)
      (when data (encode-coding-string (json-encode data) 'utf-8)))))

(defun gcal-calendar-list-list ()
  "Return the first page of calendars."
  (gcal--calendar-request :list :calendar-list nil))

(defun gcal-events-list (calendar-id &optional params)
  "Return one page of events on CALENDAR-ID filtered by PARAMS."
  (gcal--calendar-request :list :events (list calendar-id) params))

(defun gcal-events-get (calendar-id event-id &optional params)
  "Return EVENT-ID on CALENDAR-ID, with query PARAMS."
  (gcal--calendar-request :get :events (list calendar-id event-id) params))

(defun gcal-events-quick-add (calendar-id text &optional params)
  "Create an event on CALENDAR-ID from TEXT, with query PARAMS."
  (gcal--calendar-request :quick-add :events (list calendar-id)
                          (append params (list (cons 'text text)))))

(defun gcal-events-insert (calendar-id event-data &optional params)
  "Create EVENT-DATA on CALENDAR-ID, with query PARAMS."
  (gcal--calendar-request :insert :events (list calendar-id) params event-data))

(defun gcal-events-patch (calendar-id event-id event-data &optional params)
  "Patch EVENT-ID on CALENDAR-ID with EVENT-DATA and query PARAMS."
  (gcal--calendar-request :patch :events (list calendar-id event-id)
                          params event-data))

(defun gcal-events-update (calendar-id event-id event-data &optional params)
  "Replace EVENT-ID on CALENDAR-ID with EVENT-DATA and query PARAMS."
  (gcal--calendar-request :update :events (list calendar-id event-id)
                          params event-data))

(defun gcal-events-delete (calendar-id event-id &optional params)
  "Delete EVENT-ID from CALENDAR-ID, with query PARAMS."
  (gcal--calendar-request :delete :events (list calendar-id event-id) params))

(defun gcal--collect-pages (fetch params)
  "Call FETCH with PARAMS and collect items through the final page."
  (let* ((page-param (or (assq 'pageToken params) (assoc "pageToken" params)))
         (base-params (cl-remove-if
                       (lambda (param) (member (car param) '(pageToken "pageToken")))
                       params))
         (seen (make-hash-table :test #'equal))
         (query params)
         page token items done)
    (when (cdr page-param)
      (puthash (cdr page-param) t seen))
    (while (not done)
      (setq page (funcall fetch query))
      (cond
       ((not (and (consp page) (cl-every #'consp page)))
        (signal 'gcal-http-error '("Invalid calendar list response")))
       ((gcal-failed-p page)
        (setq done t))
       (t
        (let ((page-items (alist-get 'items page)))
          (unless (and (listp page-items) (cl-every #'consp page-items))
            (signal 'gcal-http-error '("Invalid calendar list items")))
          (dolist (item page-items)
            (push item items)))
        (setq token (alist-get 'nextPageToken page))
        (cond
         ((null token)
          (setq page (cons (cons 'items (nreverse items))
                           (assq-delete-all 'items page))
                done t))
         ((not (and (stringp token) (not (string-empty-p token))))
          (signal 'gcal-http-error '("Invalid calendar page token")))
         ((gethash token seen)
          (signal 'gcal-http-error '("Repeated calendar page token")))
         (t
          (puthash token t seen)
          (setq query (cons (cons 'pageToken token) base-params)))))))
    page))

(defun gcal-calendar-list-list-all (&optional params)
  "Return all calendar items for query PARAMS in API page order.
Return an API error object instead of a partial list if a page fails.
Other fields in the result are from the final page."
  (gcal--collect-pages
   (lambda (query) (gcal--calendar-request :list :calendar-list nil query))
   params))

(defun gcal-events-list-all (calendar-id &optional params)
  "Return all event items on CALENDAR-ID for query PARAMS in page order.
Return other fields, including any nextSyncToken, from the final page.
If any page returns an API error object, return that error instead."
  (gcal--collect-pages (lambda (query) (gcal-events-list calendar-id query))
                       params))

;;;; Time Utilities

;; time = Emacs Internal Time
;;   (ex: (encode-time 0 0 0 31 4 2016) )
;; gtime = Google Calendar Time
;;   (ex: ('date . "2016-05-27") ('dateTime . "2016-05-27T12:34:00+09:00"))
;; datetime = RFC3339
;;   (ex: 2016-05-01T12:34:00+09:00)

(defun gcal-default-time-zone ()
  "Return the time-zone name configured in `gcal-default-time-zone'."
  gcal-default-time-zone)

(defun gcal-time-zone-suffix (&optional time)
  "Return the local UTC offset at TIME as an RFC 3339 suffix."
  (let ((tz (format-time-string "%z" time)))
    (concat (substring tz 0 3) ":" (substring tz 3))))

(defun gcal-time-format (time date-only)
  "Format TIME in the local time zone.
When DATE-ONLY is non-nil, omit the time and UTC offset."
  (if date-only (format-time-string "%Y-%m-%d" time)
    (concat
     (format-time-string "%Y-%m-%dT%H:%M:%S" time)
     (gcal-time-zone-suffix time))))

(defun gcal-time-from-ymdhm (y m d hh mm)
  "Encode local year Y, month M and day D with hour HH and minute MM.
Absent hour and minute values default to zero."
  (encode-time 0 (or mm 0) (or hh 0) d m y))

(defun gcal-time-to-gtime (time date-only)
  "Convert TIME to a Google Calendar event-time alist.
When DATE-ONLY is non-nil, use a date instead of a date and time."
  (append
   (list
    (cons
     (if date-only 'date 'dateTime)
     (gcal-time-format time date-only))
    (cons
     (if date-only 'dateTime 'date)
     nil))
   (when-let* ((name (gcal-default-time-zone)))
     (list (cons 'timeZone name)))))

(defun gcal-gtime (y m d &optional hh mm)
  "Make a Google Calendar event time for year Y, month M and day D.
When HH is non-nil, include the local hour HH and minute MM."
  (gcal-time-to-gtime (gcal-time-from-ymdhm y m d hh mm) (not hh)))

(defun gcal-datetime (y m d &optional hh mm)
  "Format a local date and time for year Y, month M and day D.
The optional hour HH and minute MM default to zero."
  (gcal-time-format (gcal-time-from-ymdhm y m d hh mm) nil))

;; google => emacs

;; (parse-iso8601-time-string "2014-12-13T10:00:00+09:00")
;; (parse-iso8601-time-string "2015-03-06T15:42:32.354Z")

(defun gcal-gtime-date-str (gtime)
  "Return the date string from GTIME, or nil."
  (alist-get 'date gtime))

(defun gcal-gtime-date-time-str (gtime)
  "Return the date and time string from GTIME, or nil."
  (alist-get 'dateTime gtime))

(defun gcal-time-from-gtime (gtime)
  "Decode the Google Calendar event time GTIME as an Emacs time value.
A date alone denotes midnight in the local time zone."
  (let ((date (gcal-gtime-date-str gtime)))
    (if (stringp date)
        (let ((d (parse-time-string date)))
          (encode-time 0 0 0 (nth 3 d)(nth 4 d)(nth 5 d)))
      (let ((datetime (gcal-gtime-date-time-str gtime)))
        (when (stringp datetime)
          (parse-iso8601-time-string datetime))))))


;;;; utilities

(defun gcal-get-error-code (response-json)
  "Return the error code in RESPONSE-JSON, or nil if absent."
  (when (listp response-json)
    (let-alist response-json .error.code)))

(defun gcal-succeeded-p (response-json)
  "Return non-nil if RESPONSE-JSON has no error code."
  (not (gcal-get-error-code response-json)))

(defun gcal-failed-p (response-json)
  "Return non-nil if an error code is present in RESPONSE-JSON."
  (not (not (gcal-get-error-code response-json))))

(provide 'gcal)
;;; gcal.el ends here
