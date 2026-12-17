;;; gcal-org.el --- Org mode to Google Calendar      -*- lexical-binding: t; -*-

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

;;   (require 'gcal-org)
;;   (gcal-org-push-file "example@gmail.com" "~/my-schedule.org")

;;; Code:

(require 'gcal)
(require 'org-id)
(require 'org-element)

;; gcal-id

(defvar gcal-base32hex-table "0123456789ABCDEFGHIJKLMNOPQRSTUV"
  "Characters used for the base32hex alphabet.")

(defun gcal-base32hex-p (string)
  "Return non-nil if all characters in STRING are in the base32hex alphabet."
  (and
   (stringp string)
   (not
    (cl-find-if-not (lambda (c) (cl-position c gcal-base32hex-table)) (upcase string)))))

(defun gcal-base32hex-decode (string)
  "Decode base32hex STRING to a string of byte values."
  (let* ((nums (mapcar
                (lambda (c) (cl-position c gcal-base32hex-table))
                (upcase string)))
         (nums-len (length nums))
         (i 0)
         (last-byte 0)
         (result nil))
    (while (< i nums-len)
      (let* ((num (elt nums i))
             (dstbit (% (* i 5) 8)))

        (setq last-byte (logior last-byte (ash num (- 3 dstbit))))

        (when (>= dstbit 3)
          (push last-byte result)
          (setq last-byte (logand (ash num (- (+ 8 3) dstbit)) 255))))

      (setq i (1+ i)))

    (if (> (% nums-len 8) 0)
        (push last-byte result))

    (concat (nreverse result))))

(defun gcal-base32hex-encode (string)
  "Encode STRING of byte values as base32hex."
  (let* ((string-len (length string))
         (i 0)
         (last-byte 0)
         (result nil))
    (while (< i string-len)
      (let* ((char (elt string i))
             (dstbit (% (* i 8) 5))
             (left (logior (ash char (- -3 dstbit)) last-byte))
             (center (logand (ash char (- 2 dstbit)) 31))
             (right (logand (ash char (- 7 dstbit)) 31)))
        (push left result)
        (if (< dstbit 2)
            (setq last-byte center)
          (setq last-byte right)
          (push center result)))
      (setq i (1+ i)))

    (if (> (% string-len 5) 0)
        (push last-byte result))

    (concat
     (mapcar
      (lambda (n) (elt gcal-base32hex-table n))
      (nreverse result)))))

(defun gcal-hexstr-to-bytes (str)
  "Decode the hexadecimal pairs in STR to a string of byte values."
  (concat
   (cl-loop for (a b) on (mapcar (lambda (c) (string-to-number (string c) 16)) str)
         by #'cddr
         collect (+ (ash a 4) b))))

(defun gcal-hexstr-from-bytes (bytes)
  "Encode BYTES as a lowercase hexadecimal string."
  (mapconcat (lambda (c) (format "%02x" c)) bytes ""))

(defun gcal-uuid-to-bytes (uuid)
  "Convert UUID to a string of byte values in textual order."
  ;;;@todo swap endian?
  (mapconcat
   (lambda (str) (gcal-hexstr-to-bytes str))
   (split-string uuid "-")
   ""))

(defun gcal-uuid-from-bytes (bytes)
  "Format BYTES as a hyphenated UUID in textual order."
  ;;;@todo swap endian?
  (let ((str (gcal-hexstr-from-bytes bytes)))
    (concat
     (substring str 0 8) "-"
     (substring str 8 12) "-"
     (substring str 12 16) "-"
     (substring str 16 20) "-"
     (substring str 20 32))))

(defun gcal-uuid-from-base32hex (base32hex)
  "Decode BASE32HEX as a UUID string."
  (gcal-uuid-from-bytes (gcal-base32hex-decode base32hex)))

(defun gcal-uuid-to-base32hex (uuid)
  "Convert UUID to base32hex."
  (gcal-base32hex-encode (gcal-uuid-to-bytes uuid)))

(defun gcal-uuid-p (uuid)
  "Return non-nil if UUID is a hyphenated hexadecimal UUID string."
  (and
   (stringp uuid)
   (let ((compos (split-string uuid "-")))
     (and (= (length compos) 5)
          (= (length (nth 0 compos)) 8)
          (= (length (nth 1 compos)) 4)
          (= (length (nth 2 compos)) 4)
          (= (length (nth 3 compos)) 4)
          (= (length (nth 4 compos)) 12)
          (null (cl-find-if-not (lambda (c)
                                  (or (and (>= c ?0) (<= c ?9))
                                      (and (>= c ?a) (<= c ?f))
                                      (and (>= c ?A) (<= c ?F))
                                      (= c ?-)))
                                uuid))))))


;; gcal-oevent object

(defun make-gcal-oevent (&rest args)
  "Make an Org event from the alternating property and value ARGS.
Omit nil values for the optional recurrence and location properties."
  (let (result)
    ;; optionalでnilなプロパティを削除する。
    ;; 変化判定に影響を及ぼさないようにするため。
    (while args
      (setq result (gcal-oevent-set-property result (car args) (cadr args)))
      (setq args (cddr args)))
    result))
(defun gcal-oevent-id (oevent)
  "Return the identifier of OEVENT."
  (plist-get oevent :id))
(defun gcal-oevent-ord (oevent)
  "Return the timestamp ordinal of OEVENT."
  (plist-get oevent :ord))
(defun gcal-oevent-summary (oevent)
  "Return the summary of OEVENT."
  (plist-get oevent :summary))
(defun gcal-oevent-ts-prefix (oevent)
  "Return the timestamp prefix of OEVENT."
  (plist-get oevent :ts-prefix))
(defun gcal-oevent-ts-start (oevent)
  "Return the start timestamp of OEVENT."
  (plist-get oevent :ts-start))
(defun gcal-oevent-ts-end (oevent)
  "Return the end timestamp of OEVENT."
  (plist-get oevent :ts-end))
(defun gcal-oevent-recurrence (oevent)
  "Return the recurrence rules of OEVENT."
  (plist-get oevent :recurrence))
(defun gcal-oevent-location (oevent)
  "Return the location of OEVENT."
  (plist-get oevent :location))
(defun gcal-oevent-summary-prefix (oevent)
  "Return the summary prefix of OEVENT."
  (plist-get oevent :summary-prefix))

(defun gcal-oevent-set-property (oevent prop value)
  "Return OEVENT with PROP set to VALUE.
Remove optional properties when their value is nil."
  (let ((opt-props '(:recurrence
                     :location)))
    (if (and (null value) (memq prop opt-props))
        (org-plist-delete oevent prop)
      (plist-put oevent prop value))))

(defcustom gcal-org-allowed-timestamp-prefix '(nil "SCHEDULED" "DEADLINE")
  "Timestamp prefixes treated as events by the Org parser.
Timestamps with other prefixes are ignored.  A nil entry means a bare
timestamp with no prefix."
  :group 'gcal
  :type '(repeat (choice (const "SCHEDULED") (const "DEADLINE") (const nil))))

(defcustom gcal-org-include-parents-header-maximum 0
  "Maximum number of parent headings included in an event summary.
Use zero for no parents and t for all parents."
  :group 'gcal
  :type '(choice integer (const t)))

(defcustom gcal-org-header-separator "/"
  "Separator between parent headings in event summaries.
Used when `gcal-org-include-parents-header-maximum' is nonzero."
  :group 'gcal
  :type 'string)

(defcustom gcal-org-summary-prefix-ts-prefix-alist
  '(("SCHEDULED" . "")
    ("DEADLINE" . "DL:")
    (nil . ""))
  "Mapping from Org timestamp prefixes to event summary prefixes."
  :group 'gcal
  :type '(alist
          :key-type (choice string (const nil))
          :value-type string))


;; Parse org-mode document

(defun gcal-org-parse-file (file)
  "Collect calendar events from the Org file FILE.
Use the existing visiting buffer when available."
  ;; @todo Use temporary buffer when not visiting file?
  ;; (if-let* ((buffer (get-file-buffer file)))
  ;;     (with-current-buffer buffer
  ;;       (gcal-org-parse-buffer))
  ;;   (with-temp-buffer
  ;;     (insert-file-contents file)
  ;;     (org-mode)
  ;;     (gcal-org-parse-buffer)))

  (with-current-buffer (find-file-noselect file)
    (gcal-org-parse-buffer)))

(defun gcal-org--timestamp-property (ts property)
  "Read PROPERTY from the Org timestamp node or legacy plist TS."
  (if (eq (car-safe ts) 'timestamp)
      (org-element-property property ts)
    (plist-get ts property)))

(defun gcal-org--timestamp-start (ts)
  "Return the year through minute of the start of Org timestamp TS."
  (mapcar (lambda (key) (gcal-org--timestamp-property ts key))
          '(:year-start :month-start :day-start :hour-start :minute-start)))

(defun gcal-org--timestamp-end (ts)
  "Return the year through minute of the end of Org timestamp TS."
  (mapcar (lambda (key) (gcal-org--timestamp-property ts key))
          '(:year-end :month-end :day-end :hour-end :minute-end)))

(defun gcal-org-parse-buffer ()
  "Return one calendar event per allowed Org timestamp under a heading.
Create a missing Org ID for each heading with an eligible timestamp."
  (save-excursion
    (goto-char (point-min))
    (let ((ordinals (make-hash-table :test #'equal))
          events)
      (while (re-search-forward org-ts-regexp nil t)
        (let ((fallback (match-end 0)))
          (goto-char (match-beginning 0))
          (let* ((prefix (when (looking-back "\\(SCHEDULED\\|DEADLINE\\): *"
                                             (line-beginning-position))
                           (match-string-no-properties 1)))
                 (ts (org-element-timestamp-parser))
                 (next (copy-marker (or (gcal-org--timestamp-property ts :end)
                                        fallback))))
            (unwind-protect
                (when (and ts
                           (member prefix gcal-org-allowed-timestamp-prefix)
                           (not (org-before-first-heading-p)))
                  (let* ((recurrence (gcal-org-make-recurrence ts))
                         (id (org-id-get-create))
                         (ord (gethash id ordinals 0)))
                    (puthash id (1+ ord) ordinals)
                    (push (make-gcal-oevent
                           :id id :ord ord :ts-prefix prefix
                           :summary (substring-no-properties (org-get-heading t t))
                           :ts-start (gcal-org--timestamp-start ts)
                           :ts-end (gcal-org--timestamp-end ts)
                           :recurrence recurrence
                           :location (org-entry-get (point) "LOCATION")
                           :summary-prefix
                           (gcal-org-parse-buffer--make-summary-prefix prefix))
                          events)))
              (goto-char next)
              (set-marker next nil)))))
      (nreverse events))))

(defun gcal-org-parse-buffer--make-summary-prefix (ts-prefix)
  "Build a summary prefix from TS-PREFIX and the current Org outline path."
  (concat
   ;; ts-prefix
   (gcal-org-make-summary-prefix-ts-prefix ts-prefix)
   ;; path
   (if (eq gcal-org-include-parents-header-maximum 0)
       ""
     (gcal-org-make-summary-prefix-path
      (org-get-outline-path)
      gcal-org-header-separator
      gcal-org-include-parents-header-maximum))))

(defun gcal-org-make-summary-prefix-ts-prefix (ts-prefix)
  "Return the configured summary prefix for TS-PREFIX, or an empty string."
  (or (cdr (assoc ts-prefix gcal-org-summary-prefix-ts-prefix-alist)) ""))

(defun gcal-org-make-summary-prefix-path (path separator header-maximum)
  "Build a summary prefix from the last HEADER-MAXIMUM entries in PATH.
Append SEPARATOR after each entry.  A non-integer limit keeps all entries."
  (apply #'concat
         (mapcan (lambda (elt) (list elt separator))
                 (nthcdr
                  (if (integerp header-maximum)
                      (max
                       (- (length path) header-maximum)
                       0)
                    0)
                  path))))

(defun gcal-org-make-recurrence (ts)
  "Return recurrence rules for the Org timestamp TS, or nil."
  (if-let* ((repeater-type (gcal-org--timestamp-property ts :repeater-type))
           (repeater-unit (gcal-org--timestamp-property ts :repeater-unit))
           (repeater-value (gcal-org--timestamp-property ts :repeater-value))
           (repeater-unit-str (cdr (assq
                                    repeater-unit
                                    '((hour . "HOURLY")
                                      (day . "DAILY")
                                      (week . "WEEKLY")
                                      (month . "MONTHLY")
                                      (year . "YEARLY"))))))
      ;; @todo check repeater-type? + 'cumulate ++ 'catch-up .+ 'restart
      (if (and repeater-unit-str
               (>= repeater-value 1))
          (vector
           ;; https://tools.ietf.org/html/rfc5545#section-3.8.5
           (format "RRULE:FREQ=%s;INTERVAL=%s" repeater-unit-str repeater-value)))

    ;; Get from addtional properties
    (gcal-ts-get-additional-property ts :recurrence)))


;; Push org file to Google Calendar

(defun gcal-org-push-file (calendar-id file &optional cache-file)
  "Synchronize Org FILE with CALENDAR-ID by pushing local edits.
Use CACHE-FILE if supplied, or the global pushed-event cache otherwise."
  (if cache-file
      (gcal-org-push-file-specified-cache calendar-id file cache-file)
    (gcal-org-push-file-global-cache calendar-id file)))

;; use specified cache-file

(defun gcal-org-push-file-specified-cache (calendar-id file cache-file)
  "Push local edits in FILE to CALENDAR-ID and update CACHE-FILE."
  (let ((old-events (gcal-oevents-load cache-file))
        (new-events (gcal-org-parse-file file)))

    (gcal-oevents-save
     cache-file
     (gcal-org-push-oevents calendar-id new-events old-events))))

(defun gcal-oevents-save (file oevents)
  "Save the Org event list OEVENTS to FILE."
  (with-temp-file file
    (pp oevents (current-buffer))))

(defun gcal-oevents-load (file)
  "Read the list of Org events from FILE, or return nil if unavailable."
  (if (file-exists-p file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (read (buffer-string))))))

;; use global-cache(gcal-org-pushed-events-file)

(defun gcal-org-push-file-global-cache (calendar-id file)
  "Push local edits in FILE to CALENDAR-ID using the global cache."
  (let ((calfile-cache (gcal-org-pushed-events-cache calendar-id file)))

    (setf (nth 1 calfile-cache)
          (gcal-org-push-oevents calendar-id
                                 (gcal-org-parse-file file) ; new events
                                 (nth 1 calfile-cache))))   ; old events

  (gcal-org-pushed-events-save))

(defvar gcal-org-pushed-events nil
  "In-memory cache of Org events previously pushed to Google Calendar.")

(defcustom gcal-org-pushed-events-file
  (expand-file-name (concat user-emacs-directory ".gcal-org-pushed-events"))
  "File holding the global cache of pushed Org events."
  :group 'gcal
  :type 'file)

(defun gcal-org-pushed-events-save ()
  "Save the current global cache of pushed Org events."
  (with-temp-file gcal-org-pushed-events-file
    (pp gcal-org-pushed-events (current-buffer))))

(defun gcal-org-pushed-events-load ()
  "Load the global pushed-event cache if not already in memory."
  (if (null gcal-org-pushed-events)
      (setq gcal-org-pushed-events
            (if (file-exists-p gcal-org-pushed-events-file)
                (ignore-errors
                  (with-temp-buffer
                    (insert-file-contents gcal-org-pushed-events-file)
                    (read (buffer-string))))))))

(defun gcal-org-pushed-events-cache (calendar-id file)
  "Return the global cache entry for CALENDAR-ID and FILE.
Create an empty entry if none exists."
  (gcal-org-pushed-events-load)

  (let* ((calfile-key (cons calendar-id (expand-file-name file)))
         (calfile-cache (assoc calfile-key gcal-org-pushed-events)))

    (when (null calfile-cache)
      (setq calfile-cache (list calfile-key nil)) ; 0:key 1:events
      (push calfile-cache gcal-org-pushed-events))

    calfile-cache))

;; Push list of org-mode events to Google Calendar

;; Usage:
;;  Upload:
;;   (setq my-schedule-pushed-oevents
;;     (gcal-org-push-oevents "example@gmail.com"
;;       (gcal-org-parse-file "~/my-schedule.org") nil))

;;   (gcal-oevents-save "~/my-schedule.gcal-cache" my-schedule-pushed-oevents)

;;  Upload delta:
;;   (gcal-org-push-oevents "example@gmail.com"
;;     (gcal-org-parse-file "~/my-schedule.org")
;;     (gcal-org-parse-file "~/my-schedule.org.old"))

;;   (gcal-org-push-oevents "example@gmail.com"
;;     (gcal-org-parse-file "~/my-schedule.org")
;;     (gcal-oevents-load "~/my-schedule.gcal-cache"))

;;  Delete:
;;   (gcal-org-push-oevents "example@gmail.com"
;;     nil
;;     (gcal-org-parse-file "~/my-schedule.org"))

(defun gcal-org-push-oevents (calendar-id new-events old-events)
  "Send the delta between OLD-EVENTS and NEW-EVENTS to CALENDAR-ID."
  (let ((result-events))
    (gcal-oevents-diff
     old-events
     new-events
     ;; (lambda (old-oe new-oe) (insert (format "mod %s\n" (gcal-oevent-summary new-oe))))
     ;; (lambda (new-oe) (insert (format "add %s\n" (gcal-oevent-summary new-oe))))
     ;; (lambda (old-oe) (insert (format "del %s\n" (gcal-oevent-summary old-oe))))
     ;; (lambda (old-oe) (insert (format "eq %s\n" (gcal-oevent-summary old-oe))))
     ;; Change
     (lambda (old-oe new-oe)
       (setq result-events (gcal-org-push-oevents--check
                            (gcal-oevent-patch calendar-id old-oe new-oe)
                            new-oe old-oe result-events
                            "update")))
     ;; Add
     (lambda (new-oe)
       (setq result-events (gcal-org-push-oevents--check
                            (gcal-org-push-oevents--insert calendar-id new-oe)
                            new-oe nil result-events
                            "insert")))
     ;; Del
     (lambda (old-oe)
       (setq result-events (gcal-org-push-oevents--check
                            (gcal-oevent-delete calendar-id old-oe)
                            nil old-oe result-events
                            "delete")))
     ;; Not Change
     (lambda (old-oe)
       (push old-oe result-events)))
    (nreverse result-events)))

(defun gcal-org-push-oevents--check (res succ-oe fail-oe result-events op)
  "Handle response RES from operation OP and update RESULT-EVENTS.
Keep SUCC-OE on success or log the failure and keep FAIL-OE."
  (if (gcal-succeeded-p res)
      (if succ-oe (cons succ-oe result-events) result-events)
    (message "Failed to %s event '%s(id=%s)' err=%s"
             op
             (gcal-oevent-summary (or succ-oe fail-oe))
             (gcal-oevent-id (or succ-oe fail-oe))
             res)
    (if fail-oe (cons fail-oe result-events) result-events)))

(defun gcal-org-push-oevents--insert (calendar-id new-oe)
  "Insert NEW-OE in CALENDAR-ID, updating on a conflict."
  (let* ((res (gcal-oevent-insert calendar-id new-oe))
         (err (gcal-get-error-code res)))
    ;; conflict (may be already pushed and deleted(status=cancelled))
    (if (and (integerp err) (= err 409))
        ;; @todo use patch?
        (setq res (gcal-oevent-update calendar-id new-oe))
      res)))


;; Pull oevents from Google Calendar

(defun gcal-org-pull-oevents (calendar-id &optional params)
  "Download all matching events on CALENDAR-ID for PARAMS as Org events.
Signal `gcal-http-error' if any page fails."
  (let ((gevents (gcal-events-list-all calendar-id params)))
    (when (gcal-failed-p gevents)
      (signal 'gcal-http-error
              (list "Calendar event listing failed" (gcal-get-error-code gevents))))
    (delq nil (mapcar #'gcal-oevent-from-gevent (alist-get 'items gevents)))))


;; Pull events to file from Google Calendar

;; (defun gcal-org-pull-file (calendar-id file headline &optional params)
;;   (let ((oevents (gcal-org-pull-oevents calendar-id params)))
;;     ;; check error
;;     (if (gcal-failed-p oevents)
;;         (error ("error %s" oevents)))

;;     (save-window-excursion
;;       (save-excursion
;;         (set-buffer (find-file-noselect file))

;;         (cl-loop for oevent in oevents
;;               do (when (and oevent
;;                             ;;(not (org-id-find-id-in-file (gcal-oevent-id oevent) file)))
;;                             (not (org-id-find (gcal-oevent-id oevent))))
;;                    (gcal-org-insert-string-after-headline
;;                     (gcal-oevent-format oevent) headline)))))))

(defun gcal-org-pull-to-file (calendar-id
                              file headline cache-file
                              &optional params)
  "Merge a full query snapshot from CALENDAR-ID into FILE under HEADLINE.
Use CACHE-FILE only with a consistent set of filters in PARAMS.  Partial
snapshots (pageToken, syncToken or fields) cannot be merged safely."
  (when (cl-some (lambda (param) (member (car param)
                                       '(pageToken "pageToken" syncToken "syncToken"
                                         fields "fields")))
                 params)
    (user-error "Org file synchronization requires a complete calendar snapshot"))
  (let* (result-events
         (new-events (gcal-org-pull-oevents calendar-id params))
         (old-events (gcal-oevents-load cache-file)))
    ;; merge
    (gcal-oevents-diff
     old-events
     new-events
     ;; mod
     (lambda (old-oe new-oe)
       (push (gcal-org-pull--entry-mod file old-oe new-oe) result-events))
     ;; add
     (lambda (new-oe)
       (push (gcal-org-pull--entry-add file headline new-oe) result-events))
     ;; del
     (lambda (old-oe)
       (push (gcal-org-pull--entry-del file old-oe) result-events))
     ;; not change
     (lambda (old-oe)
       (push old-oe result-events)))

    ;; save cache file
    (gcal-oevents-save cache-file (delq nil (nreverse result-events)))))

(defun gcal-org-pull--entry-add (file headline new-oe)
  "Insert NEW-OE under HEADLINE in FILE if its ID is not present."
  ;; @todo 本当はタイムスタンプ(id,ord)を追加しなければならない。
  ;; cache-fileになくてGoogle上にあるエントリーは大抵Google上で追加し
  ;; たイベントなので、エントリーを一つ追加する。
  (if (org-id-find-id-in-file (gcal-oevent-id new-oe) file)
      (progn
        (message "Event is already exist '%s'" (gcal-oevent-summary new-oe))
        nil)
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (gcal-org-insert-string-after-headline (gcal-oevent-format new-oe) headline)
        (message "Add event %s" (gcal-oevent-summary new-oe))
        new-oe))))

(defun gcal-org-pull--entry-del (file old-oe)
  "Offer to remove the subtree for OLD-OE from FILE."
  ;; @todo 本当はタイムスタンプ(id,ord)を消さなければならない。
  ;; org上のエントリーを削除する。
  (gcal-org-with-oevent-entry
   old-oe file
   (lambda ()
     (if (y-or-n-p "Delete this subtree? ")
         (progn
           (org-cut-subtree)
           nil)
       old-oe))
   old-oe))

(defun gcal-org-pull--entry-mod (file old-oe new-oe)
  "Merge the delta from OLD-OE to NEW-OE into the matching entry in FILE."
  (gcal-org-with-oevent-entry
   old-oe file
   (lambda ()
     ;; summary
     (gcal-org-pull-merge-property
      "headline"
      (gcal-oevent-summary old-oe) ; old-value
      (gcal-oevent-summary new-oe) ; new-value
      (substring-no-properties (org-get-heading t t)) ; curr-value
      (lambda (value) (gcal-org-set-heading-text value)) ; update org
      (lambda (value) (setq old-oe (gcal-oevent-set-property old-oe :summary value)))) ;;update object
     ;; location
     (gcal-org-pull-merge-property
      "location"
      (gcal-oevent-location old-oe) ; old-value
      (gcal-oevent-location new-oe) ; new-value
      (org-entry-get (point) "LOCATION") ; curr-value
      (lambda (value) (org-set-property "LOCATION" value)) ; update org
      (lambda (value) (setq old-oe (gcal-oevent-set-property old-oe :location value)))) ;;update object
     ;; ts
     (let ((new-ts-prefix (gcal-oevent-ts-prefix new-oe)))
       (if (stringp new-ts-prefix)
           ;; ts-prefixがあるなら、それが指すタイムスタンプを変更する。
           (gcal-org-pull-merge-property
            (format "timestamp (%s)" new-ts-prefix)
            (list (gcal-oevent-ts-start old-oe) (gcal-oevent-ts-end old-oe) (gcal-oevent-recurrence old-oe)) ;;old-value
            (list (gcal-oevent-ts-start new-oe) (gcal-oevent-ts-end new-oe) (gcal-oevent-recurrence new-oe)) ;;new-value
            (gcal-org-get-schedule-ts-range new-ts-prefix) ; cur-value
            (lambda (value)
              (gcal-org-set-schedule-ts-range value new-ts-prefix))
            (lambda (value)
              (setq old-oe (gcal-oevent-set-property old-oe :ts-start (nth 0 value)))
              (setq old-oe (gcal-oevent-set-property old-oe :ts-end (nth 1 value)))
              (setq old-oe (gcal-oevent-set-property old-oe :recurrence (nth 2 value)))))
         ;; @todo :ord番目のタイムスタンプを変更する。
         ))
     old-oe)
   old-oe))

(defun gcal-org-pull-merge-property (propname old-value new-value curr-value fun-apply-org fun-apply-obj)
  "Merge a change to PROPNAME from OLD-VALUE to NEW-VALUE.
Compare against CURR-VALUE.  Use FUN-APPLY-ORG to update the buffer
when approved and FUN-APPLY-OBJ to record the merged value."
  (cond
   ;; not changed (from cache-file to google calendar)
   ((equal new-value old-value)
    (funcall fun-apply-obj new-value))
   ;; already merged
   ((equal new-value curr-value)
    (funcall fun-apply-obj new-value))
   (t
    (if (y-or-n-p (format "Change %s\n %s to\n %s? " propname curr-value new-value))
        (progn
          (funcall fun-apply-org new-value)
          (funcall fun-apply-obj new-value))
      (funcall fun-apply-obj old-value)))))

(defun gcal-org-with-oevent-entry (oevent file func ret-if-failed)
  "Run FUNC at the Org entry for OEVENT in FILE.
Return RET-IF-FAILED if the entry is not found."
  (let* ((id (gcal-oevent-id oevent))
         (place (org-id-find-id-in-file id file)))
    (if place
        (with-current-buffer (find-file-noselect (car place))
          (save-excursion
            (save-restriction
              (widen)
              (outline-show-all)
              (org-id-goto id)

              (funcall func))))
      ;; not found
      ret-if-failed)))


;; org内容変更

(defun gcal-org-set-heading-text (text)
  "Set the current Org heading text to TEXT."
  (save-excursion
    (org-back-to-heading t)

    (looking-at org-complex-heading-regexp)
    (replace-match text t t nil 4)))

(defun gcal-org-get-schedule-element (&optional keyword)
  "Return the Org planning timestamp for KEYWORD (default SCHEDULED)."
  (save-excursion
    (org-back-to-heading t)
    (forward-line)
    (when (and (org-looking-at-p org-planning-line-re)
               (re-search-forward
                (format "\\<%s: *" (regexp-quote (or keyword "SCHEDULED")))
                (line-end-position) t))
      (org-element-timestamp-parser))))

(defun gcal-org-get-schedule-ts-range (&optional keyword)
  "Return the start, end, and recurrence for Org planning KEYWORD."
  (when-let* ((ts (gcal-org-get-schedule-element keyword)))
    (list (gcal-org--timestamp-start ts)
          (gcal-org--timestamp-end ts)
          (gcal-org-make-recurrence ts))))

(defun gcal-org-set-schedule-ts-range (ts-range &optional keyword)
  "Set the Org planning timestamp KEYWORD from TS-RANGE.
TS-RANGE contains the start, end, and recurrence for the event."
  (let* ((recurrence (nth 2 ts-range))
         (ts-text (gcal-ts-format-org-range (nth 0 ts-range)
                                            (nth 1 ts-range)
                                            recurrence))
         ts-end)
    (save-excursion
      (org-back-to-heading t)
      (forward-line)
      (if (org-looking-at-p org-planning-line-re)
          (if (re-search-forward (format "\\<%s: *" (or keyword "SCHEDULED")) (line-end-position) t)
              (let ((elem (cadr (org-element-timestamp-parser))))
                (if elem
                    (progn
                      (let ((begin (plist-get elem :begin))
                            (end (plist-get elem :end)))
                        ;; keep trailing spaces
                        (while (and (> end begin)
                                    (member (buffer-substring-no-properties (1- end) end) '(" " "\t")))
                          (setq end (1- end)))
                        (delete-region begin end))
                      (insert ts-text))
                  (insert ts-text))
                (setq ts-end (point)))
            (cond
             ((string= keyword "CLOSED")
              (re-search-forward " *" (line-end-position) t)
              (insert " CLOSED: " ts-text))
             ((string= keyword "DEADLINE")
              (if (re-search-forward "\\<SCHEDULED: *" (line-end-position) t)
                  (progn
                    (goto-char (match-beginning 0))
                    (insert "DEADLINE: " ts-text))
                (end-of-line)
                (insert " DEADLINE: " ts-text)))
             ((string= keyword "SCHEDULED")
              (end-of-line)
              (insert " SCHEDULED: " ts-text)))
            (setq ts-end (point))
            (insert " "))
        ;; Add new planning line
        (insert " " keyword ": " ts-text)
        (setq ts-end (point))
        (insert "\n"))

      ;; Insert recurrence after timestamp if recurrence is unsupported
      (if (gcal-ts-supported-recurrence-p recurrence)
          (gcal-ts-delete-additional-property ts-end :recurrence)
        (gcal-ts-set-additional-property ts-end :recurrence recurrence)))))


;; format oevent(oevent to org-mode text)

(defcustom gcal-org-oevent-template
  "** %{summary}\n%{ts-prefix-colon}%{timestamp}%{unsupported-recurrence}\n:PROPERTIES:\n :ID: %{id}\n%{propname-location-br}:END:\n"
  "Template for rendering an Org event in `org-mode'."
  :group 'gcal
  :type 'string)

(defun gcal-oevent-format (oevent &optional format)
  "Render OEVENT as Org text using FORMAT.
When FORMAT is nil, use `gcal-org-oevent-template'."
  (let* ((location (gcal-oevent-location oevent))
         (dic (list
               (cons "%{summary}" (gcal-oevent-summary oevent))
               (cons "%{timestamp}" (gcal-ts-format-org-range
                                     (gcal-oevent-ts-start oevent)
                                     (gcal-oevent-ts-end oevent)
                                     (gcal-oevent-recurrence oevent)))
               (cons "%{unsupported-recurrence}"
                     (if (not (gcal-ts-supported-recurrence-p (gcal-oevent-recurrence oevent)))
                         (concat "#(:recurrence " (prin1-to-string (gcal-oevent-recurrence oevent)) ")")))
               (cons "%{id}" (gcal-oevent-id oevent))
               (cons "%{ord}" (gcal-oevent-ord oevent))
               (cons "%{ts-start}" (gcal-oevent-ts-start oevent))
               (cons "%{ts-end}" (gcal-oevent-ts-end oevent))
               (cons "%{ts-prefix}" (gcal-oevent-ts-prefix oevent))
               (cons "%{ts-prefix-colon}"
                     (if-let* ((ts-prefix (gcal-oevent-ts-prefix oevent)))
                         (concat ts-prefix ": ")))
               (cons "%{location}" location)
               (cons "%{propname-location-br}"
                     (if location (format " :LOCATION: %s\n" location) "")))))

    (replace-regexp-in-string
     "%{[^}]+}"
     (lambda (key) (or (cdr (assoc key dic)) ""))
     (or format gcal-org-oevent-template)
     t)))

(defun gcal-org-insert-string-after-headline (string headline)
  "Insert STRING after specified HEADLINE."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))

      (if (re-search-forward
           (format org-complex-heading-regexp-format (regexp-quote headline))
           nil t)
          (goto-char (line-beginning-position))
        ;; insert new headline
        (goto-char (point-max))
        (if (not (bolp)) (insert "\n"))
        (insert "* " headline "\n")
        (beginning-of-line 0))

      (forward-line)
      (insert string))))


;; Diff org-mode events

(defun gcal-oevents-find (oevents id ord)
  "Return the first event in OEVENTS with matching ID and ORD."
  (cl-find-if (lambda (oe) (and (equal (gcal-oevent-id oe) id)
                                (equal (gcal-oevent-ord oe) ord)))
              oevents))

(defun gcal-oevents-find-first-and-remove (cons-oevents id ord)
  "Remove and return the first event matching ID and ORD from CONS-OEVENTS.
Search the list in the cdr of CONS-OEVENTS and mutate its links."
  (let ((curr cons-oevents)
        result)
    (while (and (not result) (cdr curr))
      (let ((oe (cadr curr)))
        (if (and oe
                 (equal (gcal-oevent-id oe) id)
                 (equal (gcal-oevent-ord oe) ord))
            (progn
              (setcdr curr (cddr curr))
              (setq result oe))
          (setq curr (cdr curr)))))
    result))

(defun gcal-oevents-diff (old-oevents new-oevents func-mod func-add func-del func-eq)
  "Compare OLD-OEVENTS and NEW-OEVENTS without modifying either list.
Call FUNC-MOD, FUNC-ADD, FUNC-DEL or FUNC-EQ as appropriate for each event."
  (let ((cons-old-oevents (cons nil (copy-sequence old-oevents))))
    (cl-loop for new-oe in new-oevents
          do (let ((old-oe (gcal-oevents-find-first-and-remove
                            cons-old-oevents
                            (gcal-oevent-id new-oe)
                            (gcal-oevent-ord new-oe))))
               (cond
                ;; new event
                ((null old-oe)
                 (funcall func-add new-oe))

                ;; modified event
                ((not (equal old-oe new-oe))
                 (funcall func-mod old-oe new-oe))

                ;; not modified event
                (t
                 (funcall func-eq new-oe)))))
    (setq old-oevents (cdr cons-old-oevents)))
  ;; deleted event
  (cl-loop for old-oe in old-oevents
        do (funcall func-del old-oe)))


;; Difference between gevents

(defun gcal-org-diff-gevents (old-gevent new-gevent)
  "Return the selected differences between OLD-GEVENT and NEW-GEVENT."
  (gcal-org-diff-gevents--internal
   old-gevent
   new-gevent
   '(id
     status
     summary
     start
     end
     recurrence
     location
     (extendedProperties
      . ((private
          . (gcalTsPrefix
             gcalOrd
             gcalSummaryPrefix
             gcalUnsupportedRecurrence)))))))

(defun gcal-org-diff-gevents--internal (old-gevent new-gevent properties-info)
  "Compare OLD-GEVENT and NEW-GEVENT using PROPERTIES-INFO.
A property with a nested list is compared recursively."
  (let (result)
    (while properties-info
      (let* ((info (car properties-info))
             (name (if (consp info) (car info) info))
             (children-info (if (consp info) (cdr info)))
             (old-value (cdr (assq name old-gevent)))
             (new-value (cdr (assq name new-gevent))))
        (cond
         ;; Not exists
         ((and (null old-value) (null new-value)) )
         ;; Added
         ((null old-value)
          (push (cons name new-value) result)) ; Push new-value
         ;; Removed
         ((null new-value)
          ;; To remove property, set value to nil.
          ;; https://developers.google.com/calendar/extended-properties#deleting
          (push (cons name nil) result)) ;; Push nil
         ;; Not Changed
         ((equal old-value new-value) )
         ;; Changed
         (t
          (if children-info
              ;; Push differences of child properties
              (push (cons name (gcal-org-diff-gevents--internal
                                old-value
                                new-value
                                children-info))
                    result)
            ;; Push new-value
            (push (cons name new-value) result)))))

      (setq properties-info (cdr properties-info)))
    (nreverse result)))

;; TEST:
;; (gcal-org-diff-gevents
;;  '((id . "7klp090f7m3isa1k725g6r23nh")
;;   (status . "confirmed")
;;   (summary . "TestFromGcal1")
;;   (start (date . "2021-02-08") (dateTime) (timeZone . "Asia/Tokyo"))
;;   (end (date . "2021-02-09") (dateTime) (timeZone . "Asia/Tokyo"))
;;   (recurrence . ["RRULE:FREQ=WEEKLY;BYDAY=MO"])
;;   (extendedProperties (private (gcalTsPrefix . "SCHEDULED") (gcalOrd . 0) (gcalSummaryPrefix "hoge")))
;;   )
;;  '((id . "7klp090f7m3isa1k725g6r23nh")
;;   (status . "confirmed")
;;   (summary . "TestFromGcal2")
;;   (start (date . "2021-02-10") (dateTime) (timeZone . "Asia/Tokyo"))
;;   (end (date . "2021-02-11") (dateTime) (timeZone . "Asia/Tokyo"))
;;   (location . "Tokyo")
;;   (extendedProperties (private (gcalTsPrefix . "SCHEDULED") (gcalOrd . 0) ))
;;   )
;; =>
;; ((summary . "TestFromGcal2")
;;  (start
;;   (date . "2021-02-10")
;;   (dateTime)
;;   (timeZone . "Asia/Tokyo"))
;;  (end
;;   (date . "2021-02-11")
;;   (dateTime)
;;   (timeZone . "Asia/Tokyo"))
;;  (recurrence)
;;  (location . "Tokyo")
;;  (extendedProperties
;;   (private
;;    (gcalSummaryPrefix))))


;; Convert between oevent(Org-mode Event) and gevent(Google Calendar Event)

(defcustom gcal-ts-prefix-created-on-google "SCHEDULED"
  "Timestamp prefix for events created in Google Calendar."
  :group 'gcal
  :type 'string)

(defun gcal-oevent-to-gevent (oevent)
  "Convert the Org event OEVENT to a Google Calendar event."
  (let* ((summary   (gcal-oevent-summary oevent))
         (ts-prefix (gcal-oevent-ts-prefix oevent))
         (ts-start  (gcal-oevent-ts-start oevent))
         (ts-end    (gcal-oevent-ts-end oevent))
         (recurrence (gcal-oevent-recurrence oevent))
         (supported-recurrence-p
          (gcal-org-google-supported-recurrence-p recurrence))
         (location  (gcal-oevent-location oevent))
         (ord  (gcal-oevent-ord oevent))
         (summary-prefix (gcal-oevent-summary-prefix oevent)))

    (if (and (stringp summary-prefix) (string-empty-p summary-prefix))
        (setq summary-prefix nil))

    `((id . ,(gcal-oevent-gevent-id oevent))
      (status . "confirmed")
      (summary . ,(concat summary-prefix
                          summary))
      (start . ,(gcal-ts-to-gtime ts-start))
      (end   . ,(gcal-ts-to-gtime (gcal-ts-end-exclusive ts-start ts-end)))
      ,@(if (and recurrence supported-recurrence-p)
            `((recurrence . ,recurrence)))
      (extendedProperties
       . ((private
           . (,@(if ts-prefix `((gcalTsPrefix . ,ts-prefix)))
              (gcalOrd . ,ord)
              ,@(if summary-prefix `((gcalSummaryPrefix . ,summary-prefix)))
              ,@(if (and recurrence (not supported-recurrence-p))
                    `((gcalUnsupportedRecurrence . ,(prin1-to-string recurrence))))))))
      ,@(if location `((location . ,location))))))

(defun gcal-oevent-from-gevent (gevent)
  "Convert the Google Calendar event GEVENT to an Org event.
Return nil for a cancelled event or one without a usable ID."
  (let* ((gid (cdr (assq 'id gevent)))
         (id-ord (gcal-oevent-id-ord-from-gevent-id gid))
         (id (car id-ord))
         (ord (cdr id-ord))
         (status (cdr (assq 'status gevent)))
         (start (cdr (assq 'start gevent)))
         (end   (cdr (assq 'end gevent)))
         (ts-start (if start (gcal-ts-from-gtime start)))
         (ts-end   (if end (gcal-ts-from-gtime end)))
         (recurrence (cdr (assq 'recurrence gevent)))
         ;;(created (cdr (assq 'created gevent)))
         ;;(updated (cdr (assq 'updated gevent)))
         (summary (or (alist-get 'summary gevent) ""))
         (location (cdr (assq 'location gevent)))
         (ex-props (cdr (assq 'private (cdr (assq 'extendedProperties gevent)))))
         (ex-prop-ord (cdr (assq 'gcalOrd ex-props)))
         (ex-prop-ts-prefix (cdr (assq 'gcalTsPrefix ex-props)))
         (created-on-google (and (null ex-prop-ord) (null ex-prop-ts-prefix)))
         (ts-prefix (if created-on-google gcal-ts-prefix-created-on-google ex-prop-ts-prefix))
         (summary-prefix (or (cdr (assq 'gcalSummaryPrefix ex-props)) ""))
         (unsupported-recurrence (cdr (assq 'gcalUnsupportedRecurrence ex-props))))
    (cond
     ((not (stringp id))
      (message "invalid event id found '%s'" id)
      nil)
     ((string= status "cancelled")
      nil)
     (t
      (make-gcal-oevent
       :id id
       :ord ord
       :summary (gcal-org-remove-summary-prefix summary-prefix summary)
       :ts-prefix ts-prefix
       :ts-start ts-start
       :ts-end (gcal-ts-end-inclusive ts-start ts-end)
       :recurrence (or recurrence
                       (if (stringp unsupported-recurrence)
                           (read unsupported-recurrence)))
       :location location
       :summary-prefix summary-prefix)))))

(defun gcal-org-remove-summary-prefix (summary-prefix summary)
  "Remove SUMMARY-PREFIX from SUMMARY.
Warn and return the original SUMMARY if the prefix is missing."
  (if (string-prefix-p summary-prefix summary)
      (string-remove-prefix summary-prefix summary)
    (display-warning
     :error
     (format "gcal.el: prefix of summary has changed:
   prefix before change: \"%s\"
   summary from google calender: \"%s\""
             summary-prefix summary))
    summary))

(defun gcal-org-google-supported-recurrence-p (recurrence)
  "Return non-nil if Google Calendar supports RECURRENCE or it is nil.
Hourly, minutely, and secondly rules are not supported by this check."
  ;; @todo RRULEの書き方全てを考慮していない。というかどのような書き方ができるか把握していない。全体を;で分割してしまって良いのか不明。
  (not (seq-some
        (lambda (rrule)
          (if (and (stringp rrule)
                   (string-prefix-p "RRULE:" rrule))
              (let* ((props-str (substring rrule (length "RRULE:")))
                     (props (mapcar
                             (lambda (prop)
                               (if (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'"
                                                 prop)
                                   (cons
                                    (match-string-no-properties 1 prop)
                                    (match-string-no-properties 2 prop))
                                 (cons prop nil)))
                             (split-string props-str ";")))
                     (freq (cdr (assoc "FREQ" props))))
                ;; Unsupported FREQ
                (and
                 (stringp freq)
                 (or
                  (string= freq "HOURLY")
                  (string= freq "MINUTELY")
                  (string= freq "SECONDLY"))))
            ;; not string or not RRULE:
            t))
        recurrence)))


;; Convert event id

(defun gcal-oevent-id-to-gevent-id (uuid)
  "Convert UUID to a Google Calendar event ID.
Return an ID that is not a UUID unchanged."
  (if (gcal-uuid-p uuid)
      (downcase (gcal-uuid-to-base32hex uuid))
    uuid))

(defun gcal-oevent-gevent-id (oevent)
  "Return the Google Calendar ID for OEVENT.
Append an ordinal for additional timestamps under the same heading."
  (let ((gid (gcal-oevent-id-to-gevent-id (gcal-oevent-id oevent)))
        (ord (gcal-oevent-ord oevent)))
    (if (= ord 0)
        gid ; 0のときはそのまま。代表ID。Google Calendarから取り込んだイベントは必ずこれ。
      (format "%s%05d" gid ord))))

(defun gcal-oevent-base32hex-uuid-p (id)
  "Return non-nil if ID has the base32hex UUID form."
  ;; i5o7hja5ch1r14crqmp8g9mv6k
  (and (gcal-base32hex-p id) (= (length id) 26)))

(defun gcal-oevent-base32hex-uuid-with-ord-p (id)
  "Return non-nil if ID has a base32hex UUID and a five-digit ordinal."
  ;; i5o7hja5ch1r14crqmp8g9mv6k00001
  (and (gcal-base32hex-p id)
       (= (length id) (+ 26 5))
       (not (seq-some (lambda (c) (not (and (>= c ?0) (<= c ?9))))
                      (substring id 26)))))

(defun gcal-oevent-base32hex-uuid-irreversible-p (id)
  "Return non-nil if ID would not round-trip through a base32hex UUID."
  ;; ex: 08upbl98ch96ef8s14lg3f0r8v => t
  ;; ex: 08upbl98ch96ef8s14lg3f0r8s => nil
  (and (gcal-base32hex-p id) (= (length id) 26)
       ;; 26文字目の5ビットの内下位2ビットが非0のとき、それをUUIDに変
       ;; 換すると元のbase32hex表記に戻らない。
       ;; 26文字目の下位2ビットは変換後の17バイト目の値で捨てられるので。
       (/= 0 (logand 3 (cl-position (upcase (elt id 25)) gcal-base32hex-table)))))

(defun gcal-oevent-id-ord-from-gevent-id (id)
  "Return the Org event ID and ordinal decoded from Google Calendar ID."
  (cond
   ;; base32hex-uuid + ord
   ;; (ex: i5o7hja5ch1r14crqmp8g9mv6k00001) 31文字
   ((gcal-oevent-base32hex-uuid-with-ord-p id)
    (let ((b32h-id (substring id 0 26))
          (ord (string-to-number (substring id 26 (+ 26 5)))))
      (if (gcal-oevent-base32hex-uuid-irreversible-p b32h-id)
          ;; 不可逆ならしかたないのでbase32hexのままにする。
          (cons b32h-id ord) ;; (base32hex-uuid(26文字) . ord)
        (cons (gcal-uuid-from-base32hex b32h-id) ord)))) ;; (uuid(36文字) . ord)

   ;; base32hex-uuid
   ;; (ex: i5o7hja5ch1r14crqmp8g9mv6k) 26文字
   ((gcal-oevent-base32hex-uuid-p id)
    (if (gcal-oevent-base32hex-uuid-irreversible-p id)
        ;; 不可逆ならしかたないのでbase32hexのままにする。
        (cons id 0) ;; (base32hex-uuid . 0)
      (cons (gcal-uuid-from-base32hex id) 0))) ;;(uuid . 0)

   ;; unknown
   (t
    (cons id 0))))


;; oevent event operation

(defun gcal-oevent-insert (calendar-id oevent)
  "Insert OEVENT into CALENDAR-ID."
  (gcal-events-insert calendar-id (gcal-oevent-to-gevent oevent)))

(defun gcal-oevent-update (calendar-id oevent)
  "Replace the event corresponding to OEVENT in CALENDAR-ID."
  (gcal-events-update calendar-id (gcal-oevent-gevent-id oevent) (gcal-oevent-to-gevent oevent)))

(defun gcal-oevent-patch (calendar-id old-oevent new-oevent)
  "Patch the event in CALENDAR-ID to match NEW-OEVENT instead of OLD-OEVENT.
Return nil without making a request if there are no changes."
  (if-let* ((delta-gevent (gcal-org-diff-gevents
                          (gcal-oevent-to-gevent old-oevent)
                          (gcal-oevent-to-gevent new-oevent))))
      (gcal-events-patch
       calendar-id
       (gcal-oevent-gevent-id new-oevent)
       delta-gevent)
    ;; No differences (gcal-succeeded-p nil)=>t
    nil))

(defun gcal-oevent-delete (calendar-id oevent)
  "Delete the event corresponding to OEVENT from CALENDAR-ID."
  (gcal-events-delete calendar-id (gcal-oevent-gevent-id oevent)))

(defun gcal-oevents-insert (calendar-id oevents)
  "Insert each event in OEVENTS into CALENDAR-ID."
  (cl-loop for oevent in oevents
        do (gcal-oevent-insert calendar-id oevent)))

(defun gcal-oevents-delete (calendar-id oevents)
  "Delete each event in OEVENTS from CALENDAR-ID."
  (cl-loop for oevent in oevents
        do (gcal-oevent-delete calendar-id oevent)))


;; oevent timestamp representation

;;   (year month day hour minite)

;;   Examples:
;;     (gcal-ts-to-time '(2016 5 27 nil nil)) => (22343 3952)
;;     (gcal-ts-date-only '(2016 5 27 12 34)) => nil
;;     (gcal-ts-inc '(2016 5 27 12 34)) => (2016 5 27 12 35)
;;     (gcal-ts-to-gtime '(2016 5 27 12 34)) => ((dateTime . "2016-05-27T12:34:00+09:00") (date))

(defun gcal-ts-to-time (ts)
  "Convert timestamp TS to an Emacs time value."
  (apply 'gcal-time-from-ymdhm ts))

(defun gcal-ts-from-time (time date-only)
  "Convert Emacs TIME to a timestamp, or return nil if TIME is nil.
When DATE-ONLY is non-nil, omit the clock fields."
  (if time
      (let ((d (decode-time time)))
        (if date-only (list (nth 5 d) (nth 4 d) (nth 3 d) nil nil)
          (list (nth 5 d) (nth 4 d) (nth 3 d) (nth 2 d) (nth 1 d))))))

(defun gcal-ts-date-only (ts)
  "Return non-nil if TS has no hour field."
  (null (nth 3 ts)))

(defun gcal-ts-inc (ts)
  "Increment TS by a day for a date, or a minute for a timed value.
Leave any carry into the next month or hour to the time encoder."
  (let ((date-only (gcal-ts-date-only ts))
        (y (nth 0 ts))
        (m (nth 1 ts))
        (d (nth 2 ts))
        (hh (nth 3 ts))
        (mm (nth 4 ts)))
    (list y m (if date-only (1+ d) d) hh (if date-only mm (1+ mm)))))

(defun gcal-ts-end-exclusive (_ts-start ts-end)
  "Convert inclusive TS-END to an exclusive end for an all-day event.
Leave timed values unchanged."
  (if (gcal-ts-date-only ts-end) ; <2016-05-26 Thu>--<2016-05-27 Fri> => 28
      (gcal-ts-inc ts-end)
    ;; <2016-05-26 Thu 15:00-15:00> ;; => 15:00 (not 15:01)
    ;; <2016-05-26 Thu 15:00-16:00> ;; => 16:00 (not 16:01)
    ts-end))

(defun gcal-ts-end-inclusive (ts-start ts-end)
  "Convert exclusive TS-END to an inclusive date, no earlier than TS-START."
  (if (and ts-start ts-end (gcal-ts-date-only ts-end))
      ;; All-day values are civil dates, not 24-hour periods in local time.
      (let* ((start (encode-time 0 0 0 (nth 2 ts-start)
                                 (nth 1 ts-start) (nth 0 ts-start) t))
             (previous (encode-time 0 0 0 (1- (nth 2 ts-end))
                                    (nth 1 ts-end) (nth 0 ts-end) t))
             (date (decode-time (if (time-less-p previous start) start previous)
                                t)))
        (list (nth 5 date) (nth 4 date) (nth 3 date) nil nil))
    ts-end))

(defun gcal-ts-to-gtime (ts)
  "Convert timestamp TS to a Google Calendar event time."
  (gcal-time-to-gtime (gcal-ts-to-time ts) (gcal-ts-date-only ts)))

(defun gcal-ts-from-gtime (gtime)
  "Convert Google Calendar event time GTIME to a timestamp."
  (let* ((time (gcal-time-from-gtime gtime))
         (dect (if time (decode-time time))))
    (if dect
        (if (gcal-gtime-date-str gtime)
            ;; date-only
            (list (nth 5 dect) (nth 4 dect) (nth 3 dect) nil nil)
          ;; date and time
          (list (nth 5 dect) (nth 4 dect) (nth 3 dect) (nth 2 dect) (nth 1 dect))))))

(defun gcal-ts-equal-date (ts1 ts2)
  "Return non-nil if TS1 and TS2 have the same year, month, and day."
  (and
   (= (nth 0 ts1) (nth 0 ts2))
   (= (nth 1 ts1) (nth 1 ts2))
   (= (nth 2 ts1) (nth 2 ts2))))

(defun gcal-ts-format-org (ts)
  "Format timestamp TS as active Org timestamp text."
  (format-time-string
   (org-time-stamp-format (not (gcal-ts-date-only ts)) nil)
   (gcal-ts-to-time ts)))

(defun gcal-ts-format-org-range (ts-start ts-end recurrence)
  "Format the range from TS-START to TS-END with RECURRENCE as Org text."
  (gcal-ts-append-repeater
   (cond
    ;; <2016-05-28 Sat> or <2016-05-28 Sat 12:34>
    ((equal ts-start ts-end)
     (gcal-ts-format-org ts-start))
    ;; <2016-05-28 Sat 01:23-12:34>
    ((and (not (gcal-ts-date-only ts-start))
          (gcal-ts-equal-date ts-start ts-end))
     (concat
      (substring (gcal-ts-format-org ts-start) 0 -1)
      (format-time-string "-%H:%M>" (gcal-ts-to-time ts-end))))
    ;; <2016-05-28 Sat ??:??>--<2016-05-29 Sun ??:??>
    (t
     (concat
      (gcal-ts-format-org ts-start)
      "--"
      (gcal-ts-format-org ts-end))))
   recurrence))

(defun gcal-ts-append-repeater (ts-str recurrence)
  "Append the Org repeater for RECURRENCE to timestamp string TS-STR.
Return TS-STR unchanged if no supported repeater exists."
  (if recurrence
      (if-let* ((repeater (gcal-ts-repeater-from-recurrence recurrence)))
          (concat
           (substring ts-str 0 -1)
           repeater
           (substring ts-str -1))
        ;; Unsupported recurrence
        ts-str)
    ts-str))

(defun gcal-ts-repeater-from-recurrence (recurrence)
  "Return the Org repeater for RECURRENCE, or nil if unsupported."
  (if (and (sequencep recurrence) (= (length recurrence) 1))
      (let ((str (elt recurrence 0)))
        ;; @todo 同じ意味になる様々な表記に対応する。少なくともGoolgeカレンダーで指定が出来てorg-modeのタイムスタンプで対応できる表記は網羅したい。
        ;; - 毎日 "RRULE:FREQ=DAILY" ← OK
        ;; - 毎週月曜日 "RRULE:FREQ=WEEKLY;BYDAY=MO" ←日付が月曜なら +1wにしたい
        ;; - 毎月 "RRULE:FREQ=MONTHLY" ← OK
        ;; - 毎年 "RRULE:FREQ=YEARLY" ← OK
        ;; - 2日おき "RRULE:FREQ=DAILY;INTERVAL=2" ← OK
        ;; - 毎月第1火曜日 "RRULE:FREQ=MONTHLY;BYDAY=1TU" ←無理
        ;; - 毎月第1火曜日(終了日指定あり) "RRULE:FREQ=MONTHLY;UNTIL=20210405T145959Z;BYDAY=1TU" ←無理
        ;; - 毎週月～金 "RRULE:FREQ=WEEKLY;WKST=SU;BYDAY=FR,MO,TH,TU,WE" ←無理
        (if (and (stringp str)
                 (string-match
                  "\\`RRULE:FREQ=\\([A-Z]+\\)\\(;INTERVAL=\\([0-9]+\\)\\)?\\'"
                  str))
            (let ((freq (match-string 1 str))
                  (interval (match-string 3 str)))
              (if-let* ((repeater-suffix
                        (cdr
                         ;; "SECONDLY" "MINUTELY" are not supported
                         (assoc freq '(("HOURLY" . "h")
                                       ("DAILY" . "d")
                                       ("WEEKLY" . "w")
                                       ("MONTHLY" . "m")
                                       ("YEARLY" . "y"))))))

                  (concat " +" (or interval "1") repeater-suffix)))))))

;; (gcal-ts-repeater-from-recurrence ["RRULE:FREQ=DAILY;INTERVAL=2"]) => " +2d"

(defun gcal-ts-supported-recurrence-p (recurrence)
  "Return non-nil if RECURRENCE can be written as an Org repeater.
An absent recurrence requires no repeater and is also supported."
  (if recurrence
      (not (null (gcal-ts-repeater-from-recurrence recurrence)))
    t))


;; Timestamp Additional Properties

;; e.g. <2021-02-07 Sun>#(:recurrence ["RRULE:FREQ=WEEKLY;WKST=SU;BYDAY=FR,MO"])

(defun gcal-ts-get-additional-properties-range (ts-end)
  "Return the properties and bounds of the list after TS-END.
The list must begin with the literal characters #(.  Return nil if it
is absent or unreadable.  Use point when TS-END is not an integer."
  (save-excursion
    (if (integerp ts-end)
        (goto-char ts-end))
    (when (string= (buffer-substring-no-properties (point)
                                                   (min (+ (point) 2) (point-max)))
                   "#(")
      (goto-char (1+ (point)))
      (save-restriction
        (if (eq major-mode 'org-mode)
            (org-narrow-to-subtree))
        (ignore-errors
          (let ((begin (point))
                (object (read (current-buffer)))
                (end (point)))
            (list object begin end)))))))

(defun gcal-ts-get-additional-properties (ts)
  "Return the property list written immediately after Org timestamp TS."
  (car
   (gcal-ts-get-additional-properties-range
    (gcal-org--timestamp-property ts :end))))

(defun gcal-ts-get-additional-property (ts key)
  "Return the value of KEY in the property list after Org timestamp TS."
  (plist-get (gcal-ts-get-additional-properties ts) key))

(defun gcal-ts-set-additional-property (ts-end key value)
  "Set KEY to VALUE in the property list immediately after TS-END."
  (let* ((plist-range (gcal-ts-get-additional-properties-range ts-end))
         (plist (car plist-range))
         (begin (cadr plist-range))
         (end (caddr plist-range)))
    (setq plist (plist-put plist key value))
    ;; Replace
    (save-excursion
      (if (and begin end)
          ;; Delete existing region
          (progn
            (delete-region begin end)
            (goto-char begin))
        ;; Add new #
        (goto-char ts-end)
        (insert "#"))
      ;; Insert object
      (insert (prin1-to-string plist)))))

(defun gcal-ts-delete-additional-property (ts-end key)
  "Delete KEY from the property list immediately after TS-END."
  (if-let* ((plist-range (gcal-ts-get-additional-properties-range ts-end)))
      (let ((plist (car plist-range))
            (begin (cadr plist-range))
            (end (caddr plist-range)))
        (setq plist (org-plist-delete plist key))
        (if (null plist)
            ;; Delete #( to )
            (delete-region (1- begin) end)
          ;; Replace
          (delete-region begin end)
          (save-excursion
            (goto-char begin)
            (insert (prin1-to-string plist)))))))

(provide 'gcal-org)
;;; gcal-org.el ends here
