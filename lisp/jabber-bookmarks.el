;;; jabber-bookmarks.el --- bookmarks according to XEP-0048  -*- lexical-binding: t; -*-

;; Copyright (C) 2007, 2008 - Magnus Henoch - mange@freemail.hu
;; Copyright (C) 2026  Thanos Apollo

;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; This file is a part of jabber.el.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA

;;; Commentary:
;;

;;; Code:

(require 'cl-lib)
(require 'fsm)

(require 'jabber-disco)
(require 'jabber-lifecycle)
(require 'jabber-private)
(require 'jabber-pubsub)
(require 'jabber-muc-state)
(require 'keymap-popup)

(defconst jabber-bookmarks-xmlns "storage:bookmarks"
  "XEP-0048 bookmarks namespace.")

(defconst jabber-bookmarks2-xmlns "urn:xmpp:bookmarks:1"
  "XEP-0402 Bookmarks 2 namespace.")

(defconst jabber-bookmarks2-compat-xmlns "urn:xmpp:bookmarks:1#compat"
  "XEP-0402 compat feature advertised in server disco.")

(defconst jabber-bookmarks2--publish-options
  '(("pubsub#persist_items" . "true")
    ("pubsub#max_items" . "max")
    ("pubsub#send_last_published_item" . "never")
    ("pubsub#access_model" . "whitelist"))
  "Publish-options required by XEP-0402.")

;; Global reference declarations

(defvar jabber-buffer-connection)       ; jabber-chatbuffer.el

(defvar jabber-pre-disconnect-hook)       ; jabber-core.el

;; MUC owns bookmark integration, so reverse room operations stay lazy.
(declare-function jabber-muc-join "jabber-muc"
                  (jc group nickname &optional popup))
(declare-function jabber-muc-leave "jabber-muc" (jc group))
(declare-function jabber-muc-get-buffer "jabber-muc" (group &optional jc))
(autoload 'jabber-muc-join "jabber-muc")
(autoload 'jabber-muc--join-active-p "jabber-muc")
(autoload 'jabber-muc--autojoin-queued-p "jabber-muc")
(autoload 'jabber-muc-leave "jabber-muc")
(autoload 'jabber-muc-get-buffer "jabber-muc")

;; Disco feature: request PubSub notifications for bookmarks
(jabber-disco-advertise-feature (concat jabber-bookmarks2-xmlns "+notify"))

(defcustom jabber-bookmarks-auto-add t
  "Whether to automatically bookmark rooms on join.
When non-nil, joining a room automatically adds it to bookmarks
with autojoin enabled, matching the behavior of Dino and
Conversations."
  :group 'jabber-chat
  :type 'boolean)

(defvar jabber-bookmarks (make-hash-table :test 'equal)
  "Mapping from bare JIDs to bookmark lists.
Values are a list of bookmark plists, or t if no bookmarks were found.
nil means bookmarks have not been retrieved yet.")

(defvar jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal)
  "Set of bare JIDs whose servers only support XEP-0049 legacy bookmarks.
Non-nil value means the account fell back to legacy on last fetch.")

(defvar jabber-bookmarks--legacy-extras (make-hash-table :test 'equal)
  "Mapping from bare JIDs to non-conference XML nodes in XEP-0049 storage.")

(defvar jabber-bookmarks--pending-fetches (make-hash-table :test 'equal)
  "In-flight bookmark fetches keyed by bare JID.
Each value is (GENERATION . CONTINUATIONS).")

(defvar jabber-bookmarks--legacy-queues (make-hash-table :test 'equal)
  "Serialized XEP-0049 write queues keyed by bare JID.")

(defvar jabber-bookmarks--generations (make-hash-table :test 'equal)
  "Per-account mutation generation counters keyed by bare JID.")

(defvar jabber-bookmarks--generation-counter 0
  "Monotonic counter for bookmark state generations.")

(defun jabber-bookmarks--generation (bare-jid)
  "Return the current bookmark generation for BARE-JID."
  (gethash bare-jid jabber-bookmarks--generations 0))

(defun jabber-bookmarks--bump-generation (bare-jid)
  "Advance and return the bookmark generation for BARE-JID."
  (puthash bare-jid (cl-incf jabber-bookmarks--generation-counter)
           jabber-bookmarks--generations))

(defun jabber-bookmarks--plist-upsert (bookmarks bookmark)
  "Return BOOKMARKS with BOOKMARK replacing any entry with the same :jid."
  (let ((jid (plist-get bookmark :jid)))
    (cons bookmark
          (cl-remove-if (lambda (bm) (string= (plist-get bm :jid) jid))
                        bookmarks))))

(defun jabber-bookmarks--plist-remove (bookmarks jid)
  "Return BOOKMARKS with any entry matching JID removed."
  (cl-remove-if (lambda (bm) (string= (plist-get bm :jid) jid))
                bookmarks))

(defun jabber-bookmarks--plist-set-field (bookmarks jid fallback key value)
  "Return BOOKMARKS with KEY set to VALUE on the entry for JID.
FALLBACK is used when JID is not present in BOOKMARKS."
  (let* ((current (or (cl-find jid bookmarks
                               :key (lambda (bm) (plist-get bm :jid))
                               :test #'string=)
                      fallback))
         (updated (plist-put (copy-sequence current) key value)))
    (jabber-bookmarks--plist-upsert bookmarks updated)))

;;;###autoload
(defun jabber-get-conference-data (jc conference-jid cont &optional key)
  "Get bookmark data for CONFERENCE-JID.
KEY may be nil or one of :name, :autojoin, :nick and :password.
If KEY is nil, a plist containing the above keys is returned.
CONT is called when the result is available, with JC and the
result as arguments.  If CONT is nil, return the requested data
immediately, and return nil if it is not in the cache."
  (if (null cont)
      (let ((cache (jabber-get-bookmarks-from-cache jc)))
	(if (and cache (listp cache))
            (jabber-get-conference-data-internal
             cache conference-jid key)))
    (jabber-get-bookmarks
     jc
     (lambda (jc result)
       (let ((entry (jabber-get-conference-data-internal result conference-jid key)))
	 (funcall cont jc entry))))))

(defun jabber-get-conference-data-internal (result conference-jid key)
  "Look up bookmark plist for CONFERENCE-JID in RESULT.
If KEY is non-nil, return that field; otherwise the full plist."
  (let ((entry (cl-dolist (plist result)
                 (when (string= (plist-get plist :jid) conference-jid)
                   (cl-return plist)))))
    (if key
	(plist-get entry key)
      entry)))

;;;###autoload
(defun jabber-parse-conference-bookmark (node)
  "Convert the <conference/> XML NODE into a plist.
The plist may contain the keys :jid, :name, :autojoin,
:nick and :password."
  (when (eq (jabber-xml-node-name node) 'conference)
    (list :jid (jabber-xml-get-attribute node 'jid)
	  :name (jabber-xml-get-attribute node 'name)
	  :autojoin (member (jabber-xml-get-attribute node 'autojoin)
			    '("true" "1"))
	  :nick (car (jabber-xml-node-children
		      (car (jabber-xml-get-children node 'nick))))
	  :password (car (jabber-xml-node-children
			  (car (jabber-xml-get-children node 'password)))))))

;;; XEP-0402 parse/build helpers

(defun jabber-bookmarks2--parse-item (item)
  "Parse a PubSub ITEM sexp into a bookmark plist.
JID comes from the item id attribute; the rest from the
<conference> child element.
Returns (:jid JID :name NAME :autojoin BOOL :nick NICK :password PASS
:extensions EXTENSIONS), or nil if ITEM has no <conference> child."
  (let* ((jid (jabber-xml-get-attribute item 'id))
         (conf (car (jabber-xml-get-children item 'conference))))
    (when conf
      (list :jid jid
            :name (jabber-xml-get-attribute conf 'name)
            :autojoin (member (jabber-xml-get-attribute conf 'autojoin)
                              '("true" "1"))
            :nick (car (jabber-xml-node-children
                        (car (jabber-xml-get-children conf 'nick))))
            :password (car (jabber-xml-node-children
                            (car (jabber-xml-get-children conf 'password))))
            :extensions (car (jabber-xml-get-children conf 'extensions))))))

(defun jabber-bookmarks2--build-conference (plist)
  "Build an XEP-0402 <conference> element from bookmark PLIST.
PLIST keys: :name, :autojoin, :nick, :password, :extensions.
The :jid key is not included in the element (it becomes the PubSub item id)."
  `(conference ((xmlns . ,jabber-bookmarks2-xmlns)
                ,@(when (plist-get plist :name)
                    `((name . ,(plist-get plist :name))))
                ,@(when (plist-get plist :autojoin)
                    '((autojoin . "true"))))
               ,@(when (plist-get plist :nick)
                   `((nick () ,(plist-get plist :nick))))
               ,@(when (plist-get plist :password)
                   `((password () ,(plist-get plist :password))))
               ,@(when (plist-get plist :extensions)
                   (list (plist-get plist :extensions)))))

;;; XEP-0402 PubSub event handler (live sync)

(defun jabber-bookmarks2--update-cache (jc bookmark)
  "Update the bookmark cache for JC with BOOKMARK plist.
Replaces any existing entry with the same :jid."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (old (let ((c (gethash my-jid jabber-bookmarks)))
                (when (listp c) c)))
         (new (jabber-bookmarks--plist-upsert old bookmark)))
    (puthash my-jid new jabber-bookmarks)
    (jabber-bookmarks--bump-generation my-jid)))

(defun jabber-bookmarks2--remove-from-cache (jc jid)
  "Remove the bookmark for JID from the cache for JC."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (old (let ((c (gethash my-jid jabber-bookmarks)))
                (when (listp c) c)))
         (new (jabber-bookmarks--plist-remove old jid)))
    (puthash my-jid (or new t) jabber-bookmarks)
    (jabber-bookmarks--bump-generation my-jid)))

(defun jabber-bookmarks2--maybe-join (jc bookmark)
  "Join the room in BOOKMARK on JC if autojoin is set and not already joined."
  (let ((jid (plist-get bookmark :jid)))
    (unless (or (jabber-muc--join-active-p jc jid)
                (jabber-muc--autojoin-queued-p jc jid))
      (jabber-muc-join jc jid
                       (or (plist-get bookmark :nick)
                           (plist-get (fsm-get-state-data jc) :username))))))

(defun jabber-bookmarks2--maybe-leave (jc jid)
  "Leave room JID on JC if currently joined, with a status message."
  (when (jabber-muc-joined-p jid jc)
    (let ((buf (jabber-muc-get-buffer jid jc)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (goto-char (point-max))
          (insert (propertize "\n*** Left room (bookmark removed by another client)\n"
                              'face 'shadow)))))
    (let ((jabber-bookmarks-auto-add nil))
      (jabber-muc-leave jc jid))))

(defun jabber-bookmarks2--handle-event (jc from _node items)
  "Handle PubSub event notifications for bookmarks.
JC is the connection.  FROM is the event sender.  ITEMS is the
list of <item> and <retract> child elements from the event.
Legacy accounts ignore these events."
  (when (and (string= from (jabber-connection-bare-jid jc))
             (not (jabber-bookmarks--legacy-p jc)))
    (dolist (child items)
      (pcase (jabber-xml-node-name child)
        ('item
         (let ((bookmark (jabber-bookmarks2--parse-item child)))
           (when bookmark
             (jabber-bookmarks2--update-cache jc bookmark)
             (if (plist-get bookmark :autojoin)
                 (jabber-bookmarks2--maybe-join jc bookmark)
               (jabber-bookmarks2--maybe-leave jc (plist-get bookmark :jid))))))
        ('retract
         (let ((jid (jabber-xml-get-attribute child 'id)))
           (jabber-bookmarks2--remove-from-cache jc jid)
           (jabber-bookmarks2--maybe-leave jc jid)))))))

(setf (alist-get jabber-bookmarks2-xmlns jabber-pubsub-node-handlers
                 nil nil #'equal)
      #'jabber-bookmarks2--handle-event)

;;; Fetch bookmarks

;;;###autoload
(defun jabber-get-bookmarks (jc cont &optional refresh)
  "Retrieve bookmarks (if needed) and call CONT.
Arguments to CONT are JC and a list of bookmark plists.
CONT is called asynchronously.
If REFRESH is non-nil, always fetch from server and re-detect protocol."
  (let ((bookmarks (gethash (jabber-connection-bare-jid jc) jabber-bookmarks)))
    (if (and (not refresh) bookmarks)
        (run-with-timer 0 nil cont jc (when (listp bookmarks) bookmarks))
      (jabber-bookmarks--detect-and-fetch jc cont refresh))))

(defun jabber-bookmarks--prefetch (jc)
  "Populate the bookmarks cache for a new session on JC."
  (jabber-get-bookmarks jc #'ignore))

(defun jabber-bookmarks--detect-and-fetch (jc cont &optional refresh)
  "Detect bookmark protocol on JC via disco and fetch via CONT.
Query bare JID for the `#compat' feature.  If present, use XEP-0402
PubSub; otherwise fall back to XEP-0049 Private XML Storage.
When REFRESH is non-nil, re-run disco detection.
Concurrent fetches for the same account generation coalesce."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (start-gen (jabber-bookmarks--generation my-jid))
         (pending (gethash my-jid jabber-bookmarks--pending-fetches)))
    (if (and pending (eql (car pending) start-gen))
        (setcdr pending (append (cdr pending) (list cont)))
      (let* ((entry (list start-gen cont))
             (deliver
              (lambda (jc bookmarks)
                (when (eq (gethash my-jid jabber-bookmarks--pending-fetches)
                          entry)
                  (remhash my-jid jabber-bookmarks--pending-fetches))
                (let ((result
                       (if (eql start-gen
                                (jabber-bookmarks--generation my-jid))
                           bookmarks
                         (let ((c (gethash my-jid jabber-bookmarks)))
                           (when (listp c) c)))))
                  (dolist (fn (cdr entry))
                    (funcall fn jc result))))))
        (puthash my-jid entry jabber-bookmarks--pending-fetches)
        (if (and (not refresh) (jabber-bookmarks--legacy-p jc))
            (jabber-bookmarks--get-legacy jc deliver start-gen)
          (jabber-disco-get-info
           jc my-jid nil
           (lambda (jc _closure result)
             (if (and (listp result)
                      (not (eq (car result) 'error))
                      (member jabber-bookmarks2-compat-xmlns (cadr result)))
                 (jabber-bookmarks2--fetch jc deliver start-gen)
               (jabber-bookmarks--get-legacy jc deliver start-gen)))
           nil))))))

(defun jabber-bookmarks2--fetch (jc cont &optional fetch-gen)
  "Fetch bookmarks for JC via XEP-0402 PubSub.
CONT is called with JC and the bookmark plist list.
FETCH-GEN, when non-nil, guards cache writes against stale replies.
An `item-not-found' error means the node has no items yet; other
errors fall back to legacy."
  (jabber-pubsub-request
   jc nil jabber-bookmarks2-xmlns
   (lambda (jc xml-data _closure)
     (jabber-bookmarks2--handle-fetch jc xml-data cont fetch-gen))
   (lambda (jc xml-data _closure)
     (if (jabber-xml-get-children (jabber-iq-error xml-data) 'item-not-found)
         (jabber-bookmarks2--handle-fetch jc nil cont fetch-gen)
       (message "jabber-bookmarks: PubSub fetch error, falling back to legacy")
       (jabber-bookmarks--get-legacy jc cont fetch-gen)))))

(defun jabber-bookmarks2--handle-fetch (jc xml-data cont &optional fetch-gen)
  "Process a PubSub items response XML-DATA for XEP-0402 bookmarks on JC.
Parses items, updates cache when FETCH-GEN is current, and calls CONT."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (pubsub (car (jabber-xml-get-children xml-data 'pubsub)))
         (items-node (car (jabber-xml-get-children pubsub 'items)))
         (items (jabber-xml-get-children items-node 'item))
         (plists (delq nil (mapcar #'jabber-bookmarks2--parse-item items)))
         (value (or plists t)))
    (when (or (null fetch-gen)
              (eql fetch-gen (jabber-bookmarks--generation my-jid)))
      (remhash my-jid jabber-bookmarks--legacy-accounts)
      (remhash my-jid jabber-bookmarks--legacy-extras)
      (puthash my-jid value jabber-bookmarks))
    (funcall cont jc (let ((c (gethash my-jid jabber-bookmarks)))
                       (when (listp c) c)))))

(defun jabber-bookmarks--get-legacy (jc cont &optional fetch-gen)
  "Fetch bookmarks for JC via XEP-0049 Private XML Storage (legacy fallback).
Parses conference elements to plists and calls CONT.
FETCH-GEN, when non-nil, guards cache writes against stale replies."
  (jabber-private-get jc 'storage jabber-bookmarks-xmlns
                      (lambda (jc result)
                        (jabber-bookmarks--handle-legacy
                         jc result cont fetch-gen))
                      (lambda (jc _result)
                        (message "jabber-bookmarks: legacy fetch failed for %s"
                                 (jabber-connection-bare-jid jc))
                        (funcall cont jc nil))))

(defun jabber-bookmarks--handle-legacy (jc result cont &optional fetch-gen)
  "Process an XEP-0049 storage RESULT for JC.
Parse conference elements into plists, preserve non-conference
children, update cache when FETCH-GEN is current, then call CONT."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (children (when (eq (jabber-xml-node-name result) 'storage)
                     (jabber-xml-node-children result)))
         (plists (delq nil (mapcar (lambda (node)
                                     (when (eq (jabber-xml-node-name node)
                                               'conference)
                                       (jabber-parse-conference-bookmark node)))
                                   children)))
         (extras (cl-remove-if-not (lambda (node)
                                     (and (listp node)
                                          (not (eq (jabber-xml-node-name node)
                                                   'conference))))
                                   children))
         (value (or plists t)))
    (when (or (null fetch-gen)
              (eql fetch-gen (jabber-bookmarks--generation my-jid)))
      (puthash my-jid t jabber-bookmarks--legacy-accounts)
      (if extras
          (puthash my-jid extras jabber-bookmarks--legacy-extras)
        (remhash my-jid jabber-bookmarks--legacy-extras))
      (puthash my-jid value jabber-bookmarks))
    (funcall cont jc (let ((c (gethash my-jid jabber-bookmarks)))
                       (when (listp c) c)))))

(defun jabber-bookmarks--ensure-ready (jc callback &optional on-error)
  "Ensure bookmarks and protocol are loaded for JC, then call CALLBACK.
CALLBACK is called with JC once the cache is populated.
If fetching fails, call ON-ERROR with JC when non-nil."
  (if (jabber-get-bookmarks-from-cache jc)
      (funcall callback jc)
    (jabber-get-bookmarks
     jc
     (lambda (jc _bookmarks)
       (if (jabber-get-bookmarks-from-cache jc)
           (funcall callback jc)
         (when on-error
           (funcall on-error jc)))))))

;;;###autoload
(defun jabber-get-bookmarks-from-cache (jc)
  "Return cached bookmarks for JC.
If bookmarks have not yet been fetched by `jabber-get-bookmarks',
return nil."
  (gethash (jabber-connection-bare-jid jc) jabber-bookmarks))

(defun jabber-bookmarks--legacy-p (jc)
  "Return non-nil when JC is on legacy XEP-0049 bookmarks."
  (gethash (jabber-connection-bare-jid jc) jabber-bookmarks--legacy-accounts))

(defun jabber-bookmarks2--publish (jc plist &optional callback error-callback)
  "Publish a single bookmark PLIST to PubSub via JC.
CALLBACK and ERROR-CALLBACK follow `jabber-send-iq' conventions."
  (jabber-pubsub-publish jc nil jabber-bookmarks2-xmlns
                         (plist-get plist :jid)
                         (jabber-bookmarks2--build-conference plist)
                         jabber-bookmarks2--publish-options
                         callback error-callback))

(defun jabber-bookmarks2--retract (jc room-jid &optional callback error-callback)
  "Remove bookmark for ROOM-JID from PubSub via JC.
CALLBACK and ERROR-CALLBACK follow `jabber-send-iq' conventions."
  (jabber-pubsub-retract jc nil jabber-bookmarks2-xmlns room-jid
                         t callback error-callback))

(defun jabber-bookmarks--legacy-mutate (jc transform on-success on-failure)
  "Enqueue a serialized XEP-0049 bookmark mutation on JC.
TRANSFORM receives the current bookmark list and returns the new list.
ON-SUCCESS and ON-FAILURE are called with JC."
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (op (list jc transform on-success on-failure))
         (queue (gethash my-jid jabber-bookmarks--legacy-queues)))
    (if queue
        (puthash my-jid (append queue (list op))
                 jabber-bookmarks--legacy-queues)
      (puthash my-jid (list op) jabber-bookmarks--legacy-queues)
      (jabber-bookmarks--legacy-run-next my-jid))))

(defun jabber-bookmarks--legacy-run-next (my-jid)
  "Execute the head mutation in `jabber-bookmarks--legacy-queues' for MY-JID."
  (when-let* ((queue (gethash my-jid jabber-bookmarks--legacy-queues))
              (op (car queue)))
    (pcase-let ((`(,jc ,transform ,on-success ,on-failure) op))
      (let* ((current (let ((c (gethash my-jid jabber-bookmarks)))
                        (when (listp c) c)))
             (next (funcall transform current)))
        (jabber-bookmarks--bump-generation my-jid)
        (jabber-bookmarks--set-legacy
         jc next
         (lambda (jc _xml success)
           (let* ((cur-queue (gethash my-jid jabber-bookmarks--legacy-queues))
                  (still-head (eq (car cur-queue) op))
                  (has-next (and still-head (cdr cur-queue))))
             (when still-head
               (if has-next
                   (puthash my-jid has-next jabber-bookmarks--legacy-queues)
                 (remhash my-jid jabber-bookmarks--legacy-queues)))
             (unwind-protect
                 (if (and success still-head)
                     (progn
                       (puthash my-jid (or next t) jabber-bookmarks)
                       (jabber-bookmarks--bump-generation my-jid)
                       (when on-success (funcall on-success jc)))
                   (when (and (not success) on-failure)
                     (funcall on-failure jc)))
               (when has-next
                 (jabber-bookmarks--legacy-run-next my-jid))))))))))

(defun jabber-set-bookmarks (jc new-bookmarks &optional callback)
  "Set bookmarks to NEW-BOOKMARKS, a list of bookmark plists.
Diffs against cache: publishes added/changed, retracts removed.
For legacy accounts, writes via XEP-0049 Private XML Storage.
For PubSub accounts, publishes per-item and falls back to XEP-0049
if any request fails.
On success the cache is updated to NEW-BOOKMARKS.
CALLBACK, if non-nil, is called once with JC and t or nil on
success or failure."
  (unless callback (setq callback #'ignore))
  (let ((my-jid (jabber-connection-bare-jid jc)))
    (cl-labels ((finish (jc ok)
                  (when ok
                    (puthash my-jid (or new-bookmarks t) jabber-bookmarks)
                    (jabber-bookmarks--bump-generation my-jid))
                  (funcall callback jc ok))
                (write-legacy ()
                  (jabber-bookmarks--legacy-mutate
                   jc
                   (lambda (_current) new-bookmarks)
                   (lambda (jc) (funcall callback jc t))
                   (lambda (jc) (funcall callback jc nil)))))
      (if (jabber-bookmarks--legacy-p jc)
          (write-legacy)
        (let* ((old (let ((c (gethash my-jid jabber-bookmarks)))
                      (when (listp c) c)))
               (old-jids (mapcar (lambda (bm) (plist-get bm :jid)) old))
               (new-jids (mapcar (lambda (bm) (plist-get bm :jid))
                                 new-bookmarks))
               (to-retract (cl-set-difference old-jids new-jids
                                              :test #'string=))
               (pending (+ (length new-bookmarks) (length to-retract)))
               (failed nil))
          (jabber-bookmarks--bump-generation my-jid)
          (cl-flet ((settle (failure)
                      (when failure (setq failed t))
                      (when (zerop (cl-decf pending))
                        (if failed (write-legacy) (finish jc t)))))
            (if (zerop pending)
                (finish jc t)
              (dolist (bm new-bookmarks)
                (jabber-bookmarks2--publish
                 jc bm
                 (lambda (&rest _) (settle nil))
                 (lambda (&rest _) (settle t))))
              (dolist (jid to-retract)
                (jabber-bookmarks2--retract
                 jc jid
                 (lambda (&rest _) (settle nil))
                 (lambda (&rest _) (settle t)))))))))))

(defun jabber-bookmarks--set-legacy (jc bookmarks &optional callback)
  "Write BOOKMARKS via XEP-0049 Private XML Storage (legacy fallback).
BOOKMARKS is a list of plists.  Converts to XEP-0048 XML format,
preserving any non-conference XML children from the last fetch.
CALLBACK is called with JC, XML-DATA, and t on success or nil on failure."
  (unless callback (setq callback #'ignore))
  (let* ((my-jid (jabber-connection-bare-jid jc))
         (extras (gethash my-jid jabber-bookmarks--legacy-extras))
         (xml-elems
          (mapcar (lambda (bm)
                    `(conference ((jid . ,(plist-get bm :jid))
                                  ,@(when (plist-get bm :name)
                                      `((name . ,(plist-get bm :name))))
                                  (autojoin . ,(if (plist-get bm :autojoin)
                                                   "1" "0")))
                                 ,@(when (plist-get bm :nick)
                                     `((nick () ,(plist-get bm :nick))))
                                 ,@(when (plist-get bm :password)
                                     `((password () ,(plist-get bm :password))))))
                  bookmarks)))
    (jabber-private-set
     jc
     `(storage ((xmlns . ,jabber-bookmarks-xmlns)) ,@xml-elems ,@extras)
     callback t
     (lambda (jc xml-data _closure)
       (message "jabber-bookmarks: legacy write failed for %s"
                (jabber-connection-bare-jid jc))
       (funcall callback jc xml-data nil))
     nil)))

;;; Bookmark editor

(defvar jabber-bookmarks-edit-map)
(defvar jabber-bookmarks-mode-map)

;; Newer popup revisions generate these launchers at first initialization.
(declare-function jabber-bookmarks-edit-map-popup "jabber-bookmarks" () t)

(unless (boundp 'jabber-bookmarks-edit-map)
  (keymap-popup-define jabber-bookmarks-edit-map
    "Edit bookmark at point."
    :description (lambda ()
                   (format "Edit: %s"
                           (propertize (or (tabulated-list-get-id) "(none)")
                                       'face 'font-lock-constant-face)))
    :group "Edit"
    "a" ("Toggle autojoin" jabber-bookmarks-toggle-autojoin)
    "n" ("Change nick" jabber-bookmarks-set-nick)
    "N" ("Change name" jabber-bookmarks-set-name)
    "p" ("Change password" jabber-bookmarks-set-password)))

(defun jabber-bookmarks--edit-menu ()
  "Show bookmark edit menu."
  (interactive)
  (keymap-popup jabber-bookmarks-edit-map))

(unless (boundp 'jabber-bookmarks-mode-map)
  (defvar-keymap jabber-bookmarks-mode-map
    :doc "Bookmarks commands."
    :parent tabulated-list-mode-map
    "h" #'jabber-bookmarks-menu
    "?" #'jabber-bookmarks-menu
    "a" #'jabber-bookmarks-add
    "d" #'jabber-bookmarks-delete
    "t" #'jabber-bookmarks-toggle-autojoin
    "e" #'jabber-bookmarks--edit-menu
    "g" #'revert-buffer)

  (keymap-popup-annotate jabber-bookmarks-mode-map
    :group "Bookmark"
    jabber-bookmarks-add "Add bookmark"
    jabber-bookmarks-delete "Delete bookmark"
    jabber-bookmarks-toggle-autojoin "Toggle autojoin"
    jabber-bookmarks--edit-menu "Edit bookmark"
    revert-buffer "Refresh"))

(defun jabber-bookmarks--column-format ()
  "Compute `tabulated-list-format' based on window width."
  (let* ((w (max 0 (- (window-width) (* 5 2)))) ; subtract padding (5 cols * 2)
         (jid-w (max 20 (floor (* w 0.35))))
         (name-w (max 12 (floor (* w 0.20))))
         (autojoin-w (max 8 (floor (* w 0.10))))
         (nick-w (max 12 (floor (* w 0.20))))
         (password-w (max 8 (- w jid-w name-w autojoin-w nick-w))))
    (vector (list "JID" jid-w t)
            (list "Name" name-w t)
            (list "Autojoin" autojoin-w t)
            (list "Nick" nick-w t)
            (list "Password" password-w t))))

(define-derived-mode jabber-bookmarks-mode tabulated-list-mode "Bookmarks"
  "Major mode for displaying XMPP bookmarks."
  (setq tabulated-list-format (jabber-bookmarks--column-format))
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header)
  (setq tabulated-list-entries #'jabber-bookmarks--entries)
  (add-hook 'tabulated-list-revert-hook #'jabber-bookmarks--revert nil t))

(defun jabber-bookmarks--entries ()
  "Build tabulated-list entries from the bookmark cache."
  (let ((cache (jabber-get-bookmarks-from-cache jabber-buffer-connection)))
    (when (listp cache)
      (mapcar (lambda (bm)
                (list (plist-get bm :jid)
                      (vector (or (plist-get bm :jid) "")
                              (or (plist-get bm :name) "")
                              (if (plist-get bm :autojoin) "true" "false")
                              (or (plist-get bm :nick) "")
                              (if (plist-get bm :password) "***" ""))))
              cache))))

(defun jabber-bookmarks--revert ()
  "Re-fetch bookmarks from server before reverting."
  (jabber-get-bookmarks
   jabber-buffer-connection
   (lambda (_jc _bookmarks)
     (jabber-bookmarks--refresh-buffer))
   t))

;;;###autoload
(defun jabber-edit-bookmarks (jc)
  "Display bookmarks in a tabulated list.
JC is the Jabber connection."
  (interactive (list (jabber-read-account)))
  (jabber-get-bookmarks jc #'jabber-bookmarks--show-editor t))

(defun jabber-bookmarks--show-editor (jc _bookmarks)
  "Populate the bookmark editor buffer.
JC is the Jabber connection."
  (with-current-buffer (get-buffer-create "*jabber-bookmarks*")
    (jabber-bookmarks-mode)
    (setq jabber-buffer-connection jc)
    (tabulated-list-print t)
    (switch-to-buffer (current-buffer))))

;;; Direct commands

(defun jabber-bookmarks--get-bookmark-at-point ()
  "Return the bookmark plist for the entry at point, or nil."
  (when-let* ((jid (tabulated-list-get-id)))
    (let ((cache (jabber-get-bookmarks-from-cache jabber-buffer-connection)))
      (when (listp cache)
        (cl-find jid cache
                 :key (lambda (bm) (plist-get bm :jid))
                 :test #'string=)))))

(defun jabber-bookmarks-add (jid)
  "Add a bookmark for JID with autojoin enabled."
  (interactive "sRoom JID: ")
  (jabber-bookmarks--publish-one jabber-buffer-connection jid))

(defun jabber-bookmarks-auto-add-maybe (jc jid nick)
  "Bookmark JID with NICK if `jabber-bookmarks-auto-add' is enabled.
Does nothing if JID is already bookmarked.  JC is the connection."
  (when jabber-bookmarks-auto-add
    (jabber-bookmarks--ensure-ready
     jc
     (lambda (jc)
       (let ((cache (jabber-get-bookmarks-from-cache jc)))
         (unless (and (listp cache)
                      (cl-find jid cache
                               :key (lambda (bm) (plist-get bm :jid))
                               :test #'string=))
           (jabber-bookmarks--publish-one jc jid nick)))))))

(defun jabber-bookmarks--publish-one (jc jid &optional nick)
  "Publish a bookmark for JID via JC.
NICK, if non-nil, is stored in the bookmark."
  (jabber-bookmarks--ensure-ready
   jc
   (lambda (jc)
     (let* ((plist (list :jid jid :autojoin t
                         :nick (or nick (jabber-muc-nickname jid jc))))
            (on-success (lambda (jc)
                          (jabber-bookmarks2--maybe-join jc plist)
                          (jabber-bookmarks--refresh-buffer)
                          (message "Bookmark added: %s" jid)))
            (on-failure (lambda (_jc)
                          (jabber-bookmarks--refresh-buffer)
                          (message "Failed to add bookmark: %s" jid))))
       (if (jabber-bookmarks--legacy-p jc)
           (jabber-bookmarks--legacy-mutate
            jc
            (lambda (bookmarks)
              (jabber-bookmarks--plist-upsert bookmarks plist))
            on-success on-failure)
         (jabber-bookmarks--bump-generation (jabber-connection-bare-jid jc))
         (jabber-bookmarks2--publish
          jc plist
          (lambda (jc _xml _closure)
            (jabber-bookmarks2--update-cache jc plist)
            (funcall on-success jc))
          (lambda (jc _xml _closure)
            (funcall on-failure jc))))))
   (lambda (_jc)
     (message "Failed to add bookmark: %s" jid))))

(defun jabber-bookmarks--retract-one (jc jid)
  "Remove bookmark for JID via JC."
  (jabber-bookmarks--ensure-ready
   jc
   (lambda (jc)
     (let ((on-success (lambda (_jc)
                         (jabber-bookmarks--refresh-buffer)
                         (message "Bookmark removed: %s" jid)))
           (on-failure (lambda (_jc)
                         (jabber-bookmarks--refresh-buffer)
                         (message "Failed to remove bookmark: %s" jid))))
       (if (jabber-bookmarks--legacy-p jc)
           (jabber-bookmarks--legacy-mutate
            jc
            (lambda (bookmarks)
              (jabber-bookmarks--plist-remove bookmarks jid))
            on-success on-failure)
         (jabber-bookmarks--bump-generation (jabber-connection-bare-jid jc))
         (jabber-bookmarks2--retract
          jc jid
          (lambda (jc _xml _closure)
            (jabber-bookmarks2--remove-from-cache jc jid)
            (funcall on-success jc))
          (lambda (jc _xml _closure)
            (funcall on-failure jc))))))
   (lambda (_jc)
     (message "Failed to remove bookmark: %s" jid))))

(defun jabber-bookmarks-delete ()
  "Delete the bookmark at point."
  (interactive)
  (let ((jid (tabulated-list-get-id))
        (jc jabber-buffer-connection))
    (unless jid (user-error "No bookmark at point"))
    (when (yes-or-no-p (format "Delete bookmark %s? " jid))
      (jabber-bookmarks--retract-one jc jid))))

(defun jabber-bookmarks-toggle-autojoin ()
  "Toggle autojoin for the bookmark at point."
  (interactive)
  (let ((bm (jabber-bookmarks--get-bookmark-at-point)))
    (unless bm (user-error "No bookmark at point"))
    (let* ((jid (plist-get bm :jid))
           (new-autojoin (not (plist-get bm :autojoin)))
           (new-plist (plist-put (copy-sequence bm) :autojoin new-autojoin))
           (jc jabber-buffer-connection)
           (on-success (lambda (jc)
                         (if new-autojoin
                             (jabber-bookmarks2--maybe-join jc new-plist)
                           (jabber-bookmarks2--maybe-leave jc jid))
                         (jabber-bookmarks--refresh-buffer)
                         (message "%s autojoin %s" jid
                                  (if new-autojoin "on" "off"))))
           (on-failure (lambda (_jc)
                         (jabber-bookmarks--refresh-buffer)
                         (message "Failed to toggle autojoin for %s" jid))))
      (if (jabber-bookmarks--legacy-p jc)
          (jabber-bookmarks--legacy-mutate
           jc
           (lambda (bookmarks)
             (jabber-bookmarks--plist-set-field
              bookmarks jid bm :autojoin new-autojoin))
           on-success on-failure)
        (jabber-bookmarks--bump-generation (jabber-connection-bare-jid jc))
        (jabber-bookmarks2--publish
         jc new-plist
         (lambda (jc _xml _closure)
           (jabber-bookmarks2--update-cache jc new-plist)
           (funcall on-success jc))
         (lambda (jc _xml _closure)
           (funcall on-failure jc)))))))

(defun jabber-bookmarks--refresh-buffer ()
  "Refresh the bookmarks buffer if it exists."
  (when-let* ((buf (get-buffer "*jabber-bookmarks*")))
    (with-current-buffer buf
      (setq tabulated-list-format (jabber-bookmarks--column-format))
      (tabulated-list-init-header)
      (tabulated-list-print t))))

;;; Transient editor

(defun jabber-bookmarks-set-nick ()
  "Change nick for the bookmark at point."
  (interactive)
  (jabber-bookmarks--set-field :nick "Nick"))

(defun jabber-bookmarks-set-name ()
  "Change name for the bookmark at point."
  (interactive)
  (jabber-bookmarks--set-field :name "Name"))

(defun jabber-bookmarks-set-password ()
  "Change password for the bookmark at point."
  (interactive)
  (jabber-bookmarks--set-field :password "Password"))

(defun jabber-bookmarks--set-field (key prompt)
  "Set field KEY of bookmark at point, prompting with PROMPT."
  (let ((bm (jabber-bookmarks--get-bookmark-at-point)))
    (unless bm (user-error "No bookmark at point"))
    (let* ((old (or (plist-get bm key) ""))
           (new (read-string (format "%s: " prompt) old))
           (new-val (unless (string-empty-p new) new))
           (new-plist (plist-put (copy-sequence bm) key new-val))
           (jc jabber-buffer-connection)
           (jid (plist-get bm :jid))
           (on-success (lambda (_jc)
                         (jabber-bookmarks--refresh-buffer)
                         (message "%s %s set to %s" jid prompt
                                  (or new-val "(empty)"))))
           (on-failure (lambda (_jc)
                         (jabber-bookmarks--refresh-buffer)
                         (message "Failed to set %s for %s" prompt jid))))
      (if (jabber-bookmarks--legacy-p jc)
          (jabber-bookmarks--legacy-mutate
           jc
           (lambda (bookmarks)
             (jabber-bookmarks--plist-set-field
              bookmarks jid bm key new-val))
           on-success on-failure)
        (jabber-bookmarks--bump-generation (jabber-connection-bare-jid jc))
        (jabber-bookmarks2--publish
         jc new-plist
         (lambda (jc _xml _closure)
           (jabber-bookmarks2--update-cache jc new-plist)
           (funcall on-success jc))
         (lambda (jc _xml _closure)
           (funcall on-failure jc)))))))

(defun jabber-bookmarks-edit ()
  "Edit bookmark at point."
  (interactive)
  (keymap-popup jabber-bookmarks-edit-map))

(defun jabber-bookmarks-menu ()
  "Show bookmarks commands."
  (interactive)
  (keymap-popup jabber-bookmarks-mode-map))

;;; Disconnect cleanup

(defun jabber-bookmarks--reset-connection (jc)
  "Clear bookmark caches and pending state for connection JC."
  (let ((my-jid (jabber-connection-bare-jid jc)))
    (remhash my-jid jabber-bookmarks)
    (remhash my-jid jabber-bookmarks--legacy-accounts)
    (remhash my-jid jabber-bookmarks--legacy-extras)
    (remhash my-jid jabber-bookmarks--pending-fetches)
    (remhash my-jid jabber-bookmarks--legacy-queues)
    (jabber-bookmarks--bump-generation my-jid)))

(defun jabber-bookmarks--on-disconnect ()
  "Pre-disconnect hook.  Clear bookmark caches."
  (clrhash jabber-bookmarks)
  (clrhash jabber-bookmarks--legacy-accounts)
  (clrhash jabber-bookmarks--legacy-extras)
  (clrhash jabber-bookmarks--pending-fetches)
  (clrhash jabber-bookmarks--legacy-queues)
  (clrhash jabber-bookmarks--generations))

(add-hook 'jabber-pre-disconnect-hook #'jabber-bookmarks--on-disconnect)
(add-hook 'jabber-lifecycle-session-reset-functions
          #'jabber-bookmarks--reset-connection)
(add-hook 'jabber-lifecycle-session-bootstrap-functions
          #'jabber-bookmarks--prefetch 10)

(provide 'jabber-bookmarks)

;;; jabber-bookmarks.el ends here
