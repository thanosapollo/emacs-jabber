;;; jabber-test-bookmarks.el --- Tests for jabber-bookmarks  -*- lexical-binding: t; -*-

;;; Commentary:

;; XEP-0048/XEP-0402 bookmark storage and retrieval.

;;; Code:

(require 'ert)

;; Pre-define variables that other modules expect at load time:
(defvar jabber-body-printers nil)
(defvar jabber-message-chain nil)
(defvar jabber-presence-chain nil)
(defvar jabber-iq-chain nil)
(defvar jabber-jid-obarray (make-vector 127 0))

(require 'jabber-bookmarks)

;;; Group 1: Parse XEP-0402 items

(ert-deftest jabber-test-bookmarks-parse-full ()
  "Parse conference item with all fields."
  (let* ((item '(item ((id . "room@conference.example.com"))
                      (conference ((xmlns . "urn:xmpp:bookmarks:1")
                                   (name . "The Room")
                                   (autojoin . "true"))
                                  (nick () "MyNick")
                                  (password () "secret"))))
         (result (jabber-bookmarks2--parse-item item)))
    (should (string= (plist-get result :jid) "room@conference.example.com"))
    (should (string= (plist-get result :name) "The Room"))
    (should (plist-get result :autojoin))
    (should (string= (plist-get result :nick) "MyNick"))
    (should (string= (plist-get result :password) "secret"))))

(ert-deftest jabber-test-bookmarks-parse-minimal ()
  "Parse conference item with only JID (no name, nick, password)."
  (let* ((item '(item ((id . "room@conference.example.com"))
                      (conference ((xmlns . "urn:xmpp:bookmarks:1")))))
         (result (jabber-bookmarks2--parse-item item)))
    (should (string= (plist-get result :jid) "room@conference.example.com"))
    (should-not (plist-get result :name))
    (should-not (plist-get result :autojoin))
    (should-not (plist-get result :nick))
    (should-not (plist-get result :password))))

(ert-deftest jabber-test-bookmarks-parse-autojoin-variants ()
  "Parse autojoin attribute: \"true\", \"1\", and absent."
  (let ((make-item (lambda (val)
                     `(item ((id . "r@c.example.com"))
                            (conference ((xmlns . "urn:xmpp:bookmarks:1")
                                         ,@(when val `((autojoin . ,val)))))))))
    (should (plist-get (jabber-bookmarks2--parse-item
                        (funcall make-item "true"))
                       :autojoin))
    (should (plist-get (jabber-bookmarks2--parse-item
                        (funcall make-item "1"))
                       :autojoin))
    (should-not (plist-get (jabber-bookmarks2--parse-item
                            (funcall make-item nil))
                           :autojoin))
    (should-not (plist-get (jabber-bookmarks2--parse-item
                            (funcall make-item "false"))
                           :autojoin))))

(ert-deftest jabber-test-bookmarks-parse-no-conference ()
  "Return nil when item has no <conference> child."
  (let ((item '(item ((id . "room@conference.example.com"))
                     (something-else ()))))
    (should-not (jabber-bookmarks2--parse-item item))))

(ert-deftest jabber-test-bookmarks-parse-preserves-extensions ()
  "Parse and keep the XEP-0402 <extensions/> element."
  (let* ((extensions '(extensions ()
                                  (group ((xmlns . "xmpp:prosody.im/bookmarks")
                                          (name . "work")))))
         (item `(item ((id . "room@conference.example.com"))
                      (conference ((xmlns . "urn:xmpp:bookmarks:1"))
                                  ,extensions)))
         (result (jabber-bookmarks2--parse-item item)))
    (should (equal extensions (plist-get result :extensions)))))

;;; Group 2: Build conference XML

(ert-deftest jabber-test-bookmarks-build-full ()
  "Build conference element with all fields."
  (let ((elem (jabber-bookmarks2--build-conference
               '(:jid "room@c.example.com"
                      :name "Room" :autojoin t :nick "Me" :password "pw"))))
    (should (eq (car elem) 'conference))
    (should (string= (cdr (assq 'xmlns (cadr elem)))
                     "urn:xmpp:bookmarks:1"))
    (should (string= (cdr (assq 'name (cadr elem))) "Room"))
    (should (string= (cdr (assq 'autojoin (cadr elem))) "true"))
    ;; Check nick child
    (let ((nick (car (jabber-xml-get-children elem 'nick))))
      (should nick)
      (should (string= (car (jabber-xml-node-children nick)) "Me")))
    ;; Check password child
    (let ((pw (car (jabber-xml-get-children elem 'password))))
      (should pw)
      (should (string= (car (jabber-xml-node-children pw)) "pw")))))

(ert-deftest jabber-test-bookmarks-build-minimal ()
  "Build conference element with JID only."
  (let ((elem (jabber-bookmarks2--build-conference
               '(:jid "room@c.example.com"))))
    (should (eq (car elem) 'conference))
    (should (string= (cdr (assq 'xmlns (cadr elem)))
                     "urn:xmpp:bookmarks:1"))
    (should-not (assq 'name (cadr elem)))
    (should-not (assq 'autojoin (cadr elem)))
    (should-not (jabber-xml-get-children elem 'nick))
    (should-not (jabber-xml-get-children elem 'password))))

(ert-deftest jabber-test-bookmarks-build-autojoin-false ()
  "Autojoin nil omits the attribute entirely."
  (let ((elem (jabber-bookmarks2--build-conference
               '(:jid "r@c.example.com" :autojoin nil))))
    (should-not (assq 'autojoin (cadr elem)))))

(ert-deftest jabber-test-bookmarks-build-preserves-extensions ()
  "Build native bookmark XML with the original <extensions/> element."
  (let* ((extensions '(extensions ()
                                  (group ((xmlns . "xmpp:prosody.im/bookmarks")
                                          (name . "work")))))
         (elem (jabber-bookmarks2--build-conference
                (list :jid "room@c.example.com"
                      :extensions extensions))))
    (should (equal extensions
                   (car (jabber-xml-get-children elem 'extensions))))))

(ert-deftest jabber-test-bookmarks-roundtrip ()
  "Build then parse returns equivalent plist."
  (let* ((original '(:jid "room@c.example.com"
			  :name "Room" :autojoin t :nick "Me" :password "pw"))
         (elem (jabber-bookmarks2--build-conference original))
         (item `(item ((id . "room@c.example.com")) ,elem))
         (parsed (jabber-bookmarks2--parse-item item)))
    (should (string= (plist-get parsed :jid) "room@c.example.com"))
    (should (string= (plist-get parsed :name) "Room"))
    (should (plist-get parsed :autojoin))
    (should (string= (plist-get parsed :nick) "Me"))
    (should (string= (plist-get parsed :password) "pw"))))

(ert-deftest jabber-test-bookmarks-roundtrip-preserves-extensions ()
  "Build then parse keeps unknown native bookmark extensions."
  (let* ((extensions '(extensions ()
                                  (private ((xmlns . "urn:example:private")
                                            (value . "1")))))
         (original (list :jid "room@c.example.com"
                         :name "Room"
                         :extensions extensions))
         (elem (jabber-bookmarks2--build-conference original))
         (item `(item ((id . "room@c.example.com")) ,elem))
         (parsed (jabber-bookmarks2--parse-item item)))
    (should (equal extensions (plist-get parsed :extensions)))))

;;; Group 3: Parse XEP-0048 items (regression)

(ert-deftest jabber-bookmarks-test-parse-0048 ()
  "Verify jabber-parse-conference-bookmark still works for XEP-0048."
  (let* ((node '(conference ((jid . "room@conference.example.com")
                             (name . "Old Room")
                             (autojoin . "true"))
                            (nick () "OldNick")
                            (password () "oldpw")))
         (result (jabber-parse-conference-bookmark node)))
    (should (string= (plist-get result :jid) "room@conference.example.com"))
    (should (string= (plist-get result :name) "Old Room"))
    (should (plist-get result :autojoin))
    (should (string= (plist-get result :nick) "OldNick"))
    (should (string= (plist-get result :password) "oldpw"))))

(ert-deftest jabber-bookmarks-test-parse-0048-minimal ()
  "XEP-0048 conference with no optional fields."
  (let* ((node '(conference ((jid . "room@conference.example.com"))))
         (result (jabber-parse-conference-bookmark node)))
    (should (string= (plist-get result :jid) "room@conference.example.com"))
    (should-not (plist-get result :autojoin))
    (should-not (plist-get result :nick))))

(ert-deftest jabber-bookmarks-test-parse-non-conference ()
  "jabber-parse-conference-bookmark returns nil for non-conference nodes."
  (should-not (jabber-parse-conference-bookmark
               '(url ((url . "http://example.com") (name . "Test"))))))

;;; Group 4: Fetch and cache

(defun jabber-bookmarks-test--fake-jc ()
  "Create a fake connection symbol with bare JID."
  (let ((jc (gensym "test-jc-")))
    (put jc :state-data '(:username "user" :server "example.com"))
    jc))

(defun jabber-bookmarks-test--bare-jid (jc)
  "Return bare JID for fake JC."
  (let ((data (get jc :state-data)))
    (concat (plist-get data :username) "@" (plist-get data :server))))

(ert-deftest jabber-test-bookmarks-handle-fetch ()
  "PubSub response is parsed into plists and cached."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc))
        (result nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (jabber-bookmarks2--handle-fetch
       jc
       `(iq ((type . "result"))
            (pubsub ((xmlns . ,jabber-pubsub-xmlns))
                    (items ((node . ,jabber-bookmarks2-xmlns))
                           (item ((id . "room1@c.example.com"))
                                 (conference ((xmlns . ,jabber-bookmarks2-xmlns)
                                              (name . "Room 1")
                                              (autojoin . "true"))
                                             (nick () "Me")))
                           (item ((id . "room2@c.example.com"))
                                 (conference ((xmlns . ,jabber-bookmarks2-xmlns)))))))
       (lambda (_jc bookmarks) (setq result bookmarks))))
    ;; Two bookmarks parsed
    (should (= 2 (length result)))
    (should (string= (plist-get (nth 0 result) :jid) "room1@c.example.com"))
    (should (plist-get (nth 0 result) :autojoin))
    (should (string= (plist-get (nth 0 result) :nick) "Me"))
    (should (string= (plist-get (nth 1 result) :jid) "room2@c.example.com"))
    ;; Cached
    (let ((cached (gethash "user@example.com" jabber-bookmarks)))
      (should (listp cached))
      (should (= 2 (length cached))))))

(ert-deftest jabber-test-bookmarks-handle-fetch-empty ()
  "Empty PubSub response caches t."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc))
        (result 'not-called))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (jabber-bookmarks2--handle-fetch
       jc
       `(iq ((type . "result"))
            (pubsub ((xmlns . ,jabber-pubsub-xmlns))
                    (items ((node . ,jabber-bookmarks2-xmlns)))))
       (lambda (_jc bookmarks) (setq result bookmarks))))
    (should (null result))
    (should (eq t (gethash "user@example.com" jabber-bookmarks)))))

(ert-deftest jabber-bookmarks-test-handle-legacy ()
  "XEP-0049 storage response is parsed to plists and cached."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc))
        (result nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (jabber-bookmarks--handle-legacy
       jc
       '(storage ((xmlns . "storage:bookmarks"))
                 (conference ((jid . "room@c.example.com")
                              (name . "Room")
                              (autojoin . "1"))
                             (nick () "Nick"))
                 (url ((url . "http://example.com") (name . "Site"))))
       (lambda (_jc bookmarks) (setq result bookmarks))))
    ;; Only conference is kept (url is discarded)
    (should (= 1 (length result)))
    (should (string= (plist-get (car result) :jid) "room@c.example.com"))
    (should (string= (plist-get (car result) :nick) "Nick"))))

(ert-deftest jabber-bookmarks-test-get-uses-cache ()
  "jabber-get-bookmarks returns cached data without fetching."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc))
        (result nil)
        (fetched nil))
    (puthash "user@example.com"
             (list '(:jid "cached@c.example.com" :name "Cached"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j)))
              ((symbol-function 'jabber-bookmarks--detect-and-fetch)
               (lambda (&rest _) (setq fetched t)))
              ((symbol-function 'run-with-timer)
               (lambda (_delay _repeat fn &rest args) (apply fn args))))
      (jabber-get-bookmarks jc (lambda (_jc bms) (setq result bms)))
      (should-not fetched)
      (should (= 1 (length result)))
      (should (string= (plist-get (car result) :jid) "cached@c.example.com")))))

(ert-deftest jabber-bookmarks-test-get-conference-data-from-cache ()
  "jabber-get-conference-data-internal finds by JID in plist cache."
  (let ((cache '((:jid "room1@c.example.com" :name "Room 1" :nick "A")
                 (:jid "room2@c.example.com" :name "Room 2" :nick "B"))))
    (should (string= (jabber-get-conference-data-internal
                      cache "room2@c.example.com" :nick)
                     "B"))
    (should (string= (plist-get
                      (jabber-get-conference-data-internal
                       cache "room1@c.example.com" nil)
                      :name)
                     "Room 1"))
    (should-not (jabber-get-conference-data-internal
                 cache "unknown@c.example.com" nil))))

;;; Group 5: Publish and retract IQ structure

(defvar jabber-bookmarks-test--iq-calls nil
  "List of captured jabber-send-iq calls.")

(defmacro jabber-bookmarks-test-with-mock-iq (&rest body)
  "Execute BODY with `jabber-send-iq' mocked to capture calls."
  `(let ((jabber-bookmarks-test--iq-calls nil))
     (cl-letf (((symbol-function 'jabber-send-iq)
                (lambda (jc to type query
                            &optional success-cb _success-data error-cb _error-data
                            &rest _)
                  (push (list :jc jc :to to :type type :query query
                              :success-cb success-cb :error-cb error-cb)
                        jabber-bookmarks-test--iq-calls))))
       ,@body)))

(ert-deftest jabber-test-bookmarks-publish-iq ()
  "Publish sends correct PubSub IQ with publish-options."
  (jabber-bookmarks-test-with-mock-iq
   (jabber-bookmarks2--publish
    'fake-jc '(:jid "room@c.example.com" :name "Room" :autojoin t :nick "Me"))
   (should (= 1 (length jabber-bookmarks-test--iq-calls)))
   (let* ((call (car jabber-bookmarks-test--iq-calls))
          (query (plist-get call :query))
          (publish (nth 2 query))
          (item (nth 2 publish)))
     (should (eq (car query) 'pubsub))
     (should (eq (car publish) 'publish))
     (should (string= (cdr (assq 'node (cadr publish)))
                      jabber-bookmarks2-xmlns))
     (should (string= (cdr (assq 'id (cadr item)))
                      "room@c.example.com"))
     ;; Has publish-options
     (let ((pub-opts (cl-find 'publish-options (cddr query) :key #'car)))
       (should pub-opts)))))

(ert-deftest jabber-test-bookmarks-retract-iq ()
  "Retract sends correct PubSub IQ with notify."
  (jabber-bookmarks-test-with-mock-iq
   (jabber-bookmarks2--retract 'fake-jc "room@c.example.com")
   (should (= 1 (length jabber-bookmarks-test--iq-calls)))
   (let* ((call (car jabber-bookmarks-test--iq-calls))
          (query (plist-get call :query))
          (retract (nth 2 query))
          (item (nth 2 retract)))
     (should (string= (cdr (assq 'notify (cadr retract))) "true"))
     (should (string= (cdr (assq 'id (cadr item)))
                      "room@c.example.com")))))

;;; Group 6: set-bookmarks diff logic

(ert-deftest jabber-bookmarks-test-set-publishes-and-retracts ()
  "set-bookmarks publishes new/changed and retracts removed."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (published nil)
        (retracted nil)
        (cb-result nil))
    ;; Old cache: room1 and room2
    (puthash "user@example.com"
             '((:jid "room1@c.example.com" :name "Room 1")
               (:jid "room2@c.example.com" :name "Room 2"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (jc plist &optional cb _ecb)
                 (push (plist-get plist :jid) published)
                 (when cb (funcall cb jc nil nil))))
              ((symbol-function 'jabber-bookmarks2--retract)
               (lambda (jc jid &optional cb _ecb)
                 (push jid retracted)
                 (when cb (funcall cb jc nil nil)))))
      ;; New: keep room1, add room3, drop room2
      (jabber-set-bookmarks
       'fake-jc
       '((:jid "room1@c.example.com" :name "Room 1")
         (:jid "room3@c.example.com" :name "Room 3"))
       (lambda (_jc ok) (setq cb-result ok))))
    (should (member "room1@c.example.com" published))
    (should (member "room3@c.example.com" published))
    (should (equal retracted '("room2@c.example.com")))
    (should cb-result)))

(ert-deftest jabber-bookmarks-test-set-empty-to-empty ()
  "set-bookmarks with no old and no new succeeds immediately."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (cb-result nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com")))
      (jabber-set-bookmarks
       'fake-jc nil
       (lambda (_jc ok) (setq cb-result ok))))
    (should cb-result)))

(ert-deftest jabber-bookmarks-test-set-falls-back-on-error ()
  "set-bookmarks falls back to XEP-0049 on PubSub error."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (legacy-called nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (jc _plist &optional _cb ecb)
                 ;; Simulate PubSub error
                 (when ecb (funcall ecb jc nil nil))))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (_jc _bms &optional _cb)
                 (setq legacy-called t))))
      (jabber-set-bookmarks
       'fake-jc
       '((:jid "room@c.example.com" :name "Room"))
       #'ignore))
    (should legacy-called)))

;;; Group 7: Event handler (live sync)

(ert-deftest jabber-test-bookmarks-event-item-autojoin ()
  "New item with autojoin=true updates cache and joins."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (joined nil))
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-join)
               (lambda (_jc group _nick &optional _popup)
                 (push group joined)))
              ((symbol-function 'fsm-get-state-data)
               (lambda (_jc) '(:username "user"))))
      (jabber-bookmarks2--handle-event
       'fake-jc "user@example.com" nil
       `((item ((id . "room@c.example.com"))
               (conference ((xmlns . ,jabber-bookmarks2-xmlns)
                            (autojoin . "true"))
                           (nick () "Me"))))))
    (should (member "room@c.example.com" joined))
    (let ((cached (gethash "user@example.com" jabber-bookmarks)))
      (should (= 1 (length cached)))
      (should (string= (plist-get (car cached) :jid) "room@c.example.com")))))

(ert-deftest jabber-test-bookmarks-event-ignores-foreign-sender ()
  "A foreign bare JID cannot inject bookmark changes."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        joined)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_jc) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc-join)
               (lambda (&rest args) (setq joined args))))
      (jabber-bookmarks2--handle-event
       'fake-jc "attacker@example.net" jabber-bookmarks2-xmlns
       `((item ((id . "room@c.example.com"))
               (conference ((xmlns . ,jabber-bookmarks2-xmlns)
                            (autojoin . "true")))))))
    (should-not joined)
    (should-not (gethash "user@example.com" jabber-bookmarks))))

(ert-deftest jabber-test-bookmarks-event-item-no-autojoin-leaves ()
  "Item without autojoin leaves if currently joined."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (left nil))
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :autojoin t))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) t))
              ((symbol-function 'jabber-muc-get-buffer)
               (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-leave)
               (lambda (_jc group) (push group left))))
      (jabber-bookmarks2--handle-event
       'fake-jc "user@example.com" nil
       `((item ((id . "room@c.example.com"))
               (conference ((xmlns . ,jabber-bookmarks2-xmlns)))))))
    (should (member "room@c.example.com" left))))

(ert-deftest jabber-test-bookmarks-event-retract ()
  "Retract removes from cache and leaves."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (left nil))
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Room"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) t))
              ((symbol-function 'jabber-muc-get-buffer)
               (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-leave)
               (lambda (_jc group) (push group left))))
      (jabber-bookmarks2--handle-event
       'fake-jc "user@example.com" nil
       '((retract ((id . "room@c.example.com"))))))
    (should (member "room@c.example.com" left))
    ;; Cache should be t (empty)
    (should (eq t (gethash "user@example.com" jabber-bookmarks)))))

(ert-deftest jabber-test-bookmarks-event-already-joined-skips ()
  "Item with autojoin for already-joined room does not re-join."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (join-count 0))
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) t))
              ((symbol-function 'jabber-muc-join)
               (lambda (&rest _) (cl-incf join-count))))
      (jabber-bookmarks2--handle-event
       'fake-jc "user@example.com" nil
       `((item ((id . "room@c.example.com"))
               (conference ((xmlns . ,jabber-bookmarks2-xmlns)
                            (autojoin . "true")))))))
    (should (= 0 join-count))))

(ert-deftest jabber-test-bookmarks-event-retract-not-joined-skips ()
  "Retract for not-joined room only updates cache."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (leave-count 0))
    (puthash "user@example.com"
             '((:jid "room@c.example.com"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-leave)
               (lambda (&rest _) (cl-incf leave-count))))
      (jabber-bookmarks2--handle-event
       'fake-jc "user@example.com" nil
       '((retract ((id . "room@c.example.com"))))))
    (should (= 0 leave-count))
    (should (eq t (gethash "user@example.com" jabber-bookmarks)))))

;;; Group 8: Cache management

(ert-deftest jabber-test-bookmarks-update-cache-new ()
  "Update cache adds a new bookmark."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com")))
      (jabber-bookmarks2--update-cache
       'fake-jc '(:jid "room@c.example.com" :name "Room")))
    (let ((cached (gethash "user@example.com" jabber-bookmarks)))
      (should (= 1 (length cached)))
      (should (string= (plist-get (car cached) :jid) "room@c.example.com")))))

(ert-deftest jabber-test-bookmarks-update-cache-replace ()
  "Update cache replaces existing entry with same JID."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Old"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com")))
      (jabber-bookmarks2--update-cache
       'fake-jc '(:jid "room@c.example.com" :name "New")))
    (let ((cached (gethash "user@example.com" jabber-bookmarks)))
      (should (= 1 (length cached)))
      (should (string= (plist-get (car cached) :name) "New")))))

(ert-deftest jabber-test-bookmarks-remove-from-cache ()
  "Remove from cache drops the entry."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com"
             '((:jid "room1@c.example.com") (:jid "room2@c.example.com"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com")))
      (jabber-bookmarks2--remove-from-cache 'fake-jc "room1@c.example.com"))
    (let ((cached (gethash "user@example.com" jabber-bookmarks)))
      (should (= 1 (length cached)))
      (should (string= (plist-get (car cached) :jid) "room2@c.example.com")))))

(ert-deftest jabber-test-bookmarks-remove-last-caches-t ()
  "Removing the last bookmark caches t."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com"
             '((:jid "room@c.example.com"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com")))
      (jabber-bookmarks2--remove-from-cache 'fake-jc "room@c.example.com"))
    (should (eq t (gethash "user@example.com" jabber-bookmarks)))))

;;; Group 9: Tabulated-list entries

(ert-deftest jabber-bookmarks-test-entries-full ()
  "Entries builds correct vectors from cache."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Room"
                     :autojoin t :nick "Me" :password "secret"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (with-temp-buffer
        (setq-local jabber-buffer-connection
                    (jabber-bookmarks-test--fake-jc))
        (let ((entries (jabber-bookmarks--entries)))
          (should (= 1 (length entries)))
          (let ((entry (car entries)))
            (should (string= (car entry) "room@c.example.com"))
            (let ((cols (cadr entry)))
              (should (string= (aref cols 0) "room@c.example.com"))
              (should (string= (aref cols 1) "Room"))
              (should (string= (aref cols 2) "true"))
              (should (string= (aref cols 3) "Me"))
              (should (string= (aref cols 4) "***")))))))))

(ert-deftest jabber-bookmarks-test-entries-minimal ()
  "Entries handles missing optional fields."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com"
             '((:jid "room@c.example.com"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (with-temp-buffer
        (setq-local jabber-buffer-connection
                    (jabber-bookmarks-test--fake-jc))
        (let* ((entries (jabber-bookmarks--entries))
               (cols (cadr (car entries))))
          (should (string= (aref cols 1) ""))
          (should (string= (aref cols 2) "false"))
          (should (string= (aref cols 3) ""))
          (should (string= (aref cols 4) "")))))))

(ert-deftest jabber-bookmarks-test-entries-empty ()
  "Entries returns nil when cache is empty (t)."
  (let ((jabber-bookmarks (make-hash-table :test 'equal)))
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (with-temp-buffer
        (setq-local jabber-buffer-connection
                    (jabber-bookmarks-test--fake-jc))
        (should-not (jabber-bookmarks--entries))))))

;;; Group 10: Legacy account detection and write routing

(ert-deftest jabber-bookmarks-test-legacy-flag-set-on-fallback ()
  "Legacy flag is set when fetch falls back to XEP-0049."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc)))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (jabber-bookmarks--handle-legacy
       jc
       '(storage ((xmlns . "storage:bookmarks"))
                 (conference ((jid . "room@c.example.com")
                              (autojoin . "1"))))
       #'ignore)
      (should (jabber-bookmarks--legacy-p jc)))))

(ert-deftest jabber-bookmarks-test-legacy-flag-cleared-on-pubsub ()
  "Legacy flag is cleared when PubSub fetch succeeds."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jc (jabber-bookmarks-test--fake-jc)))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (j) (jabber-bookmarks-test--bare-jid j))))
      (jabber-bookmarks2--handle-fetch
       jc
       `(iq ((type . "result"))
            (pubsub ((xmlns . ,jabber-pubsub-xmlns))
                    (items ((node . ,jabber-bookmarks2-xmlns)))))
       #'ignore)
      (should-not (jabber-bookmarks--legacy-p jc)))))

(ert-deftest jabber-bookmarks-test-set-uses-legacy-when-flagged ()
  "jabber-set-bookmarks uses XEP-0049 when account is legacy."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (legacy-called nil)
        (pubsub-called nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Room"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (_jc _bms &optional _cb)
                 (setq legacy-called t)))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (&rest _) (setq pubsub-called t))))
      (jabber-set-bookmarks
       'fake-jc
       '((:jid "room@c.example.com" :name "Room" :autojoin t))
       #'ignore))
    (should legacy-called)
    (should-not pubsub-called)))

(ert-deftest jabber-bookmarks-test-set-legacy-callback-and-cache ()
  "Legacy jabber-set-bookmarks calls CALLBACK with (JC OK) and updates cache."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (new '((:jid "room@c.example.com" :name "Room")))
        (calls nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (jc _bms &optional cb) (funcall cb jc nil t))))
      (jabber-set-bookmarks 'fake-jc new
                            (lambda (jc ok) (push (list jc ok) calls))))
    (should (equal calls '((fake-jc t))))
    (should (equal (gethash "user@example.com" jabber-bookmarks) new))))

(ert-deftest jabber-bookmarks-test-set-legacy-failure-keeps-cache ()
  "Failed legacy jabber-set-bookmarks reports nil and leaves the cache."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (old '((:jid "old@c.example.com")))
        (calls nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com" old jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (jc _bms &optional cb) (funcall cb jc nil nil))))
      (jabber-set-bookmarks 'fake-jc '((:jid "new@c.example.com"))
                            (lambda (_jc ok) (push ok calls))))
    (should (equal calls '(nil)))
    (should (equal (gethash "user@example.com" jabber-bookmarks) old))))

(ert-deftest jabber-bookmarks-test-set-partial-failure-falls-back-once ()
  "A PubSub failure followed by a success still falls back, calling back once."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (new '((:jid "a@c.example.com") (:jid "b@c.example.com")))
        (legacy-calls 0)
        (calls nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (jc plist &optional cb ecb)
                 (if (equal (plist-get plist :jid) "a@c.example.com")
                     (funcall ecb jc nil nil)
                   (funcall cb jc nil nil))))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (jc _bms &optional cb)
                 (cl-incf legacy-calls)
                 (funcall cb jc nil t))))
      (jabber-set-bookmarks 'fake-jc new
                            (lambda (_jc ok) (push ok calls))))
    (should (= legacy-calls 1))
    (should (equal calls '(t)))
    (should (equal (gethash "user@example.com" jabber-bookmarks) new))))

(ert-deftest jabber-bookmarks-test-toggle-uses-legacy-when-flagged ()
  "Toggle autojoin writes via legacy bulk save on legacy accounts."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (legacy-called nil)
        (pubsub-called nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Room" :autojoin nil))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-bookmarks--set-legacy)
               (lambda (jc _bms &optional cb)
                 (setq legacy-called t)
                 (when cb (funcall cb jc nil t))))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (&rest _) (setq pubsub-called t)))
              ((symbol-function 'jabber-muc-joined-p)
               (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-join)
               (lambda (&rest _) nil))
              ((symbol-function 'fsm-get-state-data)
               (lambda (_jc) '(:username "user")))
              ((symbol-function 'jabber-bookmarks--get-bookmark-at-point)
               (lambda ()
                 '(:jid "room@c.example.com" :name "Room" :autojoin nil))))
      (with-temp-buffer
        (setq-local jabber-buffer-connection 'fake-jc)
        (jabber-bookmarks-toggle-autojoin)))
    (should legacy-called)
    (should-not pubsub-called)))

;;; Group 7: Bookmark editor UI

(ert-deftest jabber-bookmarks-test-column-format-has-minimum-widths ()
  "Bookmark editor columns stay usable in narrow windows."
  (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 20)))
    (let ((format (jabber-bookmarks--column-format)))
      (should (= 5 (length format)))
      (should (equal "JID" (car (aref format 0))))
      (should (= 20 (cadr (aref format 0))))
      (should (equal "Name" (car (aref format 1))))
      (should (= 12 (cadr (aref format 1))))
      (should (equal "Autojoin" (car (aref format 2))))
      (should (= 8 (cadr (aref format 2))))
      (should (equal "Nick" (car (aref format 3))))
      (should (= 12 (cadr (aref format 3))))
      (should (equal "Password" (car (aref format 4))))
      (should (= 8 (cadr (aref format 4)))))))

(ert-deftest jabber-bookmarks-test-refresh-buffer-updates-column-format ()
  "Refreshing the bookmark buffer recalculates column widths."
  (let ((buffer (get-buffer-create "*jabber-bookmarks*"))
        (width 80))
    (unwind-protect
        (cl-letf (((symbol-function 'window-width)
                   (lambda (&rest _) width))
                  ((symbol-function 'tabulated-list-print)
                   #'ignore))
          (with-current-buffer buffer
            (jabber-bookmarks-mode)
            (setq width 160)
            (jabber-bookmarks--refresh-buffer)
            (should (= 52 (cadr (aref tabulated-list-format 0))))))
      (kill-buffer buffer))))

;;; Group 11: Legacy fetch coalescing, serialization and edge cases

(ert-deftest jabber-bookmarks-test-coalesce-concurrent-fetches ()
  "Two concurrent initial fetches issue one disco/get and notify both callers."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (disco-calls 0)
        (disco-cb nil)
        (private-calls 0)
        (private-cb nil)
        (results nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (_jc _jid _node cb _cl &rest _)
                 (cl-incf disco-calls)
                 (setq disco-cb cb)))
              ((symbol-function 'jabber-private-get)
               (lambda (_jc _node _ns cb _ecb)
                 (cl-incf private-calls)
                 (setq private-cb cb))))
      (jabber-get-bookmarks 'fake-jc (lambda (_jc bms) (push (list :first bms) results)))
      (jabber-get-bookmarks 'fake-jc (lambda (_jc bms) (push (list :second bms) results)))
      (should (= disco-calls 1))
      (funcall disco-cb 'fake-jc nil '(nil ("http://jabber.org/protocol/disco#info")))
      (should (= private-calls 1))
      (funcall private-cb 'fake-jc
               '(storage ((xmlns . "storage:bookmarks"))
                         (conference ((jid . "room@c.example.com")
                                      (autojoin . "1"))))))
    (should (= (length results) 2))
    (should (equal (mapcar #'car (nreverse results)) '(:first :second)))
    (should (string= (plist-get (caadr (car results)) :jid) "room@c.example.com"))))

(ert-deftest jabber-bookmarks-test-stale-fetch-does-not-clobber-legacy-write ()
  "An in-flight refresh started before a legacy write cannot revert the cache."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (private-get-cb nil)
        (private-set-cb nil)
        (refresh-result :unset))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (jc _jid _node cb cl &rest _)
                 (funcall cb jc cl '(nil nil))))
              ((symbol-function 'jabber-private-get)
               (lambda (_jc _node _ns cb _ecb)
                 (setq private-get-cb cb)))
              ((symbol-function 'jabber-private-set)
               (lambda (_jc _frag cb _cdata _ecb _ecdata)
                 (setq private-set-cb cb)))
              ((symbol-function 'jabber-muc-nickname)
               (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc-join) #'ignore)
              ((symbol-function 'jabber-muc--join-active-p) (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc--autojoin-queued-p) (lambda (&rest _) nil))
              ((symbol-function 'fsm-get-state-data)
               (lambda (_jc) '(:username "user"))))
      ;; Start refresh fetch (held in flight)
      (jabber-get-bookmarks 'fake-jc (lambda (_jc bms) (setq refresh-result bms)) t)
      (should private-get-cb)
      ;; Publish a bookmark while the refresh is still in flight
      (jabber-bookmarks--publish-one 'fake-jc "room1@c.example.com" "Me")
      (should private-set-cb)
      (funcall private-set-cb 'fake-jc nil t)
      ;; Now the older pre-write fetch returns empty storage
      (funcall private-get-cb 'fake-jc '(storage ((xmlns . "storage:bookmarks"))))
      (let ((cached (gethash "user@example.com" jabber-bookmarks)))
        (should (listp cached))
        (should (= 1 (length cached)))
        (should (string= (plist-get (car cached) :jid) "room1@c.example.com")))
      (should (= 1 (length refresh-result))))))

(ert-deftest jabber-bookmarks-test-publish-before-fetch-detects-legacy ()
  "Publishing before initial fetch detects legacy and preserves existing rooms."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (pubsub-called nil)
        (sent-fragment nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (jc _jid _node cb cl &rest _)
                 (funcall cb jc cl '(nil nil))))
              ((symbol-function 'jabber-private-get)
               (lambda (jc _node _ns cb _ecb)
                 (funcall cb jc
                          '(storage ((xmlns . "storage:bookmarks"))
                                    (conference ((jid . "existing@c.example.com")
                                                 (autojoin . "1")))))))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata _ecb _ecdata)
                 (setq sent-fragment frag)
                 (funcall cb jc nil cdata)))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (&rest _) (setq pubsub-called t)))
              ((symbol-function 'jabber-muc-nickname)
               (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc-join) #'ignore)
              ((symbol-function 'jabber-muc--join-active-p) (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc--autojoin-queued-p) (lambda (&rest _) nil))
              ((symbol-function 'fsm-get-state-data)
               (lambda (_jc) '(:username "user"))))
      (jabber-bookmarks--publish-one 'fake-jc "new@c.example.com" "Me"))
    (should-not pubsub-called)
    (should sent-fragment)
    (let ((jids (mapcar (lambda (n) (jabber-xml-get-attribute n 'jid))
                        (jabber-xml-get-children sent-fragment 'conference))))
      (should (member "existing@c.example.com" jids))
      (should (member "new@c.example.com" jids)))))

(ert-deftest jabber-bookmarks-test-auto-add-before-fetch-skips-existing ()
  "Auto-add before initial fetch waits for fetch and skips already-bookmarked rooms."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (jabber-bookmarks-auto-add t)
        (writes 0))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (jc _jid _node cb cl &rest _)
                 (funcall cb jc cl '(nil nil))))
              ((symbol-function 'jabber-private-get)
               (lambda (jc _node _ns cb _ecb)
                 (funcall cb jc
                          '(storage ((xmlns . "storage:bookmarks"))
                                    (conference ((jid . "room@c.example.com")
                                                 (name . "Keep Me")
                                                 (autojoin . "1")))))))
              ((symbol-function 'jabber-private-set)
               (lambda (&rest _) (cl-incf writes)))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (&rest _) (cl-incf writes))))
      (jabber-bookmarks-auto-add-maybe 'fake-jc "room@c.example.com" "Me"))
    (should (= writes 0))))

(ert-deftest jabber-bookmarks-test-retract-before-fetch-detects-legacy ()
  "Retracting before initial fetch detects legacy and keeps other bookmarks."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (pubsub-called nil)
        (sent-fragment nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (jc _jid _node cb cl &rest _)
                 (funcall cb jc cl '(nil nil))))
              ((symbol-function 'jabber-private-get)
               (lambda (jc _node _ns cb _ecb)
                 (funcall cb jc
                          '(storage ((xmlns . "storage:bookmarks"))
                                    (conference ((jid . "keep@c.example.com")
                                                 (autojoin . "1")))
                                    (conference ((jid . "drop@c.example.com")
                                                 (autojoin . "1")))))))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata _ecb _ecdata)
                 (setq sent-fragment frag)
                 (funcall cb jc nil cdata)))
              ((symbol-function 'jabber-bookmarks2--retract)
               (lambda (&rest _) (setq pubsub-called t))))
      (jabber-bookmarks--retract-one 'fake-jc "drop@c.example.com"))
    (should-not pubsub-called)
    (let ((jids (mapcar (lambda (n) (jabber-xml-get-attribute n 'jid))
                        (jabber-xml-get-children sent-fragment 'conference))))
      (should (equal jids '("keep@c.example.com"))))))

(ert-deftest jabber-bookmarks-test-legacy-concurrent-writes-serialized ()
  "Overlapping legacy writes serialize and failure of the first leaves the second intact."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (pending-sets nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com"
             '((:jid "existing@c.example.com" :autojoin t))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata ecb ecdata)
                 (push (list :jc jc :frag frag :cb cb :cdata cdata
                             :ecb ecb :ecdata ecdata)
                       pending-sets)))
              ((symbol-function 'jabber-muc-nickname) (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc-join) #'ignore)
              ((symbol-function 'jabber-muc--join-active-p) (lambda (&rest _) nil))
              ((symbol-function 'jabber-muc--autojoin-queued-p) (lambda (&rest _) nil))
              ((symbol-function 'fsm-get-state-data) (lambda (_jc) '(:username "user"))))
      (jabber-bookmarks--publish-one 'fake-jc "room1@c.example.com" "Me")
      (jabber-bookmarks--publish-one 'fake-jc "room2@c.example.com" "Me")
      ;; Only the first write is on the wire while in flight
      (should (= 1 (length pending-sets)))
      ;; Fail the first write
      (let ((first (pop pending-sets)))
        (funcall (plist-get first :ecb) (plist-get first :jc) nil (plist-get first :ecdata)))
      ;; Cache still has only existing; second write is now sent without room1
      (should (= 1 (length pending-sets)))
      (let* ((second (pop pending-sets))
             (jids (mapcar (lambda (n) (jabber-xml-get-attribute n 'jid))
                           (jabber-xml-get-children (plist-get second :frag) 'conference))))
        (should (member "existing@c.example.com" jids))
        (should (member "room2@c.example.com" jids))
        (should-not (member "room1@c.example.com" jids))
        (funcall (plist-get second :cb) (plist-get second :jc) nil (plist-get second :cdata)))
      ;; Final cache has existing + room2
      (let ((cached-jids (mapcar (lambda (bm) (plist-get bm :jid))
                                 (gethash "user@example.com" jabber-bookmarks))))
        (should (member "existing@c.example.com" cached-jids))
        (should (member "room2@c.example.com" cached-jids))
        (should-not (member "room1@c.example.com" cached-jids))))))

(ert-deftest jabber-bookmarks-test-legacy-preserves-non-conference-nodes ()
  "Legacy fetch and save preserve non-conference elements such as <url/>."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (sent-fragment nil))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata _ecb _ecdata)
                 (setq sent-fragment frag)
                 (funcall cb jc nil cdata))))
      (jabber-bookmarks--handle-legacy
       'fake-jc
       '(storage ((xmlns . "storage:bookmarks"))
                 (conference ((jid . "room@c.example.com") (autojoin . "1")))
                 (url ((url . "https://example.com") (name . "Example"))))
       #'ignore)
      (jabber-bookmarks--set-legacy
       'fake-jc
       '((:jid "room@c.example.com" :autojoin t))
       #'ignore))
    (should (jabber-xml-get-children sent-fragment 'url))
    (should (string= (jabber-xml-get-attribute
                      (car (jabber-xml-get-children sent-fragment 'url)) 'url)
                     "https://example.com"))))

(ert-deftest jabber-bookmarks-test-pubsub-item-not-found-stays-pubsub ()
  "PubSub item-not-found means empty XEP-0402 bookmarks, not legacy fallback."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (legacy-called nil)
        (result :unset))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-pubsub-request)
               (lambda (jc _jid _node _cb ecb)
                 (funcall ecb jc
                          '(iq ((type . "error"))
                               (error ((type . "cancel"))
                                      (item-not-found
                                       ((xmlns . "urn:ietf:params:xml:ns:xmpp-stanzas")))))
                          nil)))
              ((symbol-function 'jabber-bookmarks--get-legacy)
               (lambda (&rest _) (setq legacy-called t))))
      (jabber-bookmarks2--fetch 'fake-jc (lambda (_jc bms) (setq result bms))))
    (should-not legacy-called)
    (should-not (gethash "user@example.com" jabber-bookmarks--legacy-accounts))
    (should (eq t (gethash "user@example.com" jabber-bookmarks)))
    (should (null result))))

(ert-deftest jabber-bookmarks-test-session-reset-clears-only-that-account ()
  "Session reset clears bookmark state only for the reset connection."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal)))
    (puthash "a@example.com" '((:jid "r1@c.example.com")) jabber-bookmarks)
    (puthash "a@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "b@example.com" '((:jid "r2@c.example.com")) jabber-bookmarks)
    (puthash "b@example.com" t jabber-bookmarks--legacy-accounts)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (jc) (if (eq jc 'jc-a) "a@example.com" "b@example.com"))))
      (jabber-lifecycle-dispatch-session-reset 'jc-a)
      (should-not (gethash "a@example.com" jabber-bookmarks))
      (should-not (gethash "a@example.com" jabber-bookmarks--legacy-accounts))
      (should (equal (gethash "b@example.com" jabber-bookmarks)
                     '((:jid "r2@c.example.com"))))
      (should (gethash "b@example.com" jabber-bookmarks--legacy-accounts)))))

(ert-deftest jabber-bookmarks-test-publish-aborts-when-initial-fetch-fails ()
  "Failed initial fetch clears pending state and does not issue a blind write."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--pending-fetches (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (writes 0))
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-disco-get-info)
               (lambda (jc _jid _node cb cl &rest _)
                 (funcall cb jc cl '(nil nil))))
              ((symbol-function 'jabber-private-get)
               (lambda (jc _node _ns _cb ecb)
                 (funcall ecb jc '(error ((type . "cancel"))))))
              ((symbol-function 'jabber-private-set)
               (lambda (&rest _) (cl-incf writes)))
              ((symbol-function 'jabber-bookmarks2--publish)
               (lambda (&rest _) (cl-incf writes))))
      (jabber-bookmarks--publish-one 'fake-jc "room@c.example.com" "Me"))
    (should (= writes 0))
    (should-not (gethash "user@example.com" jabber-bookmarks--pending-fetches))))

(ert-deftest jabber-bookmarks-test-maybe-leave-does-not-retract ()
  "Leaving via bookmark sync suppresses `jabber-bookmarks-auto-add' retraction."
  (let ((jabber-bookmarks-auto-add t)
        (seen-auto-add :unset))
    (cl-letf (((symbol-function 'jabber-muc-joined-p) (lambda (_g &optional _jc) t))
              ((symbol-function 'jabber-muc-get-buffer) (lambda (_g &optional _jc) nil))
              ((symbol-function 'jabber-muc-leave)
               (lambda (_jc _group)
                 (setq seen-auto-add jabber-bookmarks-auto-add))))
      (jabber-bookmarks2--maybe-leave 'fake-jc "room@c.example.com"))
    (should (null seen-auto-add))))

(ert-deftest jabber-bookmarks-test-legacy-back-to-back-field-edits-compose ()
  "Queued toggle-autojoin followed by set-name preserves both field changes."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (pending-sets nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com"
             '((:jid "room@c.example.com" :name "Old" :autojoin t :nick "Me"))
             jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata _ecb _ecdata)
                 (push (list :jc jc :frag frag :cb cb :cdata cdata) pending-sets)))
              ((symbol-function 'jabber-muc-joined-p) (lambda (&rest _) nil))
              ((symbol-function 'jabber-bookmarks--get-bookmark-at-point)
               (lambda ()
                 (car (gethash "user@example.com" jabber-bookmarks))))
              ((symbol-function 'read-string) (lambda (&rest _) "New Name")))
      (with-temp-buffer
        (setq-local jabber-buffer-connection 'fake-jc)
        (jabber-bookmarks-toggle-autojoin)
        (jabber-bookmarks-set-name))
      (should (= 1 (length pending-sets)))
      (let ((first (pop pending-sets)))
        (funcall (plist-get first :cb) (plist-get first :jc) nil (plist-get first :cdata)))
      (should (= 1 (length pending-sets)))
      (let* ((second (pop pending-sets))
             (conf (car (jabber-xml-get-children (plist-get second :frag) 'conference))))
        (should (string= (jabber-xml-get-attribute conf 'name) "New Name"))
        (should (string= (jabber-xml-get-attribute conf 'autojoin) "0"))
        (funcall (plist-get second :cb) (plist-get second :jc) nil (plist-get second :cdata)))
      (let ((bm (car (gethash "user@example.com" jabber-bookmarks))))
        (should (string= (plist-get bm :name) "New Name"))
        (should-not (plist-get bm :autojoin))))))

(ert-deftest jabber-bookmarks-test-legacy-queue-drains-after-callback-error ()
  "An error in one legacy write callback does not wedge queued writes."
  (let ((jabber-bookmarks (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-accounts (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-extras (make-hash-table :test 'equal))
        (jabber-bookmarks--legacy-queues (make-hash-table :test 'equal))
        (jabber-bookmarks--generations (make-hash-table :test 'equal))
        (pending-sets nil)
        (second-done nil))
    (puthash "user@example.com" t jabber-bookmarks--legacy-accounts)
    (puthash "user@example.com" t jabber-bookmarks)
    (cl-letf (((symbol-function 'jabber-connection-bare-jid)
               (lambda (_j) "user@example.com"))
              ((symbol-function 'jabber-private-set)
               (lambda (jc frag cb cdata _ecb _ecdata)
                 (push (list :jc jc :frag frag :cb cb :cdata cdata) pending-sets))))
      (jabber-bookmarks--legacy-mutate
       'fake-jc
       (lambda (bms) (cons '(:jid "r1@c.example.com" :autojoin t) bms))
       (lambda (_jc) (error "boom"))
       #'ignore)
      (jabber-bookmarks--legacy-mutate
       'fake-jc
       (lambda (bms) (cons '(:jid "r2@c.example.com" :autojoin t) bms))
       (lambda (_jc) (setq second-done t))
       #'ignore)
      (let ((first (pop pending-sets)))
        (should-error
         (funcall (plist-get first :cb) (plist-get first :jc) nil (plist-get first :cdata))))
      (should (= 1 (length pending-sets)))
      (let ((second (pop pending-sets)))
        (funcall (plist-get second :cb) (plist-get second :jc) nil (plist-get second :cdata)))
      (should second-done)
      (should-not (gethash "user@example.com" jabber-bookmarks--legacy-queues)))))

(provide 'jabber-test-bookmarks)

;;; jabber-test-bookmarks.el ends here
