(ns plauna.imap.mock-server
  (:import [com.icegreen.greenmail.util GreenMail GreenMailUtil ServerSetup ServerSetupTest]
           [jakarta.mail Folder Session Message]
           [jakarta.mail.internet MimeMessage]
           [java.util Properties]))

(def imap-server (atom nil))

(defn start-server []
  (let [setup ServerSetupTest/IMAP]
    (.setServerStartupTimeout setup 1000)
    (reset! imap-server (GreenMail. (into-array [ServerSetupTest/IMAP])))
    (.setUser @imap-server "test-user@localhost" "test-user" "secret")
    (.start @imap-server)))

(defn stop-server []
  (when @imap-server
    (.stop @imap-server)))

(defn createMimeMessage
  ([subject body]
   (GreenMailUtil/createTextEmail "test-user@localhost" "from@localhost" subject body (.getServerSetup (.getImap @imap-server))))
  ([subject body headers]
   (let [server-setup (.getServerSetup (.getImap @imap-server))
         session (GreenMailUtil/getSession server-setup)
         ^MimeMessage mime-message (new MimeMessage session)]
     (doto mime-message
       (.setSubject subject)                                     ;
       (.setSentDate (java.util.Date.))
       (.setFrom "from@localhost")
       (.setRecipients jakarta.mail.Message$RecipientType/TO "test-user@localhost")
       (.setText body))
     (doseq [k (keys headers)
             v (vals headers)]
       (.setHeader mime-message k v))
     mime-message)))

(defn store []
  (let [session (Session/getInstance (Properties.))
        store (.getStore session "imap")]
    (.connect store "localhost" 3143 "test-user" "secret")
    store))

(defn create-folder [folder-name]
  (let [target-folder (.getFolder (store) folder-name)]
    (when-not (.exists target-folder)
      (.create target-folder Folder/HOLDS_MESSAGES))))

(defn send-email-to-inbox
  ([]
   (let [subject (GreenMailUtil/random)
         body (GreenMailUtil/random)
         message (createMimeMessage subject body)
         user (.setUser @imap-server "test-user@localhost" "test-user" "secret")]
     (.deliver user message)))
  ([^MimeMessage message]
   (let [user (.setUser @imap-server "test-user@localhost" "test-user" "secret")]
     (.deliver user message))))

(defn move-email-to-folder [folder-name]
  (let [connected-store (store)
        inbox (.getFolder connected-store "INBOX")
        target-folder (.getFolder connected-store folder-name)
        _ (.open inbox Folder/READ_WRITE)
        message (.getMessage inbox 1)]
    (.open target-folder Folder/READ_WRITE)
    (.moveMessages inbox (into-array Message [message]) target-folder)))
