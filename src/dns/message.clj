(ns dns.message
  (:require
    [clojure.string :refer [split]]
    [dns.encoding :refer :all]
    [taoensso.timbre :refer [debug]]))

(def dot #"\.")

(def default-ttl 120)

(defn ptr-query [service-path]
  (let [path (split service-path dot)]
    (byte-array-concat
      (encode-header
        :ID 0
        :QR flag:disabled
        :OPCODE op-code:query
        :AA flag:disabled
        :TC flag:disabled
        :RD flag:disabled
        :RA flag:disabled
        :AD flag:disabled
        :CD flag:disabled
        :RCODE r-code:no-error
        :QDCOUNT 1
        :ANCOUNT 0
        :NSCOUNT 0
        :ARCOUNT 0)
      (encode-question path type:PTR class:IN))))

(defn a-query [name]
  (let [service-path (split name dot)]
    (byte-array-concat
      (encode-header
        :QR flag:disabled
        :OPCODE op-code:query
        :AA flag:disabled
        :TC flag:disabled
        :RD flag:disabled
        :RA flag:disabled
        :AD flag:disabled
        :CD flag:disabled
        :RCODE r-code:no-error
        :QDCOUNT 1
        :ANCOUNT 0
        :NSCOUNT 0
        :ARCOUNT 0)
      (encode-question service-path type:A class:IN))))

;;DNS / mDNS message header: Always 12 bytes total for the entire DNS/mDNS payload
;;(ID 2B + Flags 2B + QDCOUNT 2B + ANCOUNT 2B + NSCOUNT 2B + ARCOUNT 2B)

;;Standard Ethernet MTU constraint: A standard 1,500-byte Ethernet MTU leaves 1,472 bytes for a UDP payload
;;over IPv4 (1500 - 20 IP - 8 UDP) or 1,452 bytes over IPv6 (1500 - 40 IPv6 - 8 UDP).
;;Anything larger than the link MTU triggers IP fragmentation, and losing just one fragment drops the entire datagram.

(defn- calculate-available-space [occupied-space]
  (- (- 1452 12) occupied-space))

(defn- encode-txt-answers [answer? {instance :instance txt :txt ttl :ttl, :or {ttl default-ttl}}]
  (if (and txt (answer? [instance txt type:TXT] ttl))
    (do
      (debug "appending TXT response" instance "->" txt)
      [(encode-answer (split instance dot) type:TXT class:IN+CACHE-FLUSH ttl (encode-txt-data txt))])
    []))

(defn- encode-srv-answers [answer? {instance :instance servers :servers ttl :ttl, :or {servers [] ttl default-ttl}}]
  (->> servers
       (filter
         (fn [{host :host port :port weight :weight priority :priority, :or {weight 0 priority 0}}]
           (answer? [instance {:host host :port port :weight weight :priority priority} type:SRV] ttl)))
       (map
         (fn [server]
           (let [{host :host port :port weight :weight priority :priority, :or {weight 0 priority 0}} server]
             (debug "appending SRV response" instance "->" server)
             (encode-answer (split instance dot) type:SRV class:IN+CACHE-FLUSH ttl
                            (encode-srv-data (split host dot) port priority weight)))))))

(defn- encode-a-answers [answer? {hosts :hosts ttl :ttl, :or {hosts [] ttl default-ttl}}]
  (->> hosts
       (filter
         (fn [{host :host ip :ip}]
           (answer? [host ip type:A] ttl)))
       (map
         (fn [{host :host ip :ip}]
           (debug "appending A response" host "->" ip)
           (encode-answer (split host dot) type:A class:IN+CACHE-FLUSH ttl (encode-address-data ip))))))

(defn- merge-to-fit [encoded-answers max-limit]
  (reduce
    (fn [[ar-counter coalesced-encoded-answers] encoded-answer]
      (if (> (alength encoded-answer) max-limit)
        [ar-counter coalesced-encoded-answers]
        [(inc ar-counter) (byte-array-concat coalesced-encoded-answers encoded-answer)]))
    [0 (byte-array 0)] encoded-answers))

(defn ptr-answer [answer? record]
  (let [{type :type instance :instance ttl :ttl, :or {ttl default-ttl}} record]
    (when (answer? [type instance type:PTR] ttl)
      (debug "sending PTR response" type "->" instance)
      (let [service-name (split type dot)
            service-instance (split instance dot)
            answer (encode-answer service-name type:PTR class:IN ttl (encode-name service-instance))
            [ar-count answers] (merge-to-fit
                                 (concat
                                   (encode-txt-answers answer? record)
                                   (encode-srv-answers answer? record)
                                   (encode-a-answers answer? record))
                                 (calculate-available-space (alength answer)))]

        (byte-array-concat
          (encode-header
            :ID 0
            :QR flag:enabled
            :OPCODE op-code:query
            :AA flag:enabled
            :TC flag:disabled
            :RD flag:disabled
            :RA flag:disabled
            :AD flag:disabled
            :CD flag:disabled
            :RCODE r-code:no-error
            :QDCOUNT 0
            :ANCOUNT 1
            :NSCOUNT 0
            :ARCOUNT ar-count)
          answer answers)))))

(defn srv-answer [answer? record]
  (let [encoded-srv-answers (encode-srv-answers answer? record)
        [an-count answers] (merge-to-fit encoded-srv-answers (calculate-available-space 0))
        [ar-count additional-answers] (merge-to-fit
                                        (concat
                                          (encode-txt-answers answer? record)
                                          (encode-a-answers answer? record))
                                        (calculate-available-space (alength answers)))]

    (when (> an-count 0)
      (debug "sending SRV responses ->")
      (byte-array-concat
        (encode-header
          :ID 0
          :QR flag:enabled
          :OPCODE op-code:query
          :AA flag:enabled
          :TC flag:disabled
          :RD flag:disabled
          :RA flag:disabled
          :AD flag:disabled
          :CD flag:disabled
          :RCODE r-code:no-error
          :QDCOUNT 0
          :ANCOUNT an-count
          :NSCOUNT 0
          :ARCOUNT ar-count)
        answers additional-answers))))

(defn txt-answer [answer? {instance :instance txt :txt ttl :ttl, :or {ttl default-ttl}}]
  (when (answer? [instance txt type:TXT] ttl)
    (debug "sending TXT response" instance "->" txt)
    (byte-array-concat
      (encode-header
        :ID 0
        :QR flag:enabled
        :OPCODE op-code:query
        :AA flag:enabled
        :TC flag:disabled
        :RD flag:disabled
        :RA flag:disabled
        :AD flag:disabled
        :CD flag:disabled
        :RCODE r-code:no-error
        :QDCOUNT 0
        :ANCOUNT 1
        :NSCOUNT 0
        :ARCOUNT 0)
      (encode-answer (split instance dot) type:TXT class:IN+CACHE-FLUSH ttl (encode-txt-data txt)))))

(defn a-answer [answer? {host :host ip :ip ttl :ttl, :or {ttl default-ttl}}]
  (when (answer? [host ip type:A] ttl)
    (debug "sending A response" host "->" ip)
    (byte-array-concat
      (encode-header
        :ID 0
        :QR flag:enabled
        :OPCODE op-code:query
        :AA flag:enabled
        :TC flag:disabled
        :RD flag:disabled
        :RA flag:disabled
        :AD flag:disabled
        :CD flag:disabled
        :RCODE r-code:no-error
        :QDCOUNT 0
        :ANCOUNT 1
        :NSCOUNT 0
        :ARCOUNT 0)
      (encode-answer (split host dot) type:A class:IN+CACHE-FLUSH ttl (encode-address-data ip)))))