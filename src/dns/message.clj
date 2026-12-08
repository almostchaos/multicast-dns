(ns dns.message
  (:require
    [clojure.string :refer [split]]
    [dns.encoding :refer :all]))

(def dot #"\.")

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
;;(ID 2B + Flags 2B + QDCOUNT 2B + ANCOUNT 2B + NSCOUNT 2B + ARCOUNT 2B),
;;regardless of how many PTR records are inside.

;;Standard Ethernet MTU constraint: A standard 1,500-byte Ethernet MTU leaves 1,472 bytes for a UDP payload
;;over IPv4 (1500 - 20 IP - 8 UDP) or 1,452 bytes over IPv6 (1500 - 40 IPv6 - 8 UDP).
;;Anything larger than the link MTU triggers IP fragmentation, and losing just one fragment drops the entire datagram.

(defn udp-available-space [answer-size]
  (- (- 1452 12) answer-size))

(defn- txt-answers [{instance :instance txt :txt ttl :ttl}]
  (if txt
    [(encode-answer (split instance dot) type:TXT class:IN ttl (encode-txt-data txt))] []))

(defn- srv-answers [{instance :instance servers :servers ttl :ttl, :or {servers []}}]
  (map
    (fn [{host :host port :port weight :weight priority :priority, :or {weight 0 priority 0}}]
      (encode-answer (split instance dot) type:SRV class:IN ttl (encode-srv-data (split host dot) port priority weight)))
    servers))

(defn- coalesce-to-fit [additional-answers max-limit]
  (reduce
    (fn [[ar-counter ars] ar]
      (if (> (alength ar) max-limit) [ar-counter ars] [(inc ar-counter) (byte-array-concat ars ar)]))
    [0 (byte-array 0)]
    additional-answers))

(defn- a-answers [{hosts :hosts ttl :ttl, :or {hosts []}}]
  (map
    (fn [{host :host ip :ip}]
      (encode-answer (split host dot) type:A class:IN ttl (encode-address-data ip))) hosts))

(defn ptr-answer [record]
  (let [{type :type instance :instance servers :servers hosts :hosts txt :txt time-to-live :ttl, :or {servers [] hosts []}} record
        service-name (split type dot)
        service-instance (split instance dot)
        ttl (or time-to-live 120)
        answer (encode-answer service-name type:PTR class:IN ttl (encode-name service-instance))
        max-limit (udp-available-space (alength answer))
        additional-answers (concat (txt-answers record) (srv-answers record) (a-answers record))
        [ar-count answers] (coalesce-to-fit additional-answers max-limit)]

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
      answer answers)))

(defn srv-answer [{instance :instance hostname :host ip :ip port :port txt :txt time-to-live :ttl}]
  (let [priority 0
        weight 0
        service-instance (split instance dot)
        host (split hostname dot)
        ttl (or time-to-live 120)
        a-answer? (and host ip)
        txt-answer? (not (empty? txt))]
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
        :ARCOUNT (count (filter identity [a-answer? txt-answer?])))
      (encode-answer service-instance type:SRV class:IN ttl (encode-srv-data host port priority weight))
      (when txt-answer?
        (encode-answer service-instance type:TXT class:IN ttl (encode-txt-data txt)))
      (when a-answer?
        (encode-answer host type:A class:IN ttl (encode-address-data ip))))))

(defn txt-answer [{instance :instance txt :txt time-to-live :ttl}]
  (let [service-instance (split instance dot)
        ttl (or time-to-live 120)]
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
      (encode-answer service-instance type:TXT class:IN ttl (encode-txt-data txt)))))

(defn a-answer [{host :host ip :ip time-to-live :ttl}]
  (let [ttl (or time-to-live 120)]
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
      (encode-answer (split host dot) type:A class:IN ttl (encode-address-data ip)))))