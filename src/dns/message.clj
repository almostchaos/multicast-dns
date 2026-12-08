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
;;(ID 2B + Flags 2B + QDCOUNT 2B + ANCOUNT 2B + NSCOUNT 2B + ARCOUNT 2B)

;;Standard Ethernet MTU constraint: A standard 1,500-byte Ethernet MTU leaves 1,472 bytes for a UDP payload
;;over IPv4 (1500 - 20 IP - 8 UDP) or 1,452 bytes over IPv6 (1500 - 40 IPv6 - 8 UDP).
;;Anything larger than the link MTU triggers IP fragmentation, and losing just one fragment drops the entire datagram.

(defn- calculate-available-space [occupied-space]
  (- (- 1452 12) occupied-space))

(defn- encode-txt-answers [{instance :instance txt :txt ttl :ttl, :or {ttl 120}}]
  (if txt
    [(encode-answer (split instance dot) type:TXT class:IN ttl (encode-txt-data txt))] []))

(defn- encode-srv-answers [{instance :instance servers :servers ttl :ttl, :or {servers [] ttl 120}}]
  (map
    (fn [{host :host port :port weight :weight priority :priority, :or {weight 0 priority 0}}]
      (encode-answer (split instance dot) type:SRV class:IN ttl (encode-srv-data (split host dot) port priority weight)))
    servers))

(defn- encode-a-answers [{hosts :hosts ttl :ttl, :or {hosts [] ttl 120}}]
  (map
    (fn [{host :host ip :ip}]
      (encode-answer (split host dot) type:A class:IN ttl (encode-address-data ip))) hosts))

(defn- merge-to-fit [encoded-answers max-limit]
  (reduce
    (fn [[ar-counter coalesced-encoded-answers] encoded-answer]
      (if (> (alength encoded-answer) max-limit)
        [ar-counter coalesced-encoded-answers]
        [(inc ar-counter) (byte-array-concat coalesced-encoded-answers encoded-answer)]))
    [0 (byte-array 0)] encoded-answers))

(defn ptr-answer [record]
  (let [{type :type instance :instance ttl :ttl, :or {ttl 120}} record
        service-name (split type dot)
        service-instance (split instance dot)
        answer (encode-answer service-name type:PTR class:IN ttl (encode-name service-instance))
        occupied-space (calculate-available-space (alength answer))
        additional-answers (concat (encode-txt-answers record)
                                   (encode-srv-answers record)
                                   (encode-a-answers record))
        [ar-count answers] (merge-to-fit additional-answers occupied-space)]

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

(defn srv-answer [record]
  (let [encoded-srv-answers (encode-srv-answers record)
        [an-count answers] (merge-to-fit encoded-srv-answers (calculate-available-space 0))
        encoded-additional-answers (concat (encode-txt-answers record)
                                           (encode-a-answers record))
        [ar-count additional-answers] (merge-to-fit encoded-additional-answers
                                                    (calculate-available-space (alength answers)))]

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
      answers additional-answers)))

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