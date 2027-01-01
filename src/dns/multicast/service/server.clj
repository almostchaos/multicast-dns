(ns dns.multicast.service.server
  (:require
    [clojure.core.async :as async :refer [alts!! go offer!]]
    [clojure.core.cache.wrapped :as cache]
    [clojure.string :refer [lower-case]]
    [dns.encoding :refer :all]
    [dns.message :refer :all]
    [socket.nio.udp :refer [socket]]
    [taoensso.timbre :refer [debug info warn]])
  (:gen-class))

(def port 5353)
(def address "224.0.0.251")
(def min-delay 20)
(def max-delay 120)

(defn- random-int [min max]
  (+ (rand-int (- max min)) min))

(defn- answer? [message]
  (:QR (first message)))

(defn- query? [message]
  (not (answer? message)))

(defn- type->str [type]
  (condp = type
    type:PTR "PTR"
    type:SRV "SRV"
    type:TXT "TXT"
    type:A "A"
    "UNKNOWN"))

(defn- normalized-key [name rdata type]
  [(lower-case name) (lower-case (or rdata "")) type])

(defn- channel->sequence [exit channel]
  (lazy-seq
    (let [[item port] (alts!! [channel exit])]
      (when item
        (cons item (channel->sequence exit port))))))

(defn listen [lookup-service lookup-ip bind-address]
  (let [running (atom true)
        query-messages (async/chan (async/sliding-buffer 64))
        answer-messages (async/chan (async/sliding-buffer 64))
        other-answers (cache/ttl-cache-factory {} :ttl 1000)

        receive
        (fn [_ _ packet]
          (try
            (let [message (decode-message packet)]
              (if (query? message)
                (offer! query-messages message)
                (offer! answer-messages message)))
            (catch Exception e
              (warn "cannot process incoming packet," (.getMessage e)))))


        [send-socket close-socket]
        (socket bind-address port receive (fn [& args] args) :multicast address)

        stop
        (fn []
          (debug "stopping...")
          (reset! running false)
          (close-socket)
          (async/close! query-messages)
          (debug "stopped listening"))]

    (info "listening...")

    (go
      (while @running
        (->> query-messages
             (channel->sequence (async/timeout 1500))
             (distinct)
             (run!
               (fn [[header & sections]]
                 (let [query-count (:QDCOUNT header)
                       answer-count (:ANCOUNT header)
                       queries (take query-count sections)
                       answers (take answer-count (drop query-count sections))
                       known-answers (reduce
                                       (fn [answers {name :NAME rdata :RDATA ttl :TTL type :TYPE}]
                                         (let [key (normalized-key name rdata type)]
                                           (assoc answers key ttl))) {} answers)
                       answer? (fn [[name rdata type] ttl]
                                 (let [key (normalized-key name rdata type)
                                       ttl-left (or (get known-answers key) 0)
                                       known? (> ttl-left (/ ttl 2))
                                       ttl-duplicate (cache/lookup other-answers key 0)
                                       duplicate? (>= ttl-duplicate ttl)
                                       avoid-answer? (or known? duplicate?)]

                                   (if avoid-answer?
                                     (let [[from to response-type] key
                                           type-name (type->str response-type)]
                                       (when duplicate?
                                         (debug (str "duplicate " type-name " answer,ttl=" ttl-duplicate "s") from "->" to))
                                       (when known?
                                         (debug (str "known " type-name " answer,ttl=" ttl-left "s") from "->" to))))

                                   (not avoid-answer?)))]

                   (->> queries
                        (map (fn [{type :QTYPE name :QNAME}]
                               (condp = type
                                 type:PTR [ptr-answer (lookup-service name)]
                                 type:SRV [srv-answer (lookup-service name)]
                                 type:TXT [txt-answer (lookup-service name)]
                                 type:A [a-answer (lookup-ip name)]
                                 [])))
                        (filter (fn [[answer service-records]]
                                  (not
                                    (or (nil? answer) (empty? service-records)))))
                        (mapcat (fn [[answer service-records]]
                                  (map (fn [service-record] [answer service-record])

                                       service-records)))
                        (run!
                          (fn [[answer service-record]]
                            (go
                              (try
                                (async/<!! (async/timeout (random-int min-delay max-delay)))
                                (let [data (answer answer? service-record)]
                                  (when data
                                    (send-socket address port data)
                                    (debug "sent" (alength data) "bytes to" address ":" port)))
                                (catch Exception e
                                  (warn "cannot respond to query," (.getMessage e))))))))))))))

    (go
      (while @running
        (->> answer-messages
             (channel->sequence (async/timeout 1500))
             (distinct)
             (run!
               (fn [[header & sections]]
                 (let [answer-count (:ANCOUNT header)
                       additional-answer-count (:ARCOUNT header)
                       answers (take (+ answer-count additional-answer-count) sections)]
                   (run!
                     (fn [{name :NAME rdata :RDATA type :TYPE ttl :TTL}]
                       (cache/miss other-answers (normalized-key name rdata type) ttl))
                     answers)))))))

    stop))