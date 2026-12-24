(ns dns.multicast.service.server
  (:require
    [clojure.core.async :as async :refer [alts!! go offer!]]
    [clojure.core.cache.wrapped :as cache]
    [dns.encoding :refer :all]
    [dns.message :refer :all]
    [socket.nio.udp :refer [socket]]
    [taoensso.timbre :refer [debug info warn]])
  (:gen-class))

(def port 5353)
(def address "224.0.0.251")

(defn- answer? [message]
  (:QR (first message)))

(defn- query? [message]
  (not (answer? message)))

(defn- type->str [type]
  (condp = type
    type:PTR "PTR"
    type:SRV "SRV"
    type:TXT "TXT"
    type:A "A"))

(defn- channel->sequence [exit channel]
  (lazy-seq
    (let [[item port] (alts!! [channel exit])]
      (when item
        (cons item (channel->sequence exit port))))))

(defn listen [lookup-service lookup-ip bind-address]
  (let [running (atom true)
        query-messages (async/chan (async/sliding-buffer 64))
        answer-messages (async/chan (async/sliding-buffer 64))
        reply-messages (async/chan (async/sliding-buffer 64))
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
                                         (let [key [name rdata type]]
                                           (assoc answers key ttl))) {} answers)
                       answer? (fn [key ttl]
                                 (let [ttl-left (or (get known-answers key) 0)
                                       known? (> ttl-left (/ ttl 2))
                                       ttl-duplicate (cache/lookup other-answers key 0)
                                       duplicate? (>= ttl-duplicate ttl)]

                                       (when known?
                                         (let [[from to response-type] key]
                                           (debug
                                             (str "known " (type->str response-type) " answer,ttl=" ttl-left "s") from "->" to)))
                                       (when duplicate?
                                         (let [[from to response-type] key]
                                           (debug
                                             (str "duplicate " (type->str response-type) " answer,ttl=" ttl-left "s") from "->" to)))

                                       (not (or known? duplicate?))))]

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
                            (offer!
                              reply-messages
                              (go
                                (try
                                  (async/<!! (async/timeout (+ (rand-int 100) 20)))
                                  (let [data (answer answer? service-record)]
                                    (when data (send-socket address port data)))
                                  (catch Exception e
                                    (warn "cannot respond to query," (.getMessage e)))))))))))))))

    (go
      (while @running
        ;(pprint other-answers)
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
                       (cache/miss other-answers [name rdata type] ttl))
                     answers)))))))

    stop))