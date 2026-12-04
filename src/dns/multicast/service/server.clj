(ns dns.multicast.service.server
  (:require
    [clojure.core.async :as async :refer [<! alts!! go offer!]]
    [dns.encoding :refer :all]
    [dns.message :refer :all]
    [socket.nio.udp :refer [socket]]
    [taoensso.timbre :refer [debug info warn]])
  (:gen-class))

(def port 5353)
(def address "224.0.0.251")
(def default-ttl 120)

(defn- answer? [message]
  (:QR (first message)))

(defn- query? [message]
  (not (answer? message)))

(defn- channel->sequence [exit channel]
  (lazy-seq
    (let [[item port] (alts!! [channel exit])]
      (when item
        (cons item (channel->sequence exit port))))))

(defn listen [lookup-service lookup-ip bind-address]
  (let [running (atom true)
        query-messages (async/chan (async/sliding-buffer 64))
        answer-messages (async/chan (async/sliding-buffer 64))

        receive
        (fn [_ _ packet]
          (try
            (let [message (decode-message packet)]
              (when (query? message) (offer! query-messages message)))
            (catch Exception e
              (warn "cannot process incoming packet," (.getMessage e)))))

        [send-socket close-socket]
        (socket bind-address port receive (fn [& args] args) :multicast address)

        respond
        (fn [answer [service-type service-instance configured-info]]
          (async/go
            (let [random-delay (long (rand 50))
                  ip (lookup-ip (:host configured-info))
                  enhanced-info (if ip (assoc configured-info :ip ip) configured-info)]
              (try
                (async/<! (async/timeout random-delay))
                (debug "sending response" service-type "->" service-instance)
                (send-socket address port (answer service-type service-instance enhanced-info))
                (catch Exception e
                  (warn "cannot respond to query," (.getMessage e)))))))
        stop
        (fn []
          (debug "stopping...")
          (reset! running false)
          (close-socket)
          (async/close! query-messages)
          (debug "stopped listening"))]

    (go
      (info "listening...")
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
                       known-answers
                       (reduce
                         (fn [answers {name :NAME rdata :RDATA ttl :TTL type :TYPE}]
                           (assoc answers [name rdata type] ttl)) {} answers)]

                   (run!
                     (fn [{type :QTYPE name :QNAME}]
                       (if-let [answer (cond
                                         (= type:PTR type) ptr-answer
                                         (= type:SRV type) srv-answer
                                         (= type:TXT type) txt-answer)]
                         (run!
                           (fn [[_ service-record]]
                             (let [[service-type service-instance info] service-record
                                   ttl (or (:ttl info) default-ttl)
                                   remaining-ttl (or (get known-answers [service-type service-instance type]) 0)]
                               (if (> remaining-ttl (/ ttl 2))
                                 (debug "known answer" {:ttl remaining-ttl} service-type "->" service-instance )
                                 (offer! answer-messages (partial respond answer service-record)))))
                           (lookup-service name))))
                     queries)))))))

    (go
      (while @running ((<! answer-messages))))

    stop))