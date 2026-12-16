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
        (fn [data]
          (when (> (alength data) 0)
            (async/go
              (let [random-delay (+ (long (rand 100)) 20)]
                (async/<!! (async/timeout random-delay))
                (send-socket address port data)))))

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
                       known-answers (reduce
                                       (fn [answers {name :NAME rdata :RDATA ttl :TTL type :TYPE}]
                                         (let [key [name rdata type]]
                                           (assoc answers key ttl))) {} answers)
                       include-answer? (fn [key ttl]
                                         (let [remaining-ttl (or (get known-answers key) 0)]
                                           (< remaining-ttl (/ ttl 2))))]

                   (->> queries
                        (map (fn [{type :QTYPE name :QNAME}]
                               (cond
                                 (= type:PTR type) [type ptr-answer (lookup-service name)]
                                 (= type:SRV type) [type srv-answer (lookup-service name)]
                                 (= type:TXT type) [type txt-answer (lookup-service name)]
                                 (= type:A type) [type a-answer (lookup-ip name)]
                                 :else [nil nil nil])))
                        (filter (fn [[_ answer service-records]]
                                  (not
                                    (or (nil? answer) (empty? service-records)))))
                        (mapcat (fn [[type answer service-records]]
                                  (map (fn [service-record] [type answer service-record])
                                       service-records)))
                        (run!
                          (fn [[type answer service-record]]
                            (let [{service-type :type service-instance :instance} service-record
                                  ttl (or (:ttl service-record) default-ttl)]
                              (if (include-answer? [service-type service-instance type] ttl)
                                (try
                                  (debug "sending response" (or service-type "host") "->" (or service-instance "ip"))
                                  (offer! answer-messages (partial respond (answer service-record)))
                                  (catch Exception e
                                    (warn "cannot respond to query," (.getMessage e))))

                                (debug "known answer" service-type "->" service-instance))))))))))))

    (go
      (while @running ((<! answer-messages))))

    stop))