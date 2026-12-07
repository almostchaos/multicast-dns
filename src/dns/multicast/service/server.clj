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
        (fn [answer service-record]
          (async/go
            (let [{service-type :type service-instance :instance host :host} service-record
                  random-delay (long (rand 50))
                  {ip :ip} (when host (lookup-ip host))
                  record (if ip (assoc service-record :ip ip) service-record)]
              (try
                (async/<! (async/timeout random-delay))
                (debug "sending response" (or service-type host) "->" (or service-instance ip))
                (send-socket address port (answer record))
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
                           (let [key [name rdata type]]
                             (assoc answers key ttl))) {} answers)]

                   (run!
                     (fn [{type :QTYPE name :QNAME}]
                       (let [[answer service-records]
                             (cond
                               (= type:PTR type) [ptr-answer (lookup-service name)]
                               (= type:SRV type) [srv-answer (lookup-service name)]
                               (= type:TXT type) [txt-answer (lookup-service name)]
                               (= type:A type) [a-answer (lookup-ip name)])]

                         (if answer
                           (run!
                             (fn [service-record]
                               (let [{service-type :type service-instance :instance} service-record
                                     ttl (or (:ttl service-record) default-ttl)
                                     key [service-type service-instance type]
                                     remaining-ttl (or (get known-answers key) 0)]
                                 (if (> remaining-ttl (/ ttl 2))
                                   (debug "known answer" {:ttl remaining-ttl} service-type "->" service-instance)
                                   (offer! answer-messages (partial respond answer service-record)))))
                             service-records))))
                     queries)))))))

      (go
        (while @running ((<! answer-messages))))

    stop))