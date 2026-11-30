(ns dns.multicast.service.server
  (:require
    [clojure.core.async :as async :refer [alts!! offer!]]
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

(defn- drain-channel-sequence [channel exit]
  (lazy-seq
    (let [[item port] (alts!! [channel exit])]
      (when item
        (cons item (drain-channel-sequence port exit))))))

(defn listen [lookup-service lookup-ip bind-address]
  (let [running (atom true)
        query-messages (async/chan (async/sliding-buffer 64))

        receive
        (fn [_ _ packet]
          (try
            (let [message (decode-message packet)]
              (when (query? message) (offer! query-messages message)))
            (catch Exception e
              (warn "cannot process incoming packet," (.getMessage e)))))

        [send-socket close-socket]
        (socket bind-address port receive (fn [send close] [send close]) :multicast address)

        respond
        (fn [answer [service-type service-instance configured-info]]
          (async/go
            (let [random-delay (long (rand 50))
                  ip (lookup-ip (:host configured-info))
                  enhanced-info (if ip (assoc configured-info :ip ip) configured-info)]
              (try
                (async/<! (async/timeout random-delay))
                (debug "sending response for" (str service-instance "." service-type))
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

    (future
      (info "listening...")
      (while @running
        (let [timed-exit (async/timeout 1500)]
          (->>
            (distinct
              (drain-channel-sequence query-messages timed-exit))
            (map
              (fn [[header & sections]]
                (let [query-count (:QDCOUNT header)
                      answer-count (:ANCOUNT header)
                      queries (take query-count sections)
                      known-answers
                      (reduce
                        (fn [answers {name :NAME rdata :RDATA ttl :TTL type :TYPE}]
                          (assoc answers [name rdata type] ttl))
                        {}
                        (take
                          answer-count
                          (drop query-count sections)))]

                  (map
                    (fn [{type :QTYPE resource :QNAME}]
                      (map
                        (fn [[_ [service-type service-instance info]]]
                          (fn []
                            (let [service-name (str service-instance "." service-type)
                                  full-info [service-type service-instance info]
                                  ttl (or (:ttl full-info) 120)
                                  send-answer
                                  (fn []
                                    (cond
                                      (= type:PTR type) (respond ptr-answer full-info)
                                      (= type:SRV type) (respond srv-answer full-info)
                                      (= type:TXT type) (respond txt-answer full-info)))]
                              (if-let
                                [remaining-ttl (get known-answers [service-type service-name type])]
                                (if (> remaining-ttl (/ ttl 2))
                                  (debug service-name "still valid known answer" {:ttl remaining-ttl})
                                  (send-answer))
                                (send-answer)))))
                        (lookup-service resource)))
                    queries))))

            flatten
            (run!
              (fn [proc]
                (proc)))))))

    stop))