(ns dns.multicast.service.server
  (:require
    [clojure.core.async :as async :refer [alts!! offer!]]
    [clojure.core.cache.wrapped :as cache]
    [clojure.pprint :refer [pprint]]
    [clojure.string :as string]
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

(defn listen
  ([lookup-service lookup-ip bind-address]
   (listen lookup-service lookup-ip bind-address {}))
  ([lookup-service lookup-ip bind-address {:keys [socket-fn listen-port multicast-address]
                                           :or   {socket-fn         socket
                                                  listen-port       port
                                                  multicast-address address}}]
   (let [running (atom true)
         query-messages (async/chan (async/sliding-buffer 64))
         answers (cache/ttl-cache-factory {} :ttl 10000)]
     (socket-fn
       bind-address
       listen-port

       ;;receive
       (fn [_ _ packet]
         (try
           (let [message (decode-message packet)]
             (when (query? message)
               (offer! query-messages message)))
           (catch Exception e
             (warn "cannot process incoming packet," (.getMessage e)))))

       ;;send/close
       (fn [send close]
         (let [respond
               (fn [answer [service-type service-instance configured-info]]
                 (async/go
                   (let [random-delay (long (rand 50))
                         ip (lookup-ip (:host configured-info))
                         enhanced-info
                         (if ip
                           (assoc configured-info :ip ip) configured-info)]
                     (try
                       (async/<! (async/timeout random-delay))
                       (debug "sending response for" (str service-instance "." service-type))
                       (send multicast-address listen-port (answer service-type service-instance enhanced-info))
                       (catch Exception e
                         (warn "cannot respond to query," (.getMessage e)))))))

               stop
               (fn []
                 (debug "stopping...")
                 (reset! running false)
                 (close)
                 (async/close! query-messages)
                 (debug "stopped listening"))]

           (future
             (info "listening...")
             (while @running
               (let [timed-exit (async/timeout 1500)]
                 (->>
                   (distinct (drain-channel-sequence query-messages timed-exit))
                   (run!
                     (fn [[header & sections]]
                       (let [query-count (:QDCOUNT header)
                             answer-count (:ANCOUNT header)
                             queries (take query-count sections)
                             known-answers (take answer-count (drop query-count sections))]

                         (run!
                           (fn [known-answer]
                             (let [{name :NAME instance :RDATA ttl :TTL query-type :TYPE} known-answer
                                   normalized-name (when (string? name) (string/lower-case name))
                                   normalized-rdata (if (string? instance) (string/lower-case instance) instance)]
                               (cache/miss answers [normalized-name normalized-rdata query-type] ttl)))
                           known-answers)

                         (run!
                           (fn [{type :QTYPE resource :QNAME}]
                             (if (= type:A type)
                               (when-let [ip (lookup-ip resource)]
                                 (let [normalized-host (string/lower-case resource)
                                       ip-str (string/join "." ip)]
                                   (if-let [ttl (cache/lookup answers [normalized-host ip-str type:A])]
                                     (if (> ttl 100)
                                       (debug resource "already answered" {:ttl ttl})
                                       (respond a-answer ["_dns._udp.local" resource {:host resource :ip ip}]))
                                     (respond a-answer ["_dns._udp.local" resource {:host resource :ip ip}]))))
                               (run!
                                 (fn [[_ [service-type service-instance info]]]
                                   (let [service-name (str service-instance "." service-type)
                                         full-info [service-type service-instance info]
                                         send-answer
                                         (fn []
                                           (debug service-name "answering...")
                                           (cond
                                             (= type:PTR type) (respond ptr-answer full-info)
                                             (= type:SRV type) (respond srv-answer full-info)
                                             (= type:TXT type) (respond txt-answer full-info)))]
                                     (if-let
                                       [ttl (cache/lookup answers [(string/lower-case service-type)
                                                                   (string/lower-case service-name)
                                                                   type])]
                                       (if (> ttl 100)
                                         (debug service-name "already answered" {:ttl ttl})
                                         (send-answer))
                                       (send-answer))))
                                 (lookup-service resource))))
                           queries))))))))

           stop))
       :multicast multicast-address))))