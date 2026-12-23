(ns dns.multicast.service.config-server
  (:require
    [clojure.data.json :as json]
    [clojure.java.io :as io]
    [clojure.string :as string]
    [compojure.core :refer [POST routes]]
    [compojure.route :as route]))

(def application-json {"Content-Type" "application/json"})

(defn- normalize-ip [ip]
  (let [parts (cond
                (string? ip) (string/split ip #"\." -1)
                (sequential? ip) (mapv str ip)
                :else nil)]
    (when (= 4 (count parts))
      (let [octets (mapv parse-long parts)]
        (when (every? #(and (some? %) (<= 0 % 255)) octets)
          (mapv str octets))))))

(defn- normalize-server [{:keys [host port weight priority]}]
  (when (and host port)
    (cond-> {:host host
             :port (long port)}
            (some? weight) (assoc :weight (long weight))
            (some? priority) (assoc :priority (long priority)))))

(defn- extract-servers [payload]
  (cond
    (contains? payload :servers)
    (let [servers (:servers payload)]
      (when (and (sequential? servers) (seq servers))
        (let [normalized (mapv normalize-server servers)]
          (when (every? some? normalized)
            normalized))))

    (and (:host payload) (:port payload))
    [(normalize-server payload)]

    :else nil))

(defn app [service-advertise ip-advertise]
  (routes
    (POST "/service" {:keys [body]}
      (if-not body
        {:status  400
         :headers application-json
         :body    (json/write-str {:error "Missing request body"})}
        (try
          (let [payload (json/read (io/reader body) :key-fn keyword)
                service-type (or (:type payload) (:service-type payload))
                service-instance (or (:name payload) (:service-instance payload))
                instance (or (:instance payload)
                             (:service payload)
                             (when (and service-type service-instance)
                               (str service-instance "." service-type)))
                servers (extract-servers payload)
                txt (:txt payload)
                ttl (:ttl payload)]
            (if (and instance servers)
              (let [info (cond-> {:servers servers}
                                 txt (assoc :txt txt)
                                 ttl (assoc :ttl (long ttl)))]
                (service-advertise instance info)
                {:status  200
                 :headers application-json
                 :body    (json/write-str {:status   "advertised"
                                           :instance instance
                                           :servers  servers})})
              {:status  400
               :headers application-json
               :body    (json/write-str {:error "Missing required fields: instance (or type and name), servers (or host and port)"})}))
          (catch Exception e
            {:status  400
             :headers application-json
             :body    (json/write-str {:error (.getMessage e)})}))))

    (POST "/ip" {:keys [body]}
      (if-not body
        {:status  400
         :headers application-json
         :body    (json/write-str {:error "Missing request body"})}
        (try
          (let [payload (json/read (io/reader body) :key-fn keyword)
                hostname (or (:host payload) (:hostname payload))
                ip (:ip payload)]
            (if (and hostname ip)
              (if-let [normalized-ip (normalize-ip ip)]
                (do
                  (ip-advertise hostname normalized-ip)
                  {:status  200
                   :headers application-json
                   :body    (json/write-str {:status "advertised"
                                             :host   hostname
                                             :ip     normalized-ip})})
                {:status  400
                 :headers application-json
                 :body    (json/write-str {:error "Invalid IPv4 address"})})
              {:status  400
               :headers application-json
               :body    (json/write-str {:error "Missing required fields: hostname, ip"})}))
          (catch Exception e
            {:status  400
             :headers application-json
             :body    (json/write-str {:error (.getMessage e)})}))))

    (route/not-found "Not found")))
