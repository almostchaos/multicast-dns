(ns dns.multicast.service.registry
  (:gen-class)
  (:require [clojure.pprint :refer [pprint]]
            [clojure.string :as string :refer [lower-case split]]))

(defn- name->key [name]
  (reverse (map lower-case (split name #"\."))))

(defn- matches-key-start? [start test]
  (= start (take (count start) test)))

(def udp-services ["local" "_udp"])
(def tcp-services ["local" "_tcp"])
(def service-types ["local" "_udp" "_dns-sd" "_services"])

(defn create-service-registry [lookup-ip]
  (let [services (atom {})

        lookup
        (fn [query]
          (when query
            (if-let [normalized-query (name->key query)]
              (if (= normalized-query service-types)
                (->> @services
                     (filter
                       (fn [[name _]]
                         (or
                           (matches-key-start? udp-services name)
                           (matches-key-start? tcp-services name))))
                     (map
                       (fn [[name _]]
                         (let [service-instance (string/join "." (reverse (take 3 name)))]
                           {:type "_services._dns-sd._udp.local" :instance service-instance :ttl 4500})))
                     (distinct))

                (->> @services
                     (filter
                       (fn [[name _]]
                         (matches-key-start? normalized-query name)))
                     (map
                       (fn [[_ record]]
                         (let [{servers :servers :or {servers []}} record
                               hosts (->> servers
                                          (map (fn [{host :host}] (lookup-ip host)))
                                          (flatten))]
                           (assoc record :type query :hosts hosts :ttl 120)))))))))

        register
        (fn [name info]
          (let [key (name->key name)
                record (assoc info :instance name)]
            (swap! services assoc key record)))]

    (fn [control] (control lookup register))))

(defn create-ip-registry []
  (let [hosts (atom {})
        lookup
        (fn [hostname]
          (if-let [ips (when hostname (get @hosts (string/lower-case hostname)))]
            (map (fn [ip] {:host hostname :ip ip}) ips) []))

        register
        (fn [hostname ip]
          (pprint [hostname ip])
          (let [host (string/lower-case hostname)
                ips (get @hosts host)]
            (swap! hosts assoc host
                   (if ips (conj ips ip) [ip]))))]

    (fn [control] (control lookup register))))
