(ns dns.multicast.service.registry
  (:gen-class)
  (:require [clojure.pprint :refer [pprint]]
            [clojure.string :as string]))

(defn create-service-registry [lookup-ip]
  (let [services (atom [])

        lookup
        (fn [query]
          (when query
            (if-let [normalized-query (string/lower-case query)]
              (if (= normalized-query "_services._dns-sd._udp.local")
                (->> @services
                     (filter
                       (fn [{name :instance}]
                         (or
                           (string/ends-with? name "_udp.local")
                           (string/ends-with? name "_tcp.local"))))
                     (map
                       (fn [{name :instance}]
                         (let [parts (string/split name #"\.")
                               position (- (count parts) 3)
                               service-instance (string/join "." (drop position parts))]
                           {:type normalized-query :instance service-instance :ttl 60})))
                     (distinct))

                (->> @services
                     (filter
                       (fn [{name :instance}]
                         (string/ends-with? name normalized-query)))
                     (map
                       (fn [record]
                         (let [{servers :servers :or {servers []}} record
                               hosts (->>
                                       servers
                                       (map (fn [{host :host}] (lookup-ip host)))
                                       (flatten))]
                           (assoc record :type normalized-query :hosts hosts)))))))))

        register
        (fn [name info]
          (let [instance name]
            (swap! services conj (assoc info :instance instance))))]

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
