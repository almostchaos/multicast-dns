(ns dns.multicast.service.registry
  (:gen-class)
  (:require [clojure.string :as string]))

(defn create-service-registry []
  (let [services (atom {})

        lookup
        (fn [query]
          (when query
            (if-let [normalized-query (string/lower-case query)]
              (if (= normalized-query "_services._dns-sd._udp.local")
                (->> @services
                     (filter
                       (fn [[name _]]
                         (or
                           (string/ends-with? name "_udp.local")
                           (string/ends-with? name "_tcp.local"))))
                     (map
                       (fn [[name _]]
                         (let [parts (string/split name #"\.")
                               position (- (count parts) 3)
                               service-instance (string/join "." (drop position parts))]
                           {:type "_services._dns-sd._udp.local" :instance service-instance})))
                     (distinct))

                (->> @services
                     (filter
                       (fn [[name _]] (string/ends-with? name normalized-query)))
                     (map
                       (fn [[_ record]] record)))))))

        register
        (fn [type instance-prefix info]
          (let [name (string/lower-case (str instance-prefix "." type))]
            (swap! services assoc type (assoc info :type type :instance name))))]

    (fn [control] (control lookup register))))

(defn create-ip-registry []
  (let [hosts (atom {})
        lookup
        (fn [hostname]
            (if-let [ips (when hostname (get @hosts (string/lower-case hostname)))]
              (map (fn [ip] {:host hostname :ip ip}) ips) []))

        register
        (fn [hostname ip]
          (let [host (string/lower-case hostname)
                ips (get @hosts host)]
            (swap! hosts assoc host
                   (if ips (conj ips ip) [ip]))))]

    (fn [control] (control lookup register))))
