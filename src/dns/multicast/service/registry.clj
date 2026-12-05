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
                           ["_services._dns-sd._udp.local" service-instance {:ttl 120}])))
                     (distinct)
                     (map
                       (fn [type] ["_services._dns-sd._udp.local" type {:ttl 120}])))

                (filter
                  (fn [[name _]] (string/ends-with? name normalized-query)) @services)))))

        register
        (fn [type instance-prefix info]
          (let [name (string/lower-case (str instance-prefix "." type))]
            (swap! services assoc name [type name info])))]

    (fn [control] (control lookup register))))

(defn create-ip-registry []
  (let [hosts (atom {})
        lookup
        (fn [hostname]
          (when hostname
            (get @hosts (string/lower-case hostname))))

        register
        (fn [hostname ip]
          (swap! hosts assoc (string/lower-case hostname) ip))]

    (fn [control] (control lookup register))))
