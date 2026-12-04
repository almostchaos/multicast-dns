(ns dns.multicast.service.registry
  (:gen-class)
  (:require [clojure.string :as string]))

(defn create-service-registry []
  (let [services (atom {})

        lookup
        (fn [query]
          (when query
            (let [normalized-query (string/lower-case query)]
              (filter
                (fn [[name _]]
                  (and
                    (not (empty? name))
                    (string/ends-with? (string/lower-case name) normalized-query)))
                @services))))

        register
        (fn [type instance info]
          (let [name (string/lower-case (str instance "." type))]
            (swap! services assoc name [type instance info])))]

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
