(ns dns.multicast.service.boot
  (:require
    [clojure.string :refer [split]]
    [dns.multicast.service.config-server :as config-server]
    [dns.multicast.service.registry :refer [create-ip-registry create-service-registry]]
    [dns.multicast.service.server :as server]
    [org.httpkit.server :as http]
    [taoensso.timbre :refer [debug info warn]]
    [nrepl.server :as nrepl])
  (:gen-class)
  (:import (java.net Inet4Address InetAddress NetworkInterface)))

(def http-port 3000)

(defn- on-term-signal [handler]
  (.addShutdownHook
    (Runtime/getRuntime)
    (Thread.
      (fn []
        (debug "sigterm captured")
        (try
          (handler)
          (catch Exception e
            (warn "failed to stop server cleanly," (.getMessage e)))
          (finally
            (shutdown-agents)))))))

(defn- hostname []
  (.getHostName (InetAddress/getLocalHost)))

(defn- local-ipv4-addresses []
  (->> (NetworkInterface/getNetworkInterfaces)
       (enumeration-seq)
       (mapcat (fn [interface] (enumeration-seq (.getInetAddresses interface))))
       (filter (fn [addr]
                 (and (instance? Inet4Address addr)
                      (not (.isLoopbackAddress addr))
                      (not (.isLinkLocalAddress addr)))))
       (map (fn [addr] (.getHostAddress addr)))
       (distinct)
       (map (fn [ipv4] (split ipv4 #"\.")))))

(defn -main [& args]
  (let [host (hostname)
        ips (local-ipv4-addresses)
        server-name (first (split host #"\."))

        [lookup-ip advertise-ip]
        ((create-ip-registry)
         (fn [lookup advertise]
           ;;advertise assigned ip-s
           (run! (partial advertise host) ips)
           [lookup advertise]))

        [lookup-service advertise-service]
        ((create-service-registry lookup-ip)
         (fn [lookup advertise]
           ;;advertise config server endpoints
           (advertise (str server-name "._http._tcp.local")
                      {:servers [{:host host
                                  :port http-port}]
                       :txt     {:advertise-ip      "/ip"
                                 :advertise-service "/service"}})
           [lookup advertise]))

        stop-config-server
        (http/run-server
          (config-server/app advertise-service advertise-ip)
          {:port http-port})

        stop-mdns-server
        (server/listen lookup-service lookup-ip "0.0.0.0")]

    (on-term-signal
      (fn []
        (info "shutting down...")
        (stop-mdns-server)
        (stop-config-server :timeout 100)))))