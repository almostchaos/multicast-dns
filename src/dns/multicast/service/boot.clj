(ns dns.multicast.service.boot
  (:require
    [dns.multicast.service.config-server :as config-server]
    [dns.multicast.service.registry :refer [create-ip-registry create-service-registry]]
    [dns.multicast.service.server :as server]
    [org.httpkit.server :as http]
    [taoensso.timbre :refer [debug info warn]])
  (:gen-class))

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

(defn -main [& args]
  (let [test "test.local"
        alt "alt-test.local"

        [lookup-ip advertise-ip]
        ((create-ip-registry)
         (fn [lookup advertise]
           (advertise test ["192" "168" "0" "244"])
           (advertise alt ["192" "168" "0" "245"])
           [lookup advertise]))

        [lookup-service advertise-service]
        ((create-service-registry lookup-ip)
         (fn [lookup advertise]
           (advertise "test._ssh._tcp.local"
                      {:servers [{:host test :port 22}]
                       :ttl     130})
           (advertise "test._airplay._tcp.local"
                      {:servers [{:host test :port 5000}]
                       :ttl     130})
           (advertise "test._spotify-connect._tcp.local"
                      {:servers [{:host test :port 4070}]
                       :txt     {:CPath "/zc" :VERSION "1.0" :Stack "SP"}})
           (advertise "test._googlecast._tcp.local"
                      {:servers [{:host test :port 8009 :priority 10}
                                 {:host alt :port 8009 :priority 5}]})
           (advertise "test._octoprint._tcp.local"
                      {:servers [{:host test :port 80 :weight 60}
                                 {:host alt :port 82 :weight 40}]
                       :ttl     100})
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