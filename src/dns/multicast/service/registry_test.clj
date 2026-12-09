(ns dns.multicast.service.registry-test
  (:require [clojure.test :refer :all]
            [dns.multicast.service.registry :refer [create-ip-registry create-service-registry]]))

(defn- no-ip-lookup [_] [])

(deftest create-service-registry-test
  (testing "creates a registry control function that passes lookup and register"
    (let [registry (create-service-registry no-ip-lookup)]
      (is (fn? registry))
      (registry
        (fn [lookup register]
          (is (fn? lookup))
          (is (fn? register))))))

  (testing "registry returns the result of the control function"
    (let [registry (create-service-registry no-ip-lookup)
          result (registry (fn [_ _] :custom-result))]
      (is (= :custom-result result)))))

(deftest empty-service-registry-lookup-test
  (testing "lookup on empty registry returns empty sequence"
    (let [registry (create-service-registry no-ip-lookup)]
      (registry
        (fn [lookup _]
          (is (nil? (lookup nil)))
          (is (empty? (lookup "anything")))
          (is (empty? (lookup "")))
          (is (empty? (lookup "_http._tcp.local")))
          (is (empty? (lookup "_services._dns-sd._udp.local"))))))))

(deftest register-and-lookup-test
  (testing "register and lookup by exact match"
    (let [registry (create-service-registry no-ip-lookup)
          service-name "my-service._http._tcp.local"
          info {:servers [{:host "web.local" :port 8080}]}]
      (registry
        (fn [lookup register]
          (register service-name info)
          (let [results (lookup service-name)]
            (is (= 1 (count results)))
            (is (= {:type service-name
                    :instance service-name
                    :servers [{:host "web.local" :port 8080}]
                    :hosts []}
                   (first results))))))))

  (testing "lookup by service type suffix sets :type to normalized query"
    (let [registry (create-service-registry no-ip-lookup)
          service-name "my-service._http._tcp.local"
          info {:servers [{:host "web.local" :port 8080}]}]
      (registry
        (fn [lookup register]
          (register service-name info)
          (is (= [{:type "_http._tcp.local" :instance service-name :servers [{:host "web.local" :port 8080}] :hosts []}]
                 (lookup "_http._tcp.local")))
          (is (= [{:type ".local" :instance service-name :servers [{:host "web.local" :port 8080}] :hosts []}]
                 (lookup ".local")))
          (is (= [{:type "local" :instance service-name :servers [{:host "web.local" :port 8080}] :hosts []}]
                 (lookup "local")))
          (is (= [{:type "" :instance service-name :servers [{:host "web.local" :port 8080}] :hosts []}]
                 (lookup "")))))))

  (testing "lookup and registration are case-insensitive"
    (let [registry (create-service-registry no-ip-lookup)]
      (registry
        (fn [lookup register]
          (register "My-Service._HTTP._TCP.LOCAL" {:servers [{:host "web.local" :port 8080}]})
          (is (= [{:type "_http._tcp.local"
                   :instance "my-service._http._tcp.local"
                   :servers [{:host "web.local" :port 8080}]
                   :hosts []}]
                 (lookup "_Http._Tcp.Local")))))))

  (testing "lookup non-matching query returns empty"
    (let [registry (create-service-registry no-ip-lookup)]
      (registry
        (fn [lookup register]
          (register "my-service._http._tcp.local" {:servers [{:host "web.local" :port 8080}]})
          (is (empty? (lookup "_googlecast._tcp.local")))
          (is (empty? (lookup "_http._tcp")))
          (is (empty? (lookup "my-service"))))))))

(deftest service-registry-hosts-resolution-test
  (testing "resolves server hostnames via lookup-ip into :hosts"
    (let [ip-registry (create-ip-registry)]
      (ip-registry
        (fn [lookup-ip register-ip]
          (register-ip "host-a.local" ["192" "168" "0" "10"])
          (register-ip "host-a.local" ["192" "168" "0" "11"])
          (register-ip "host-b.local" ["192" "168" "0" "20"])
          (let [service-registry (create-service-registry lookup-ip)]
            (service-registry
              (fn [lookup register]
                (register "app._http._tcp.local"
                          {:servers [{:host "host-a.local" :port 8080}
                                     {:host "host-b.local" :port 8081}
                                     {:host "unknown.local" :port 8082}]
                           :ttl 130})
                (let [results (lookup "_http._tcp.local")]
                  (is (= 1 (count results)))
                  (is (= {:type "_http._tcp.local"
                          :instance "app._http._tcp.local"
                          :servers [{:host "host-a.local" :port 8080}
                                    {:host "host-b.local" :port 8081}
                                    {:host "unknown.local" :port 8082}]
                          :ttl 130
                          :hosts [{:host "host-a.local" :ip ["192" "168" "0" "10"]}
                                  {:host "host-a.local" :ip ["192" "168" "0" "11"]}
                                  {:host "host-b.local" :ip ["192" "168" "0" "20"]}]}
                         (first results)))))))))))

  (testing "service without :servers yields empty :hosts"
    (let [registry (create-service-registry no-ip-lookup)]
      (registry
        (fn [lookup register]
          (register "app._http._tcp.local" {:txt {:v "1"}})
          (is (= [{:type "_http._tcp.local"
                   :instance "app._http._tcp.local"
                   :txt {:v "1"}
                   :hosts []}]
                 (lookup "_http._tcp.local"))))))))

(deftest dns-sd-service-enumeration-test
  (testing "enumerates distinct _tcp.local and _udp.local service types for _services._dns-sd._udp.local"
    (let [registry (create-service-registry no-ip-lookup)]
      (registry
        (fn [lookup register]
          (register "inst-1._http._tcp.local" {:servers [{:host "a.local" :port 80}]})
          (register "inst-2._http._tcp.local" {:servers [{:host "b.local" :port 8080}]})
          (register "inst-1._hap._udp.local" {:servers [{:host "c.local" :port 5353}]})
          (register "ignored.custom.local" {:servers [{:host "d.local" :port 9000}]})

          (let [results (lookup "_services._dns-sd._udp.local")]
            (is (= [{:type "_services._dns-sd._udp.local" :instance "_http._tcp.local"}
                    {:type "_services._dns-sd._udp.local" :instance "_hap._udp.local"}]
                   results)))

          (is (= [{:type "_services._dns-sd._udp.local" :instance "_http._tcp.local"}
                  {:type "_services._dns-sd._udp.local" :instance "_hap._udp.local"}]
                 (lookup "_SERVICES._DNS-SD._UDP.LOCAL"))))))))

(deftest multiple-resources-lookup-test
  (testing "filters resources ending with query"
    (let [registry (create-service-registry no-ip-lookup)
          http-1 "instance-1._http._tcp.local"
          http-2 "instance-2._http._tcp.local"
          ssh-1  "instance-1._ssh._tcp.local"
          cast-1 "instance-1._googlecast._tcp.local"
          info-http-1 {:servers [{:host "h1.local" :port 80}]}
          info-http-2 {:servers [{:host "h2.local" :port 8080}]}
          info-ssh-1  {:servers [{:host "s1.local" :port 22}]}
          info-cast-1 {:servers [{:host "c1.local" :port 8009}]}]
      (registry
        (fn [lookup register]
          (register http-1 info-http-1)
          (register http-2 info-http-2)
          (register ssh-1 info-ssh-1)
          (register cast-1 info-cast-1)

          (testing "matching http services"
            (let [http-results (lookup "_http._tcp.local")]
              (is (= 2 (count http-results)))
              (is (= #{{:type "_http._tcp.local" :instance http-1 :servers (:servers info-http-1) :hosts []}
                       {:type "_http._tcp.local" :instance http-2 :servers (:servers info-http-2) :hosts []}}
                     (set http-results)))))

          (testing "matching ssh services"
            (let [ssh-results (lookup "_ssh._tcp.local")]
              (is (= [{:type "_ssh._tcp.local" :instance ssh-1 :servers (:servers info-ssh-1) :hosts []}]
                     ssh-results))))

          (testing "matching domain suffix"
            (is (= 4 (count (lookup ".local")))))

          (testing "empty string query matches all registered resources"
            (is (= 4 (count (lookup ""))))))))))

(deftest multiple-registrations-same-name-test
  (testing "registering multiple entries with the same name retains all entries"
    (let [registry (create-service-registry no-ip-lookup)
          service-name "printer._ipp._tcp.local"
          first-info {:servers [{:host "p1.local" :port 631}] :status "idle"}
          second-info {:servers [{:host "p2.local" :port 631}] :status "printing"}]
      (registry
        (fn [lookup register]
          (register service-name first-info)
          (register service-name second-info)
          (let [results (lookup service-name)]
            (is (= 2 (count results)))
            (is (= [(assoc first-info :type service-name :instance service-name :hosts [])
                    (assoc second-info :type service-name :instance service-name :hosts [])]
                   results))))))))

(deftest registry-isolation-test
  (testing "distinct registry instances are isolated from each other"
    (let [reg1 (create-service-registry no-ip-lookup)
          reg2 (create-service-registry no-ip-lookup)]
      (reg1 (fn [_ register] (register "svc-1._http._tcp.local" {:reg 1})))
      (reg2 (fn [_ register] (register "svc-2._http._tcp.local" {:reg 2})))

      (is (= 1 (count (reg1 (fn [lookup _] (lookup ".local"))))))
      (is (= 1 (count (reg2 (fn [lookup _] (lookup ".local"))))))

      (is (seq (reg1 (fn [lookup _] (lookup "svc-1._http._tcp.local")))))
      (is (empty? (reg1 (fn [lookup _] (lookup "svc-2._http._tcp.local")))))

      (is (seq (reg2 (fn [lookup _] (lookup "svc-2._http._tcp.local")))))
      (is (empty? (reg2 (fn [lookup _] (lookup "svc-1._http._tcp.local"))))))))

(deftest concurrent-registration-test
  (testing "concurrent registrations from multiple threads are thread-safe"
    (let [registry (create-service-registry no-ip-lookup)
          n 100
          tasks (mapv (fn [i]
                        (future
                          (registry
                            (fn [_ register]
                              (register (str "instance-" i "._service._tcp.local") {:index i})))))
                      (range n))]
      (doseq [t tasks]
        @t)
      (registry
        (fn [lookup _]
          (let [results (lookup "_service._tcp.local")]
            (is (= n (count results)))))))))

(deftest create-ip-registry-test
  (testing "creates an IP registry control function that passes lookup and register"
    (let [registry (create-ip-registry)]
      (is (fn? registry))
      (registry
        (fn [lookup register]
          (is (fn? lookup))
          (is (fn? register))))))

  (testing "IP registry returns the result of the control function"
    (let [registry (create-ip-registry)
          result (registry (fn [_ _] :custom-result))]
      (is (= :custom-result result)))))

(deftest empty-ip-registry-lookup-test
  (testing "lookup on empty IP registry returns empty vector"
    (let [registry (create-ip-registry)]
      (registry
        (fn [lookup _]
          (is (= [] (lookup nil)))
          (is (= [] (lookup "test.local")))
          (is (= [] (lookup ""))))))))

(deftest ip-register-and-lookup-test
  (testing "register and lookup hostname to IP"
    (let [registry (create-ip-registry)
          hostname "test.local"
          ip ["192" "168" "0" "244"]]
      (registry
        (fn [lookup register]
          (register hostname ip)
          (is (= [{:host hostname :ip ip}] (lookup hostname)))
          (is (= [{:host "TEST.LOCAL" :ip ip}] (lookup "TEST.LOCAL")))
          (is (= [] (lookup "other.local")))
          (is (= [] (lookup ".local")))))))

  (testing "registers uppercase hostname and matches case-insensitively"
    (let [registry (create-ip-registry)
          ip ["10" "0" "0" "5"]]
      (registry
        (fn [lookup register]
          (register "MyHost.LOCAL" ip)
          (is (= [{:host "myhost.local" :ip ip}] (lookup "myhost.local"))))))))

(deftest ip-multiple-registrations-test
  (testing "registering additional IPs for an existing hostname accumulates all IPs"
    (let [registry (create-ip-registry)
          hostname "test.local"
          first-ip ["192" "168" "0" "10"]
          second-ip ["192" "168" "0" "244"]]
      (registry
        (fn [lookup register]
          (register hostname first-ip)
          (is (= [{:host hostname :ip first-ip}] (lookup hostname)))

          (register hostname second-ip)
          (is (= [{:host hostname :ip first-ip}
                  {:host hostname :ip second-ip}]
                 (lookup hostname))))))))

(deftest ip-registry-isolation-test
  (testing "distinct IP registry instances are isolated from each other"
    (let [reg1 (create-ip-registry)
          reg2 (create-ip-registry)]
      (reg1 (fn [_ register] (register "host-1.local" ["10" "0" "0" "1"])))
      (reg2 (fn [_ register] (register "host-2.local" ["10" "0" "0" "2"])))

      (is (= [{:host "host-1.local" :ip ["10" "0" "0" "1"]}]
             (reg1 (fn [lookup _] (lookup "host-1.local")))))
      (is (= [] (reg1 (fn [lookup _] (lookup "host-2.local")))))

      (is (= [{:host "host-2.local" :ip ["10" "0" "0" "2"]}]
             (reg2 (fn [lookup _] (lookup "host-2.local")))))
      (is (= [] (reg2 (fn [lookup _] (lookup "host-1.local"))))))))

(deftest ip-concurrent-registration-test
  (testing "concurrent IP registrations from multiple threads are thread-safe"
    (let [registry (create-ip-registry)
          n 100
          tasks (mapv (fn [i]
                        (future
                          (registry
                            (fn [_ register]
                              (register (str "host-" i ".local") ["10" "0" "0" (str i)])))))
                      (range n))]
      (doseq [t tasks]
        @t)
      (registry
        (fn [lookup _]
          (doseq [i (range n)]
            (let [hostname (str "host-" i ".local")]
              (is (= [{:host hostname :ip ["10" "0" "0" (str i)]}]
                     (lookup hostname))))))))))

