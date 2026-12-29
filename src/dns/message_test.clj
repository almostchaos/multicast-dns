(ns dns.message-test
  (:require [clojure.test :refer :all]
            [dns.message :refer :all]
            [dns.encoding :as encoding]))

(deftest ptr-query-test
  (let [service-path "_googlecast._tcp.local"
        message (ptr-query service-path)
        decoded (encoding/decode-message message)
        header (first decoded)
        question (second decoded)]
    (is (= 0 (:ID header)))
    (is (= 1 (:QDCOUNT header)))
    (is (= 0 (:ANCOUNT header)))
    (is (= service-path (:QNAME question)))
    (is (= encoding/type:PTR (:QTYPE question)))
    (is (= encoding/class:IN (:QCCLASS question)))))

(deftest a-query-test
  (let [name "googlecast.local"
        message (a-query name)
        decoded (encoding/decode-message message)
        header (first decoded)
        question (second decoded)]
    (is (= 1 (:QDCOUNT header)))
    (is (= 0 (:ANCOUNT header)))
    (is (= name (:QNAME question)))
    (is (= encoding/type:A (:QTYPE question)))
    (is (= encoding/class:IN (:QCCLASS question)))))

(defn- allow-all [_ _] true)

(deftest ptr-answer-test
  (testing "PTR answer with TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers [{:host hostname :port port}]
                                         :txt txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 2 (:ARCOUNT header)))
      (is (= 3 (count answers)))

      (let [ptr (first answers)
            txt-record (second answers)
            srv (nth answers 2)]
        (is (= service-path (:NAME ptr)))
        (is (= encoding/type:PTR (:TYPE ptr)))
        (is (= encoding/class:IN (:CLASS ptr)))
        (is (= instance (:RDATA ptr)))

        (is (= instance (:NAME txt-record)))
        (is (= encoding/type:TXT (:TYPE txt-record)))
        (is (= encoding/class:IN+CACHE-FLUSH (:CLASS txt-record)))
        (is (= {:id "123"} (:RDATA txt-record)))

        (is (= instance (:NAME srv)))
        (is (= encoding/type:SRV (:TYPE srv)))
        (is (= encoding/class:IN+CACHE-FLUSH (:CLASS srv)))
        (is (= port (get-in srv [:RDATA :port])))
        (is (= hostname (get-in srv [:RDATA :host]))))))

  (testing "PTR answer without TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers [{:host hostname :port port}]})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:SRV (:TYPE (second answers))))))

  (testing "PTR answer with IP includes A record"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          ip [192 168 0 244]
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers [{:host hostname :port port}]
                                         :hosts [{:host hostname :ip ip}]})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 2 (:ARCOUNT header)))
      (is (= 3 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:SRV (:TYPE (second answers))))
      (let [a-record (nth answers 2)]
        (is (= hostname (:NAME a-record)))
        (is (= encoding/type:A (:TYPE a-record)))
        (is (= encoding/class:IN+CACHE-FLUSH (:CLASS a-record)))
        (is (= ip (:RDATA a-record))))))

  (testing "PTR answer with TXT, IP, and custom TTL"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          ip [192 168 0 244]
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers [{:host hostname :port port}]
                                         :hosts [{:host hostname :ip ip}]
                                         :txt txt
                                         :ttl 300})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 3 (:ARCOUNT header)))
      (is (= 4 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:TXT (:TYPE (second answers))))
      (is (= encoding/type:SRV (:TYPE (nth answers 2))))
      (is (= encoding/type:A (:TYPE (nth answers 3))))
      (is (every? #(= 300 (:TTL %)) answers))))

  (testing "PTR answer without servers or txt emits only PTR record"
    (let [service-path "_services._dns-sd._udp.local"
          instance "_ssh._tcp.local"
          message (ptr-answer allow-all {:type service-path :instance instance})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= instance (:RDATA (first answers))))))

  (testing "PTR answer with multiple servers and hosts includes SRV and A additional answers"
    (let [service-path "_octoprint._tcp.local"
          instance "test._octoprint._tcp.local"
          servers [{:host "test.local" :port 80 :priority 10 :weight 60}
                   {:host "alt-test.local" :port 82 :weight 40}
                   {:host "test.local" :port 8080}]
          hosts [{:host "test.local" :ip [192 168 0 244]}
                 {:host "alt-test.local" :ip [192 168 0 245]}]
          txt {:version "1.0"}
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers servers
                                         :hosts hosts
                                         :txt txt
                                         :ttl 100})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)
          srvs (filter #(= encoding/type:SRV (:TYPE %)) answers)
          a-records (filter #(= encoding/type:A (:TYPE %)) answers)]
      (is (= 1 (:ANCOUNT header)))
      ;; 1 TXT + 3 SRV + 2 A = 6 additional answers
      (is (= 6 (:ARCOUNT header)))
      (is (= 7 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:TXT (:TYPE (second answers))))
      (is (= 3 (count srvs)))
      (is (= [{:host "test.local" :port 80 :priority 10 :weight 60}
              {:host "alt-test.local" :port 82 :priority 0 :weight 40}
              {:host "test.local" :port 8080 :priority 0 :weight 0}]
             (map :RDATA srvs)))
      (is (= 2 (count a-records)))
      (is (= [["test.local" [192 168 0 244]]
              ["alt-test.local" [192 168 0 245]]]
             (map (juxt :NAME :RDATA) a-records)))
      (is (every? #(= 100 (:TTL %)) answers))))

  (testing "PTR answer skips oversized TXT record and still includes SRV and A answers that fit"
    (let [service-path "_http._tcp.local"
          instance "svc._http._tcp.local"
          large-txt (into {} (for [i (range 7)]
                               [(keyword (str "k" i)) (apply str (repeat 200 "a"))]))
          message (ptr-answer allow-all {:type service-path
                                         :instance instance
                                         :servers [{:host "srv.local" :port 8080}]
                                         :hosts [{:host "srv.local" :ip [10 0 0 1]}]
                                         :txt large-txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (<= (alength message) 1452))
      (is (= 1 (:ANCOUNT header)))
      (is (= 2 (:ARCOUNT header)))
      (is (= 3 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:SRV (:TYPE (second answers))))
      (is (= encoding/type:A (:TYPE (nth answers 2))))))

  (testing "PTR answer returns nil when suppressed by answer?"
    (is (nil? (ptr-answer (fn [_ _] false)
                          {:type "_http._tcp.local"
                           :instance "svc._http._tcp.local"
                           :servers [{:host "srv.local" :port 8080}]})))))

(deftest srv-answer-test
  (testing "SRV answer with TXT"
    (let [instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          message (srv-answer allow-all {:instance instance
                                         :servers [{:host hostname :port port}]
                                         :txt txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))
      (is (= encoding/class:IN+CACHE-FLUSH (:CLASS (first answers))))
      (is (= instance (:NAME (first answers))))
      (is (= {:priority 0 :weight 0 :port port :host hostname} (:RDATA (first answers))))
      (is (= 120 (:TTL (first answers))))
      (is (= encoding/type:TXT (:TYPE (second answers))))
      (is (= {:id "123"} (:RDATA (second answers))))))

  (testing "SRV answer without TXT"
    (let [instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          message (srv-answer allow-all {:instance instance
                                         :servers [{:host hostname :port port}]})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))))

  (testing "SRV answer with IP includes A record"
    (let [instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          ip [192 168 0 244]
          message (srv-answer allow-all {:instance instance
                                         :servers [{:host hostname :port port}]
                                         :hosts [{:host hostname :ip ip}]})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))
      (let [a-record (second answers)]
        (is (= hostname (:NAME a-record)))
        (is (= encoding/type:A (:TYPE a-record)))
        (is (= ip (:RDATA a-record))))))

  (testing "SRV answer with multiple servers, hosts, TXT, and custom TTL"
    (let [instance "svc._http._tcp.local"
          servers [{:host "h1.local" :port 80 :priority 5 :weight 50}
                   {:host "h2.local" :port 8080}]
          hosts [{:host "h1.local" :ip [10 0 0 1]}
                 {:host "h2.local" :ip [10 0 0 2]}]
          txt {:env "prod"}
          message (srv-answer allow-all {:instance instance
                                         :servers servers
                                         :hosts hosts
                                         :txt txt
                                         :ttl 300})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)
          srvs (filter #(= encoding/type:SRV (:TYPE %)) answers)
          a-records (filter #(= encoding/type:A (:TYPE %)) answers)]
      (is (= 2 (:ANCOUNT header)))
      (is (= 3 (:ARCOUNT header)))
      (is (= 5 (count answers)))
      (is (= [{:host "h1.local" :port 80 :priority 5 :weight 50}
              {:host "h2.local" :port 8080 :priority 0 :weight 0}]
             (map :RDATA srvs)))
      (is (= encoding/type:TXT (:TYPE (nth answers 2))))
      (is (= {:env "prod"} (:RDATA (nth answers 2))))
      (is (= [["h1.local" [10 0 0 1]]
              ["h2.local" [10 0 0 2]]]
             (map (juxt :NAME :RDATA) a-records)))
      (is (every? #(= 300 (:TTL %)) answers))))

  (testing "SRV answer skips oversized TXT record and keeps A record"
    (let [instance "svc._http._tcp.local"
          large-txt (into {} (for [i (range 7)]
                               [(keyword (str "k" i)) (apply str (repeat 200 "a"))]))
          message (srv-answer allow-all {:instance instance
                                         :servers [{:host "srv.local" :port 8080}]
                                         :hosts [{:host "srv.local" :ip [10 0 0 1]}]
                                         :txt large-txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (<= (alength message) 1452))
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))
      (is (= encoding/type:A (:TYPE (second answers))))))

  (testing "SRV answer returns nil when all SRV records are suppressed"
    (is (nil? (srv-answer (fn [_ _] false)
                          {:instance "svc._http._tcp.local"
                           :servers [{:host "srv.local" :port 8080}]})))))

(deftest txt-answer-test
  (testing "TXT answer with default TTL"
    (let [instance "my-instance._googlecast._tcp.local"
          txt {:id "123"}
          message (txt-answer allow-all {:instance instance :txt txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= instance (:NAME (first answers))))
      (is (= encoding/type:TXT (:TYPE (first answers))))
      (is (= encoding/class:IN+CACHE-FLUSH (:CLASS (first answers))))
      (is (= 120 (:TTL (first answers))))
      (is (= {:id "123"} (:RDATA (first answers))))))

  (testing "TXT answer with custom TTL"
    (let [instance "my-instance._googlecast._tcp.local"
          message (txt-answer allow-all {:instance instance :txt {:id "123"} :ttl 60})
          decoded (encoding/decode-message message)
          txt-record (second decoded)]
      (is (= 60 (:TTL txt-record)))
      (is (= {:id "123"} (:RDATA txt-record)))))

  (testing "Empty TXT answer"
    (let [instance "my-instance._googlecast._tcp.local"
          message (txt-answer allow-all {:instance instance :txt {}})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:TXT (:TYPE (first answers))))
      (is (= {} (:RDATA (first answers))))))

  (testing "Nil TXT answer"
    (doseq [record [{:instance "my-instance._googlecast._tcp.local"}
                    {:instance "my-instance._googlecast._tcp.local" :txt nil}]]
      (let [message (txt-answer allow-all record)
            decoded (encoding/decode-message message)
            header (first decoded)
            answers (rest decoded)]
        (is (= 1 (:ANCOUNT header)))
        (is (= 0 (:ARCOUNT header)))
        (is (= 1 (count answers)))
        (is (= encoding/type:TXT (:TYPE (first answers))))
        (is (= {} (:RDATA (first answers)))))))

  (testing "TXT answer returns nil when suppressed"
    (is (nil? (txt-answer (fn [_ _] false) {:instance "svc._http._tcp.local" :txt {:id "1"}})))))

(deftest a-answer-test
  (testing "A answer with default TTL"
    (let [message (a-answer allow-all {:host "my-host.local" :ip [192 168 0 244]})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)
          a-record (first answers)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= "my-host.local" (:NAME a-record)))
      (is (= encoding/type:A (:TYPE a-record)))
      (is (= encoding/class:IN+CACHE-FLUSH (:CLASS a-record)))
      (is (= 120 (:TTL a-record)))
      (is (= [192 168 0 244] (:RDATA a-record)))))

  (testing "A answer with custom TTL"
    (let [message (a-answer allow-all {:host "my-host.local" :ip [10 0 0 1] :ttl 60})
          decoded (encoding/decode-message message)
          header (first decoded)
          a-record (second decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= "my-host.local" (:NAME a-record)))
      (is (= encoding/type:A (:TYPE a-record)))
      (is (= encoding/class:IN+CACHE-FLUSH (:CLASS a-record)))
      (is (= 60 (:TTL a-record)))
      (is (= [10 0 0 1] (:RDATA a-record)))))

  (testing "A answer returns nil when suppressed"
    (is (nil? (a-answer (fn [_ _] false) {:host "my-host.local" :ip [10 0 0 1]})))))
