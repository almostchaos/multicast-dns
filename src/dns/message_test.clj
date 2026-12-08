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

(deftest ptr-answer-test
  (testing "PTR answer with TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          message (ptr-answer {:type service-path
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
        (is (= instance (:RDATA ptr)))

        (is (= instance (:NAME txt-record)))
        (is (= encoding/type:TXT (:TYPE txt-record)))
        (is (= {"id" "123"} (:RDATA txt-record)))

        (is (= instance (:NAME srv)))
        (is (= encoding/type:SRV (:TYPE srv)))
        (is (= port (get-in srv [:RDATA :port])))
        (is (= hostname (get-in srv [:RDATA :host]))))))

  (testing "PTR answer without TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          message (ptr-answer {:type service-path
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
          ip ["192" "168" "0" "244"]
          message (ptr-answer {:type service-path
                               :instance instance
                               :servers [{:host hostname :port port :ip ip}]})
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
        (is (= "192.168.0.244" (:RDATA a-record))))))

  (testing "PTR answer with TXT, IP, and custom TTL"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance._googlecast._tcp.local"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          ip ["192" "168" "0" "244"]
          message (ptr-answer {:type service-path
                               :instance instance
                               :servers [{:host hostname :port port :ip ip}]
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
          message (ptr-answer {:type service-path :instance instance})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= instance (:RDATA (first answers))))))

  (testing "PTR answer with multiple servers includes SRV and A additional answers"
    (let [service-path "_octoprint._tcp.local"
          instance "test._octoprint._tcp.local"
          servers [{:host "test.local" :port 80 :priority 10 :weight 60 :ip ["192" "168" "0" "244"]}
                   {:host "alt-test.local" :port 82 :weight 40 :ip ["192" "168" "0" "245"]}
                   {:host "test.local" :port 8080 :ip ["192" "168" "0" "244"]}]
          txt {:version "1.0"}
          message (ptr-answer {:type service-path
                               :instance instance
                               :servers servers
                               :txt txt
                               :ttl 100})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)
          srvs (filter #(= encoding/type:SRV (:TYPE %)) answers)
          a-records (filter #(= encoding/type:A (:TYPE %)) answers)]
      (is (= 1 (:ANCOUNT header)))
      ;; 1 TXT + 3 SRV + 2 distinct A = 6 additional answers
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
      (is (= [["test.local" "192.168.0.244"]
              ["alt-test.local" "192.168.0.245"]]
             (map (juxt :NAME :RDATA) a-records)))))

  (testing "PTR answer omits additional answers that exceed max-message-size (512 bytes)"
    (let [service-path "_http._tcp.local"
          instance "svc._http._tcp.local"
          servers (for [i (range 15)]
                    {:host (str "server-" i ".local")
                     :port (+ 8000 i)
                     :ip ["10" "0" "0" (str (inc i))]})
          message (ptr-answer {:type service-path
                               :instance instance
                               :servers servers
                               :txt {:env "prod"}})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (<= (alength message) max-message-size))
      (is (= 1 (:ANCOUNT header)))
      (is (< (:ARCOUNT header) (+ 1 (* 2 (count servers)))))
      (is (pos? (:ARCOUNT header)))
      (is (= (inc (:ARCOUNT header)) (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))))

  (testing "PTR answer skips oversized TXT record and still includes SRV answers that fit"
    (let [service-path "_http._tcp.local"
          instance "svc._http._tcp.local"
          large-txt {:payload (apply str (repeat 480 "a"))}
          message (ptr-answer {:type service-path
                               :instance instance
                               :servers [{:host "srv.local" :port 8080}]
                               :txt large-txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (<= (alength message) max-message-size))
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:PTR (:TYPE (first answers))))
      (is (= encoding/type:SRV (:TYPE (second answers)))))))

(deftest srv-answer-test
  (testing "SRV answer with TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance"
          hostname "my-host.local"
          port 8008
          txt {:id "123"}
          message (srv-answer service-path instance {:host hostname :port port :txt txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 1 (:ARCOUNT header)))
      (is (= 2 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))
      (is (= encoding/type:TXT (:TYPE (second answers))))))
  
  (testing "SRV answer without TXT"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance"
          hostname "my-host.local"
          port 8008
          message (srv-answer service-path instance {:host hostname :port port})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:SRV (:TYPE (first answers))))))

  (testing "SRV answer with IP includes A record"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance"
          hostname "my-host.local"
          port 8008
          ip ["192" "168" "0" "244"]
          message (srv-answer service-path instance {:host hostname :port port :ip ip})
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
        (is (= "192.168.0.244" (:RDATA a-record)))))))

(deftest txt-answer-test
  (testing "TXT answer"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance"
          txt {:id "123"}
          message (txt-answer service-path instance {:txt txt})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:TXT (:TYPE (first answers))))
      (is (= {"id" "123"} (:RDATA (first answers))))))
  
  (testing "Empty TXT answer"
    (let [service-path "_googlecast._tcp.local"
          instance "my-instance"
          message (txt-answer service-path instance {:txt {}})
          decoded (encoding/decode-message message)
          header (first decoded)
          answers (rest decoded)]
      (is (= 1 (:ANCOUNT header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= 1 (count answers)))
      (is (= encoding/type:TXT (:TYPE (first answers))))
      (is (= {} (:RDATA (first answers))))))

  (testing "Nil TXT answer"
    (doseq [info [{} nil]]
      (let [service-path "_googlecast._tcp.local"
            instance "my-instance"
            message (txt-answer service-path instance info)
            decoded (encoding/decode-message message)
            header (first decoded)
            answers (rest decoded)]
        (is (= 1 (:ANCOUNT header)))
        (is (= 0 (:ARCOUNT header)))
        (is (= 1 (count answers)))
        (is (= encoding/type:TXT (:TYPE (first answers))))
        (is (= {} (:RDATA (first answers))))))))

(deftest a-answer-test
  (testing "A answer with default TTL"
    (let [message (a-answer nil nil {:host "my-host.local" :ip ["192" "168" "0" "244"]})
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
      (is (= 120 (:TTL a-record)))
      (is (= "192.168.0.244" (:RDATA a-record)))))

  (testing "A answer with custom TTL"
    (let [message (a-answer nil nil {:host "my-host.local" :ip ["10" "0" "0" "1"] :ttl 60})
          decoded (encoding/decode-message message)
          header (first decoded)
          a-record (second decoded)]
      (is (= 0 (:ID header)))
      (is (true? (:AA header)))
      (is (= 0 (:ARCOUNT header)))
      (is (= "my-host.local" (:NAME a-record)))
      (is (= encoding/type:A (:TYPE a-record)))
      (is (= 60 (:TTL a-record)))
      (is (= "10.0.0.1" (:RDATA a-record))))))
