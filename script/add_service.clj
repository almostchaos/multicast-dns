#!/usr/bin/env bb
(ns add-service
  (:require [babashka.http-client :as http]
            [cheshire.core :as json]
            [clojure.pprint :refer [pprint]]))

(defn advertise-service [info]
  (http/post
    "http://localhost:3000/service"
    {:headers {"Content-Type" "application/json"}
     :body    (json/generate-string info)}))

(defn advertise-ip [hostname ip]
  (http/post
    "http://localhost:3000/ip"
    {:headers {"Content-Type" "application/json"}
     :body    (json/generate-string {:hostname hostname :ip ip})}))

(try
  (advertise-service
    {:instance "web._http._tcp.local"
     :servers  [{:host "web1.local" :port 8080 :weight 10 :priority 1}
                {:host "web2.local" :port 8081}]})
  (advertise-ip "web1.local" "192.168.0.211")
  (advertise-ip "web2.local" "192.168.0.212")
  (catch Exception e
    (pprint e)))
