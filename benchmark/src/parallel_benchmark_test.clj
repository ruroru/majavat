(ns parallel-benchmark-test
  (:require [clojure.test :refer [deftest]]
            [jj.majavat :as majavat]
            [jj.majavat.renderer :as renderer]
            [selmer.parser :as selmer]
            [hiccup.page :as page])
  (:import (java.io OutputStream)
           (java.util.concurrent Callable CountDownLatch ExecutorService Executors Future)
           (jj.majavat.stream SequentialByteArrayInputStream)))

(def pre-render-context
  {:page-title      "Home"
   :site-name       "My Awesome Blog"
   :nav-items       [{:url "/" :label "Home"}
                     {:url "/about" :label "About"}
                     {:url "/contact" :label "Contact"}]
   :is-home-page    true
   :welcome-heading "Welcome to Our Blog"
   :welcome-message "Stay up-to-date with our latest articles and insights."
   :posts           [{:url     "/posts/first-post"
                      :title   "Getting Started with Web Development"
                      :excerpt "A beginner's guide to the fundamentals of HTML, CSS, and JavaScript."
                      :date    "August 12, 2025"}
                     {:url     "/posts/second-post"
                      :title   "The Power of Templating Engines"
                      :excerpt "Learn how templating engines can streamline your web development workflow."
                      :date    "August 10, 2025"}]
   :about-content   "We are a team of passionate developers dedicated to sharing knowledge about modern web technologies."
   :current-year    "2025"})

(def iterations 100000)
(def thread-counts [1 2 4 8])
(def warmup-iterations 70000)

(defn hiccup-template [{:keys [page-title site-name nav-items is-home-page
                               welcome-heading welcome-message posts
                               about-content current-year]}]
  (page/html5
    [:head
     [:meta {:charset "UTF-8"}]
     [:meta {:name "viewport" :content "width=device-width, initial-scale=1.0"}]
     [:title page-title]]
    [:body
     [:header
      [:h1 site-name]
      [:nav
       [:ul
        (for [item nav-items]
          [:li [:a {:href (:url item)} (:label item)]])]]]
     [:main
      (when is-home-page
        [:section#home
         [:h2 welcome-heading]
         [:p welcome-message]])
      (when posts
        [:section#blog-posts
         [:h2 "Latest Posts"]
         (for [post posts]
           [:article
            [:h3 [:a {:href (:url post)} (:title post)]]
            [:p (:excerpt post)]
            [:small "Published on " (:date post)]])])
      [:section#about
       [:h2 "About Us"]
       [:p about-content]]]
     [:footer
      [:p (str "© " current-year " . All Rights Reserved.")]]]))

(defn- platform-executor [thread-count]
  (Executors/newFixedThreadPool (int thread-count)))

(def ^:private virtual-executor
  "Virtual-thread executor factory, or nil when the JVM has no virtual threads (< 21)."
  (when-let [m (try (.getMethod Executors "newVirtualThreadPerTaskExecutor" (make-array Class 0))
                    (catch NoSuchMethodException _ nil))]
    (fn [_thread-count] (.invoke ^java.lang.reflect.Method m nil (object-array 0)))))

(defn run-parallel
  "Runs work-fn total-iterations times across thread-count threads from
   executor-fn. Rethrows the first task failure. Returns elapsed wall-clock ms."
  [executor-fn thread-count total-iterations work-fn]
  (let [^ExecutorService executor (executor-fn thread-count)
        per-thread (quot total-iterations thread-count)
        start-latch (CountDownLatch. 1)]
    (try
      (let [futures (mapv (fn [_]
                            (.submit executor
                                     ^Callable
                                     (fn []
                                       (.await start-latch)
                                       (dotimes [_ per-thread]
                                         (work-fn)))))
                          (range thread-count))
            start (System/nanoTime)]
        (.countDown start-latch)
        (run! #(.get ^Future %) futures)
        (/ (- (System/nanoTime) start) 1e6))
      (finally
        (.shutdown executor)))))

(defn benchmark-engine
  "Runs work-fn at each thread count and prints a comparison table.
   executor-fn builds the executor for a thread count; nil skips the run."
  ([engine-name work-fn] (benchmark-engine engine-name platform-executor work-fn))
  ([engine-name executor-fn work-fn]
   (println (format "\n=== %s (%,d total iterations) ===" engine-name iterations))
   (if-not executor-fn
     (println "  skipped: virtual threads need Java 21+")
     (do
       (println (format "  %-10s %-15s %-15s %-10s" "Threads" "Time (ms)" "Ops/sec" "Speedup"))
       (println (str "  " (apply str (repeat 55 \-))))
       ;; JIT warmup
       (run-parallel executor-fn 1 warmup-iterations work-fn)
       (Thread/sleep 1000)
       (let [baseline (atom nil)]
         (doseq [threads thread-counts]
           (let [elapsed-ms (run-parallel executor-fn threads iterations work-fn)
                 ops-per-sec (/ iterations (/ elapsed-ms 1000.0))]
             (when (= threads 1) (reset! baseline elapsed-ms))
             (println (format "  %-10d %-15.2f %-15.0f %.2fx"
                              threads
                              elapsed-ms
                              ops-per-sec
                              (double (/ @baseline elapsed-ms)))))))))))

(defn- majavat-string-fn []
  (let [render-fn (majavat/build-renderer "majavat.template")]
    (fn [] (render-fn pre-render-context))))

(defn- majavat-is-fn []
  (let [render-fn (majavat/build-renderer "majavat.template"
                                          {:renderer (renderer/->InputStreamRenderer)})
        null-output-stream (OutputStream/nullOutputStream)]
    (fn []
      (.transferTo ^SequentialByteArrayInputStream
                   (render-fn pre-render-context)
                   null-output-stream))))

(defn- selmer-fn []
  (selmer/render-file "selmer.template" pre-render-context))

(defn- hiccup-fn []
  (hiccup-template pre-render-context))

(deftest test-majavat-parallel
  (benchmark-engine "Majavat - String" (majavat-string-fn)))

(deftest test-majavat-is-parallel
  (benchmark-engine "Majavat - InputStream" (majavat-is-fn)))

(deftest test-v-thread-majavat-parallel
  (benchmark-engine "Majavat - String - virtual threads" virtual-executor (majavat-string-fn)))

(deftest test-v-thread-majavat-is-parallel
  (benchmark-engine "Majavat - InputStream - virtual threads" virtual-executor (majavat-is-fn)))

(deftest test-selmer-parallel
  (benchmark-engine "Selmer" selmer-fn))

(deftest test-v-threads-selmer-parallel
  (benchmark-engine "Selmer - virtual threads" virtual-executor selmer-fn))

(deftest test-hiccup-parallel
  (benchmark-engine "Hiccup" hiccup-fn))

(deftest test-v-threads-hiccup-parallel
  (benchmark-engine "Hiccup - virtual threads" virtual-executor hiccup-fn))
