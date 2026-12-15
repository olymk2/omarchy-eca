(ns pins-test
  "Guards the supply-chain pinning: every runtime binary the installers can
  fetch must be pinned to an exact version and SHA-256 in pinned-versions.txt,
  and nothing may resolve \"latest\" at runtime."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(defn- slurp-root [f] (slurp (str root "/" f)))

(def pins
  (->> (str/split-lines (slurp-root "pinned-versions.txt"))
       (map str/trim)
       (remove #(or (str/blank? %) (str/starts-with? % "#")))
       (map #(str/split % #"\s+"))))

(deftest pin-file-format
  (is (seq pins))
  (doseq [[c v p sha :as row] pins]
    (testing (str row)
      (is (= 4 (count row)))
      (is (#{"bb" "eca"} c))
      (is (re-matches #"\d+\.\d+\.\d+" v))
      (is (re-matches #"[0-9a-f]{64}" sha)))))

(deftest every-supported-platform-is-pinned
  (let [have (set (map (juxt first #(nth % 2)) pins))]
    (doseq [k [["bb" "linux-amd64-static"] ["bb" "linux-aarch64-static"]
               ["eca" "static-linux-amd64"] ["eca" "linux-aarch64"]]]
      (is (contains? have k) (str "missing pin " k)))))

(deftest no-duplicate-pins
  (let [ks (map (juxt first #(nth % 2)) pins)]
    (is (= (count ks) (count (set ks))))))

(deftest installers-never-resolve-latest
  (doseq [f ["eca_setup.sh" "eca_install.bb"]]
    (let [src (slurp-root f)]
      (is (not (re-find #"releases/latest" src)) (str f " must not query releases/latest"))
      (is (not (re-find #"api\.github\.com" src)) (str f " must not call the GitHub API"))
      (is (not (re-find #"\.sha256\"?\)|sha_url" src)) (str f " must not fetch a checksum from the release")))))

;; ---- consent: nothing is downloaded or installed without --install ---------

(defn- run-setup [& args]
  (let [home (str (fs/create-temp-dir {:prefix "eca-setup-test"}))
        r    @(p/process (into ["bash" (str root "/eca_setup.sh")] args)
                         {:out :string :err :string
                          :extra-env {"HOME" home "XDG_CACHE_HOME" (str home "/cache")
                                      "PATH" "/usr/bin:/bin"}})]
    {:home home :exit (:exit r)
     :steps (mapv #(json/parse-string % true) (remove str/blank? (str/split-lines (:out r))))}))

(deftest setup-defaults-to-read-only-check
  (when-not (or (fs/which "bb" {:paths ["/usr/bin" "/bin"]}) (fs/which "eca" {:paths ["/usr/bin" "/bin"]}))
    (doseq [args [[] ["--check"]]]
      (let [{:keys [home exit steps]} (apply run-setup args)
            plan (first (filter #(= "needs-install" (:step %)) steps))]
        (is (zero? exit))
        (is plan "reports a plan instead of installing")
        (is (= #{"Babashka" "ECA"} (set (map :what (:items plan)))))
        (doseq [{:keys [version dest url]} (:items plan)]
          (is (re-matches #"\d+\.\d+\.\d+" version))
          (is (str/starts-with? dest (str home "/.local/bin/")))
          (is (str/starts-with? url "https://github.com/")))
        (is (not-any? #(= "downloading" (:step %)) steps))
        (is (not (fs/exists? (str home "/.local"))) "nothing is created outside the cache dir")))))

(deftest updater-requires-explicit-apply
  (let [src (slurp-root "eca_install.bb")]
    (is (re-find #"\(def apply\? \(some #\{\"--apply\"\}" src))
    (is (re-find #"\(not apply\?\)\s+\{:status \"available\"" src)
        "without --apply the updater only reports")))

(deftest service-never-installs-without-confirmation
  (let [svc (slurp-root "Service.qml")]
    (is (re-find #"property string setupMode: \"--check\"" svc))
    (is (re-find #"property string updateMode: \"--check\"" svc))
    (is (= 1 (count (re-seq #"setupMode = \"--install\"" svc))) "only confirmInstall() selects --install")
    (is (= 1 (count (re-seq #"updateMode = \"--apply\"" svc))) "only applyUpdate() selects --apply")))
