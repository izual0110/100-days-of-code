# syntax=docker/dockerfile:1
FROM clojure:temurin-21-tools-deps

WORKDIR /repo
COPY deps.edn ./
# Resolve the existing REPL dependencies without starting nREPL.
RUN clojure -Srepro -Sdeps '{:mvn/local-repo "/opt/m2"}' -A:repl -Spath > /opt/classpath
COPY src/ src/
COPY resources/ resources/

COPY <<'CLOJURE' /opt/run-ci.clj
(import '[java.io Writer]
        '[java.util.concurrent Callable Executors Future ScheduledExecutorService TimeUnit])

(def file-timeout-seconds 120)

(defn run-file [^ScheduledExecutorService watchdog file]
  (let [worker (Thread/currentThread)
        started (System/nanoTime)
        deadline (.schedule watchdog
                            ^Runnable (fn []
                                        (.println System/out (format "%s TIMEOUT (%d s)" file file-timeout-seconds))
                                        (doseq [frame (.getStackTrace worker)]
                                          (.println System/err (str "  at " frame)))
                                        (.flush System/out)
                                        (.halt (Runtime/getRuntime) 124))
                            file-timeout-seconds TimeUnit/SECONDS)
        failure (try
                  (binding [*out* (Writer/nullWriter)]
                    (load-file file))
                  nil
                  (catch Throwable error
                    error)
                  (finally
                    (.cancel deadline false)))
        elapsed (/ (- (System/nanoTime) started) 1e9)]
    (.println System/out (format "%s %s (%.3f s)" file (if failure "ERROR" "OK") elapsed))
    (when failure
      (.printStackTrace ^Throwable failure System/err))
    (nil? failure)))

(let [workers (Executors/newFixedThreadPool 10)
      watchdog (Executors/newSingleThreadScheduledExecutor)
      require-library clojure.core/require
      require-lock (Object.)
      passed? (try
                ;; Clojure files can require the same dependency concurrently.
                (with-redefs [clojure.core/require (fn [& args]
                                                     (locking require-lock
                                                       (apply require-library args)))]
                  (let [tasks (mapv (fn [file]
                                      (.submit workers ^Callable #(run-file watchdog file)))
                                    *command-line-args*)]
                    (every? true? (mapv (fn [^Future task] (.get task)) tasks))))
                (finally
                  (.shutdownNow workers)
                  (.shutdownNow watchdog)
                  (shutdown-agents)))]
  (when-not passed?
    (System/exit 1)))
CLOJURE

COPY <<'BASH' /opt/run-ci
set -eu
shopt -s globstar nullglob
classpath=$(cat /opt/classpath)
files=(src/**/*.clj)
if ((${#files[@]} == 0)); then
  echo 'No Clojure files found' >&2
  exit 1
fi

exec java -Xmx1g -XX:ActiveProcessorCount=4 \
  -Djdk.attach.allowAttachSelf=true -cp "$classpath" \
  clojure.main /opt/run-ci.clj "${files[@]}"
BASH

USER 10001:10001
CMD ["bash", "/opt/run-ci"]
