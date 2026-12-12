# syntax=docker/dockerfile:1
FROM clojure:temurin-21-tools-deps

WORKDIR /repo
COPY deps.edn ./
# Resolve the existing REPL dependencies without starting nREPL.
RUN clojure -Srepro -Sdeps '{:mvn/local-repo "/opt/m2"}' -A:repl -Spath > /opt/classpath
COPY src/ src/
COPY resources/ resources/

COPY <<'BASH' /opt/run-ci
set -eu
shopt -s globstar nullglob
classpath=$(cat /opt/classpath)
files=(src/**/*.clj)
if ((${#files[@]} == 0)); then
  echo 'No Clojure files found' >&2
  exit 1
fi

TIMEFORMAT='Wall time: %3R s'
failed=0
for file in "${files[@]}"; do
  printf '\n%s\n' "$file"
  if time timeout -k 2s 60s env CI_FILE="$file" \
      java -Xmx512m -XX:ActiveProcessorCount=2 -cp "$classpath" clojure.main \
      -e '(try (load-file (System/getenv "CI_FILE")) nil (finally (shutdown-agents)))' >/dev/null; then
    echo OK
  else
    status=$?
    if ((status == 124)); then
      echo TIMEOUT
    else
      echo "ERROR ($status)"
    fi
    failed=1
  fi
done
exit "$failed"
BASH

USER 10001:10001
CMD ["bash", "/opt/run-ci"]
