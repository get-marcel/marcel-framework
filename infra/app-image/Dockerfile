# Runs one app on its own, without a hosting platform.
# The build context is the output directory of infra/build-app.sh.
FROM eclipse-temurin:25.0.5.1_2-jre@sha256:daac5882d913911e9e6a8636545b89fa774963a97a2f18f57825d288246ff15a

RUN useradd --system --uid 10001 marcel \
  && mkdir -p /data && chown marcel /data

COPY app.jar /opt/marcel/app.jar
COPY web /opt/marcel/web

ENV MARCEL_PORT=8080 \
  MARCEL_WEB_DIR=/opt/marcel/web \
  MARCEL_REQUIRE_PUBLISHED_INDEX=1 \
  MARCEL_PROMOTION=at-boot \
  MARCEL_DB_PATH=/data/app.db \
  MARCEL_FILE_STORAGE_ROOT=/data/files

# Java refuses the cache unless the jar and both options match ENTRYPOINT's.
RUN training="$(mktemp -d)" \
  && { MARCEL_APP_NAME=startup-cache MARCEL_APP_PUBLIC_URL=http://localhost/ \
    MARCEL_AUTH_SECRET="$(head -c 32 /dev/urandom | base64)" \
    MARCEL_DB_PATH="$training/app.db" MARCEL_FILE_STORAGE_ROOT="$training/files" \
    # A default heap over 32 GB, on a big build machine, breaks the cache.
    java -Xmx512m -XX:+UseCompactObjectHeaders --enable-native-access=ALL-UNNAMED \
      -XX:AOTCacheOutput=/opt/marcel/startup.aot \
      -cp /opt/marcel/app.jar marcel.server.StartupCacheTrainer \
    && gzip -1 /opt/marcel/startup.aot \
    || { rm -f /opt/marcel/startup.aot* \
      && echo "WARNING: no startup cache, so this app will start slower" >&2; }; } \
  && rm -rf "$training"

USER marcel
VOLUME /data
EXPOSE 8080

# exec: java receives SIGTERM and releases its S3 lease.
# The cache is compressed because small hosts read their disk slowly.
ENTRYPOINT ["sh", "-c", "\
  gzip -dc /opt/marcel/startup.aot.gz >/tmp/startup.aot || rm -f /tmp/startup.aot; \
  exec java \
    -XX:AOTCache=/tmp/startup.aot \
    -XX:MaxRAMPercentage=50 \
    -XX:+UseCompactObjectHeaders \
    --enable-native-access=ALL-UNNAMED \
    -jar /opt/marcel/app.jar \"$@\"", "sh"]
