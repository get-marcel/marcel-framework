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

USER marcel
VOLUME /data
EXPOSE 8080

# Exec form: java receives SIGTERM and releases its S3 lease.
ENTRYPOINT ["java", \
  "-XX:MaxRAMPercentage=50", \
  "-XX:+UseCompactObjectHeaders", \
  "--enable-native-access=ALL-UNNAMED", \
  "-jar", "/opt/marcel/app.jar"]
