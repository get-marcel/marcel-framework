#!/usr/bin/env bash
# What the SDK's README asks for, installed the way each tool's page says.
set -euo pipefail
export DEBIAN_FRONTEND=noninteractive
step() { echo; echo "=== $(date -u +%T) $*"; }
step prerequisites
apt-get update -qq
apt-get install -y -qq openjdk-21-jdk-headless curl unzip docker.io openssl ca-certificates >/dev/null
java -version 2>&1 | head -1
step scala-cli
curl -sSLf https://scala-cli.virtuslab.org/get | sh || echo "INSTALLER FAILED $?"
export PATH="$PATH:$HOME/.local/share/coursier/bin:$HOME/.scala-cli/bin"
command -v scala-cli && scala-cli version
chmod 666 /var/run/docker.sock
step user
useradd -m dev
cp /in/marcel-sdk-*.tar.gz /in/as-dev.sh /home/dev/
chown -R dev /home/dev
su - dev -c "PATH='$PATH' bash /home/dev/as-dev.sh"
