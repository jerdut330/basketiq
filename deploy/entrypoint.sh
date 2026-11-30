#!/bin/sh
set -eu

if [ "$(id -u)" = 0 ]; then
  install -d -o basketiq -g basketiq "${MBA_STORAGE_DIR}" "${R_USER_CACHE_DIR}"
  export HOME=/home/basketiq
  exec setpriv --reuid=basketiq --regid=basketiq --init-groups "$@"
fi

exec "$@"
