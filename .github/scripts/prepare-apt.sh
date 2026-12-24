#!/usr/bin/env bash
# Prepares apt on an Ubuntu runner, so that a slow mirror does not use up the
# job. On some runners the default Azure mirror sends 0.1 MB/s instead of
# 25 MB/s, and installing the system packages takes over 20 minutes.
#   - a stalled download is given up after 30 seconds and tried again
#   - when the Azure mirror is slow, the main Ubuntu archive is used instead,
#     if it is faster
# It never fails the job: without it, apt works as before.
# APT_DIR, SLOW_HOST and FAST_HOST can be set for a test.

apt_dir="${APT_DIR:-/etc/apt}"
slow_host="${SLOW_HOST:-azure.archive.ubuntu.com}"
fast_host="${FAST_HOST:-archive.ubuntu.com}"
enough=2000000 # bytes per second

as_root() { if [ -w "$apt_dir" ]; then "$@"; else sudo "$@"; fi; }

printf '%s\n' 'Acquire::Retries "5";' 'Acquire::http::Timeout "30";' 'Acquire::https::Timeout "30";' |
  as_root tee "$apt_dir/apt.conf.d/99-ci-retries" > /dev/null

codename="$(. /etc/os-release && echo "$VERSION_CODENAME")"

# Bytes per second of a package index of 1 to 2 MB, or 0 when it fails. A
# download cut off after 8 seconds still reports its speed.
speed() {
  local out code bytes
  out="$(curl -sL --connect-timeout 5 --max-time 8 -o /dev/null -w '%{http_code} %{speed_download}' \
    "http://$1/ubuntu/dists/$codename/main/binary-amd64/Packages.gz")"
  read -r code bytes <<< "$out"
  if [ "$code" = 200 ]; then echo "${bytes%.*}"; else echo 0; fi
}

slow="$(speed "$slow_host")"
echo "$slow_host: $slow bytes per second"
if [ "$slow" -lt "$enough" ]; then
  fast="$(speed "$fast_host")"
  echo "$fast_host: $fast bytes per second"
  if [ "$fast" -gt "$slow" ]; then
    files="$(grep -rlF "$slow_host" "$apt_dir" 2> /dev/null)"
    for file in $files; do
      as_root sed -i "s#${slow_host//./\\.}#$fast_host#g" "$file"
      echo "$file now uses $fast_host"
    done
  fi
fi
exit 0
