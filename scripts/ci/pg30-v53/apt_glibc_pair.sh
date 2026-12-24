#!/usr/bin/env bash
# Extend only the fixture reproduction lock, never the immutable publisher MANIFEST.
# Apt can also upgrade libc-bin as part of the Essential glibc transition
# even though libc-bin is not a forward dependency of libc6.
set -euo pipefail
[[ $# == 3 && -f $1 && ! -L $1 && -f $2 && ! -L $2 && ! -e $3 && ! -L $3 ]] || exit 2
umask 077
LC_ALL=C awk -F '\t' '
  NR==FNR {
    if(FNR!=1 || NF!=3 || $1!="libc-bin" || $2 !~ /^[0-9][0-9A-Za-z.+:~_-]{0,127}$/ || $3!="amd64") invalid=1
    companion=$0; paired_version=$2; next
  }
  FNR==1 {
    if($0!="package\tversion\tarchitecture") invalid=1
    print; next
  }
  $1=="libc6" {
    if(++libc!=1 || NF!=3 || $2!=paired_version || $3!="amd64") invalid=1
  }
  $1=="libc-bin" {
    if(++already!=1 || $0!=companion) invalid=1
  }
  { print }
  END {
    if(invalid || !libc || !companion) exit 2
    if(!already) print companion
  }' "$2" "$1" > "$3" || {
    rm -f -- "$3"
    printf 'PG30_APT_REFUSED:glibc_pair_binding\n' >&2
    exit 2
}
