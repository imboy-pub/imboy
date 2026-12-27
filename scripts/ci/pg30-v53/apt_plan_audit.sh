#!/usr/bin/env bash
# Diagnostics only. Never use the normalized report as installation authority.
set -euo pipefail
[[ $# == 2 && -f $1 && ! -L $1 && -f $2 && ! -L $2 ]] || exit 2
LC_ALL=C awk -F '\t' '
  function package(s) { return s ~ /^[a-z0-9][a-z0-9+.-]{0,127}$/ }
  function version(s) { return s ~ /^[0-9][0-9A-Za-z.+:~_-]{0,127}$/ }
  function report(kind,name,arch,wanted,seen,key) {
    key=kind FS name FS arch FS wanted FS seen
    if (!(key in reported) && ++count<=96) print "PG30_APT_PLAN",kind,name,arch,wanted,seen
    reported[key]=1
  }
  BEGIN { OFS="\t" }
  NR==FNR {
    if(FNR==1) next
    if(NF!=3 || !package($1) || !version($2) || ($3!="amd64" && $3!="all")) exit 2
    expected[$1]=$2; arches[$1]=$3; next
  }
  /^Inst |^Remv / {
    split($0,t," "); split(t[2],parts,":")
    name=parts[1]; arch=parts[2]; found=""
    if(!package(name)) next
    if(arch=="") {
      if(match($0, /\[(amd64|all)\]\)/)) arch=substr($0,RSTART+1,RLENGTH-3)
      else if(name in arches) arch=arches[name]
    }
    wanted=(name in expected ? expected[name] : "-")
    if(t[1]=="Remv") {
      if(arch=="") arch="-"
      if(arch=="amd64" || arch=="all" || arch=="-") report("remove",name,arch,wanted,"-")
      next
    }
    if(arch!="amd64" && arch!="all") next
    found=$0; if(!sub(/^[^(]*\(/,"",found)) next
    sub(/[ )].*$/,"",found)
    if(!version(found)) next
    if(!(name in expected)) report("outside_lock",name,arch,"-",found)
    else if(found!=wanted || arch!=arches[name]) report("binding_mismatch",name,arch,wanted,found)
  }' "$1" "$2"
