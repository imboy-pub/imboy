#!/usr/bin/env python3
"""Validate and package the operator-reviewed four-image release evidence."""
import argparse,datetime as dt,gzip,hashlib,importlib.util,json,re,sys,tarfile
from pathlib import Path,PurePosixPath
ROOT=Path(__file__).resolve().parents[2]
SPEC=importlib.util.spec_from_file_location("validator",ROOT/"scripts/release/validation/validate_release_evidence.py")
V=importlib.util.module_from_spec(SPEC);SPEC.loader.exec_module(V)
VERSION=re.compile(r"^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)(-[0-9A-Za-z-]+(\.[0-9A-Za-z-]+)*)?$")
IMAGE=re.compile(r"^ghcr\.io/imboy-pub/imboy-(backend|admin|widget|pg18)@sha256:[0-9a-f]{64}$")
def build(evidence_path,version,images,output):
 if not VERSION.fullmatch(version): raise ValueError("invalid semantic version")
 expected_components=("backend","admin","widget","pg18")
 if len(images)!=4 or any(not IMAGE.fullmatch(x) for x in images): raise ValueError("four immutable GHCR digest references required")
 actual_components=tuple(IMAGE.fullmatch(x).group(1) for x in images)
 if actual_components!=expected_components: raise ValueError("image references must be exactly backend, admin, widget, pg18 in promotion CLI order")
 evidence_path=evidence_path.resolve(strict=True);root=evidence_path.parent.resolve(strict=True)
 data=json.loads(evidence_path.read_text(encoding="utf-8"),object_pairs_hook=V.unique_object)
 failures=V.validate_release(data,version,images,dt.datetime.now(dt.timezone.utc).date(),root)
 if failures: raise ValueError("release evidence blocked: "+"; ".join(failures))
 members={"release-evidence.json":evidence_path}
 for name in V.OBLIGATIONS:
  item=data["reviews"][name]
  if item["status"]!="READY": continue
  rel=PurePosixPath(item["evidence_path"])
  if rel.is_absolute() or not rel.parts or any(x in ("",".","..") for x in rel.parts): raise ValueError("unsafe attachment path")
  member_name=rel.as_posix()
  if member_name in members: raise ValueError("duplicate evidence attachment path")
  source=root
  for part in rel.parts:
   source=source/part
   if source.is_symlink(): raise ValueError("symlink attachments are forbidden")
  source=source.resolve(strict=True);source.relative_to(root)
  if not source.is_file(): raise ValueError("attachment must be a regular file")
  members[member_name]=source
 if sum(x.stat().st_size for x in members.values())>100*1024*1024: raise ValueError("evidence bundle exceeds 100 MiB")
 output.parent.mkdir(parents=True,exist_ok=True)
 if output.is_symlink(): raise ValueError("output path must not be a symlink")
 output=output.parent.resolve(strict=True)/output.name
 if output in {source.resolve(strict=True) for source in members.values()}:
  raise ValueError("output path must not overwrite evidence inputs")
 if output.exists(): raise ValueError("output path already exists; choose a new destination")
 with output.open("xb") as raw:
  with gzip.GzipFile(filename="",fileobj=raw,mode="wb",mtime=0) as gz:
   with tarfile.open(fileobj=gz,mode="w|") as tar:
    for name,source in sorted(members.items()):
     info=tarfile.TarInfo(name);info.size=source.stat().st_size;info.mode=0o644;info.uid=info.gid=0;info.uname=info.gname="";info.mtime=0
     with source.open("rb") as stream: tar.addfile(info,stream)
 return output
def main():
 p=argparse.ArgumentParser(description=__doc__);p.add_argument("evidence_file",type=Path);p.add_argument("version");p.add_argument("images",nargs=4);p.add_argument("--output",type=Path);a=p.parse_args()
 try: out=build(a.evidence_file,a.version,a.images,a.output or Path("imboy-release-evidence-"+a.version+".tar.gz"))
 except (OSError,RuntimeError,ValueError,KeyError,TypeError) as e: print("BLOCKED: "+str(e),file=sys.stderr);return 1
 print("PASS "+str(out));print("SHA256="+hashlib.sha256(out.read_bytes()).hexdigest());return 0
if __name__=="__main__": raise SystemExit(main())
