"""One short, test-only native fixture suspension; exact process identity required."""
import os
import signal
import sys
from pathlib import Path

def proc(pid):
    p = Path(f"/proc/{pid}")
    stat = (p/"stat").read_text().rsplit(")",1)[1].split()
    # stat fields after comm: state, ppid, ..., starttime (22nd field)
    return int(stat[1]), stat[19], (p/"exe").resolve(strict=True)

def exact_root(data, exe, pid):
    data, exe = data.resolve(strict=True), exe.resolve(strict=True)
    if (data/"postmaster.pid").read_text().splitlines()[0] != str(pid):
        raise ValueError("owned postmaster pid differs")
    if Path(f"/proc/{pid}/cwd").resolve(strict=True) != data or proc(pid)[2] != exe:
        raise ValueError("not the owned native PG fixture")
    return exe

def main():
    action, data, exe, pid, receipt = sys.argv[1:]
    data, exe, pid, receipt = Path(data), Path(exe), int(pid), Path(receipt)
    if action == "pause":
        executable=exact_root(data,exe,pid)
        if receipt.exists():
            raise ValueError("pause receipt already exists")
        stopped=[]
        try:
            def stop(n):
                parent,start,actual=proc(n)
                if actual != executable:
                    raise ValueError("foreign executable within process tree")
                # Persist identity before sending SIGSTOP so the finally/trap can restore it.
                with receipt.open("a") as f:
                    f.write(f"{n} {start}\n"); f.flush(); os.fsync(f.fileno())
                stopped.append((n,start))
                os.kill(n,signal.SIGSTOP)
            stop(pid)
            # Root stops accepting new clients; walk only descendants whose parent
            # is already in the admitted owned tree. A vanished child is harmless.
            while True:
                before=len(stopped); admitted={n for n,_ in stopped}
                for entry in Path("/proc").iterdir():
                    if not entry.name.isdigit() or int(entry.name) in admitted:
                        continue
                    try:
                        pp,_,_=proc(int(entry.name))
                        if pp in admitted:
                            stop(int(entry.name))
                    except (FileNotFoundError,ProcessLookupError,PermissionError):
                        continue
                if len(stopped)==before:break
            if len(stopped)<2:raise ValueError("no owned backend process observed")
        except BaseException:
            for n,start in reversed(stopped):
                try:
                    if proc(n)[1]==start: os.kill(n,signal.SIGCONT)
                except (FileNotFoundError,ProcessLookupError):
                    pass
            raise
    elif action == "resume":
        executable=exact_root(data,exe,pid)
        rows=[line.split() for line in receipt.read_text().splitlines()]
        if not rows or int(rows[0][0])!=pid:
            raise ValueError("invalid pause receipt")
        for n,start in reversed(rows):
            n=int(n)
            try:
                _,actual_start,actual_exe=proc(n)
                if (start,executable)==(actual_start,actual_exe):
                    os.kill(n,signal.SIGCONT)
            except (FileNotFoundError,ProcessLookupError):
                pass
    else:
        raise ValueError("invalid action")

if __name__ == "__main__":
    main()
