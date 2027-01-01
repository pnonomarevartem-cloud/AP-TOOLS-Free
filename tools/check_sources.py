"""Dependency-free checks. Not an AutoLISP interpreter or safety guarantee."""
from pathlib import Path
import argparse,hashlib,json,re,sys

ROOT=Path(__file__).resolve().parents[1]
def balance(source):
    depth=0;string=False;escape=False;comment=False
    for ch in source:
        if comment:
            if ch in "\r\n":comment=False
        elif string:
            if escape:escape=False
            elif ch=="\\":escape=True
            elif ch=='"':string=False
        elif ch==";":comment=True
        elif ch=='"':string=True
        elif ch=="(":depth+=1
        elif ch==")":
            depth-=1
            if depth<0:return False
    return depth==0 and not string and not escape

def main():
    parser=argparse.ArgumentParser()
    parser.add_argument("--verify-release",action="store_true")
    args=parser.parse_args()
    manifest=json.loads((ROOT/"source-manifest.json").read_text(encoding="utf-8"))
    rows=manifest["sources"]
    expected={row["file"] for row in rows}
    actual={p.relative_to(ROOT).as_posix() for p in (ROOT/"lisp").glob("*.lsp")}
    errors=[]
    if len(rows)!=9 or len(expected)!=9 or actual!=expected:errors.append("Expected exactly the nine release source files.")
    for row in rows:
        path=ROOT/row["file"]
        if not path.is_file():errors.append(f"{path.name}: missing");continue
        raw=path.read_bytes()
        if not raw.isascii():errors.append(f"{path.name}: not ASCII");continue
        text=raw.decode("ascii")
        if not balance(text):errors.append(f"{path.name}: unbalanced syntax")
        commands=re.findall(r"(?im)^\s*\(defun\s+c:([a-z0-9_-]+)\b",text)
        if [c.upper() for c in commands]!=[row["command"]]:
            errors.append(f"{path.name}: unexpected public command declaration")
        if args.verify_release and (len(raw)!=row["bytes"] or hashlib.sha256(raw).hexdigest()!=row["sha256"]):
            errors.append(f"{path.name}: release hash mismatch")
    for e in errors:print(e,file=sys.stderr)
    print(f"{len(rows)} source files checked; errors={len(errors)}")
    return bool(errors)

if __name__=="__main__":raise SystemExit(main())
