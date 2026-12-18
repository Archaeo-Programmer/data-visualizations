"""Assemble the single-file Bihar artifact."""
import sys, pathlib, base64
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import OUT
B = pathlib.Path(sys.argv[1]); DEST = pathlib.Path(sys.argv[2])
b64 = base64.b64encode((OUT / "bihar.bin.gz").read_bytes()).decode()
DEST.write_text("\n".join([(B/"head.html").read_text(), (B/"body.html").read_text(),
                           f'<script>window.__CTDATA__="{b64}";</script>',
                           (B/"js.html").read_text()]))
print(f"[page] {DEST} -> {DEST.stat().st_size/1e6:.2f} MB")
