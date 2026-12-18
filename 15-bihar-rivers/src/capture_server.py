"""Serve the page and accept rendered frames posted back from the browser.

POST /frame/<n> writes out/frames/fNNNN.jpg; POST /frame/<set>/<n> writes
out/frames_<set>/fNNNN.jpg (e.g. the square layout uses set "square").

The renderer is WebGL, so frames have to come from a real browser. The page
draws each day at 1920x1080, composites the titles and readouts onto a 2D
canvas, and POSTs the result here; ffmpeg then encodes what lands on disk.
"""
import base64, pathlib, sys, re
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer

ROOT = pathlib.Path(__file__).resolve().parent.parent / "out"
FRAMES = ROOT / "frames"
FRAMES.mkdir(exist_ok=True)


class H(SimpleHTTPRequestHandler):
    def __init__(self, *a, **kw):
        super().__init__(*a, directory=str(ROOT), **kw)

    def log_message(self, *a):
        pass

    def do_POST(self):
        m = re.match(r"^/frame/(?:([a-z0-9]{1,16})/)?(\d+)$", self.path)
        if not m:
            self.send_response(404); self.end_headers(); return
        n = int(m.group(2))
        out = ROOT / f"frames_{m.group(1)}" if m.group(1) else FRAMES
        out.mkdir(exist_ok=True)
        raw = self.rfile.read(int(self.headers["Content-Length"])).decode()
        data = raw.split(",", 1)[1] if "," in raw else raw
        (out / f"f{n:04d}.jpg").write_bytes(base64.b64decode(data))
        self.send_response(204)
        self.send_header("Access-Control-Allow-Origin", "*")
        self.end_headers()

    def end_headers(self):
        self.send_header("Access-Control-Allow-Origin", "*")
        super().end_headers()


if __name__ == "__main__":
    port = int(sys.argv[1]) if len(sys.argv) > 1 else 8779
    print(f"serving {ROOT} on :{port}, frames -> {FRAMES}")
    ThreadingHTTPServer(("127.0.0.1", port), H).serve_forever()
