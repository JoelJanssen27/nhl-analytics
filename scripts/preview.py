"""Preview the built site at http://localhost:8771 with the same security headers it gets when live."""
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

SITE = Path(__file__).resolve().parent.parent / "site"


class Handler(SimpleHTTPRequestHandler):
    def translate_path(self, path):
        # Like Cloudflare Pages, /ratings serves ratings.html.
        found = Path(super().translate_path(path))
        page = found.with_name(found.name + ".html")
        return str(page if not found.exists() and page.exists() else found)

    def end_headers(self):
        for line in (SITE / "_headers").read_text(encoding="utf-8").splitlines()[1:]:
            if ":" in line:
                name, value = line.strip().split(": ", 1)
                self.send_header(name, value)
        self.send_header("Cache-Control", "no-store")
        super().end_headers()


ThreadingHTTPServer(("127.0.0.1", 8771), partial(Handler, directory=str(SITE))).serve_forever()
