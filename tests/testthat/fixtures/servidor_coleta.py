"""API local de duas paginas. Registra o intervalo de cada consulta."""
import json
import sys
import time
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

root = Path(sys.argv[1])
lock = threading.Lock()
active = 0
barrier = threading.Barrier(4, timeout=15)


class API(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        global active
        q = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        sigla = self.path.strip('/')
        page = 2 if 'search_after' in q else 1
        with lock:
            active += 1
            peak = active
        start = time.monotonic()
        if page == 1 and sigla != 'TJBA' and (root / 'slow').exists():
            barrier.wait()
        delay = float((root / 'delay').read_text())
        time.sleep(delay * (5 if sigla == 'TJAC' and (root / 'slow').exists() else 1))
        key = f'{sigla}-{page}'
        code = 200
        if page == 2 and q['search_after'] != [1, sigla + '-1']:
            code = 400
        if page == 2 and (root / sigla).exists():
            code = int((root / sigla).read_text())
        data = json.dumps({'hits': {'total': {'value': 2, 'relation': 'eq'},
                           'hits': [{'_source': {'id': key}, 'sort': [page, key]}]}}).encode()
        with lock:
            active -= 1
            with (root / 'log').open('a') as f:
                print(sigla, page, start, time.monotonic(), peak, code, file=f)
        self.send_response(code)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)


server = ThreadingHTTPServer(('127.0.0.1', 0), API)
(root / 'port').write_text(str(server.server_port))
server.serve_forever()
