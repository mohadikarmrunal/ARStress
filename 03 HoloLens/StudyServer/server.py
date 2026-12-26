# /// script
# requires-python = ">=3.9"
# dependencies = ["aiohttp>=3.9"]
# ///
"""
Study server for the board-inspection experiment. One small program that
  1. serves the study page (everything in ./site),
  2. stores every session the page sends (./data/sessions/<session>.json),
  3. relays messages between the page and the HoloLens app (WebSocket /ws),
  4. announces itself on the local network so the HoloLens finds it without typing an address.

Run on the lab PC (uv reads the dependency list above, nothing is installed globally):
    uv run server.py                 # http://<this-PC>:8080/
    uv run server.py --port 8080 --admin-key mysecret

Data:      open  http://<this-PC>:8080/admin?key=<admin-key>  to list and download sessions.
HoloLens:  finds the server by itself on the same network (UDP broadcast on port 8766).
"""
import argparse
import asyncio
import json
import re
import secrets
import socket
import time
from datetime import datetime
from pathlib import Path

from aiohttp import WSMsgType, web

ROOT = Path(__file__).resolve().parent
SITE = ROOT / "site"
DATA = ROOT / "data"
SESSIONS = DATA / "sessions"
RELAY_LOG = DATA / "relay_log.jsonl"
SAFE_ID = re.compile(r"^[A-Za-z0-9_\-]{1,80}$")

peers = {"page": set(), "hololens": set()}


def now_iso():
    return datetime.now().isoformat(timespec="milliseconds")


def log_relay(role, text):
    with RELAY_LOG.open("a", encoding="utf-8") as f:
        f.write(json.dumps({"server_time": now_iso(), "from": role, "msg": text}) + "\n")


# ---------------------------------------------------------------- pages
async def index(request):
    return web.FileResponse(SITE / "lab.html")


# ---------------------------------------------------------------- data
async def save_session(request):
    try:
        body = await request.json()
    except Exception:
        return web.json_response({"ok": False, "error": "invalid JSON"}, status=400)
    sid = str(body.get("sid", ""))
    if not SAFE_ID.match(sid):
        return web.json_response({"ok": False, "error": "invalid session id"}, status=400)
    body["server_received"] = now_iso()
    path = SESSIONS / f"{sid}.json"
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(body, ensure_ascii=False, indent=1), encoding="utf-8")
    tmp.replace(path)  # atomic: a later save of the same session replaces the earlier one
    return web.json_response({"ok": True, "final": bool(body.get("final"))})


def check_key(request):
    key = request.app["admin_key"]
    if request.query.get("key") != key:
        raise web.HTTPForbidden(text="Add ?key=<admin key> to the address.")


async def admin(request):
    check_key(request)
    rows = []
    for p in sorted(SESSIONS.glob("*.json"), key=lambda x: x.stat().st_mtime, reverse=True):
        try:
            d = json.loads(p.read_text(encoding="utf-8"))
        except Exception:
            continue
        data = d.get("data", {})
        rows.append(
            f"<tr><td>{p.stem}</td><td>{d.get('pid','')}</td><td>{data.get('condition','')}</td>"
            f"<td>{'complete' if d.get('final') else 'in progress / partial'}</td>"
            f"<td>{len(data.get('boards', []))}</td><td>{d.get('server_received','')}</td>"
            f"<td><a href='/admin/session/{p.stem}?key={request.query['key']}'>JSON</a></td></tr>"
        )
    k = request.query["key"]
    html = f"""<!doctype html><meta charset=utf-8><title>Study data</title>
<style>body{{font:14px system-ui;margin:24px}}table{{border-collapse:collapse}}td,th{{border:1px solid #ccc;padding:4px 8px}}</style>
<h1>Study sessions ({len(rows)})</h1>
<p><a href='/admin/export.csv?key={k}'>Download all boards (CSV)</a> ·
<a href='/admin/export.json?key={k}'>Download everything (JSON)</a> ·
HoloLens connected now: {len(peers['hololens'])} · pages connected now: {len(peers['page'])}</p>
<table><tr><th>Session</th><th>Participant</th><th>Condition</th><th>Status</th><th>Boards</th><th>Last saved</th><th></th></tr>
{''.join(rows)}</table>"""
    return web.Response(text=html, content_type="text/html")


async def admin_session(request):
    check_key(request)
    sid = request.match_info["sid"]
    if not SAFE_ID.match(sid):
        raise web.HTTPNotFound()
    p = SESSIONS / f"{sid}.json"
    if not p.exists():
        raise web.HTTPNotFound()
    return web.FileResponse(p, headers={"Content-Disposition": f'attachment; filename="{sid}.json"'})


def all_sessions():
    out = []
    for p in sorted(SESSIONS.glob("*.json")):
        try:
            out.append(json.loads(p.read_text(encoding="utf-8")))
        except Exception:
            pass
    return out


async def export_json(request):
    check_key(request)
    return web.Response(
        text=json.dumps(all_sessions(), ensure_ascii=False, indent=1),
        content_type="application/json",
        headers={"Content-Disposition": 'attachment; filename="all_sessions.json"'},
    )


async def export_csv(request):
    check_key(request)
    rows = []
    for s in all_sessions():
        for b in s.get("data", {}).get("boards", []):
            rows.append({"session": s.get("sid"), "pid": s.get("pid", ""), "final": s.get("final", False),
                         "condition": s.get("data", {}).get("condition", ""), **b})
    keys = []
    for r in rows:
        for k in r:
            if k not in keys:
                keys.append(k)
    lines = [",".join(keys)] + [",".join(json.dumps(r.get(k, "")) for k in keys) for r in rows]
    return web.Response(text="\n".join(lines), content_type="text/csv",
                        headers={"Content-Disposition": 'attachment; filename="all_boards.csv"'})


# ---------------------------------------------------------------- relay
async def ws_handler(request):
    role = request.query.get("role", "page")
    if role not in peers:
        role = "page"
    other = "hololens" if role == "page" else "page"
    ws = web.WebSocketResponse(heartbeat=20)
    await ws.prepare(request)
    peers[role].add(ws)
    print(f"[{now_iso()}] {role} connected ({len(peers[role])})")
    # tell everyone how many devices are on each side
    await broadcast_status()
    try:
        async for msg in ws:
            if msg.type != WSMsgType.TEXT:
                continue
            log_relay(role, msg.data)
            for peer in list(peers[other]):
                try:
                    await peer.send_str(msg.data)
                except Exception:
                    peers[other].discard(peer)
    finally:
        peers[role].discard(ws)
        print(f"[{now_iso()}] {role} disconnected ({len(peers[role])})")
        await broadcast_status()
    return ws


async def broadcast_status():
    status = json.dumps({"type": "server_status", "hololens": len(peers["hololens"]), "pages": len(peers["page"])})
    for group in peers.values():
        for peer in list(group):
            try:
                await peer.send_str(status)
            except Exception:
                group.discard(peer)


# ---------------------------------------------------------------- discovery
async def announce(port, udp_port):
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    sock.setsockopt(socket.SOL_SOCKET, socket.SO_BROADCAST, 1)
    msg = f"ARSTRESS_SERVER {port}".encode()
    while True:
        try:
            sock.sendto(msg, ("255.255.255.255", udp_port))
        except Exception:
            pass
        await asyncio.sleep(2)


def lan_ip():
    s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        s.connect(("10.255.255.255", 1))
        return s.getsockname()[0]
    except Exception:
        return "127.0.0.1"
    finally:
        s.close()


# ---------------------------------------------------------------- main
def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--port", type=int, default=8080)
    ap.add_argument("--udp-port", type=int, default=8766)
    ap.add_argument("--admin-key", default=None)
    args = ap.parse_args()
    SESSIONS.mkdir(parents=True, exist_ok=True)
    key = args.admin_key or secrets.token_urlsafe(8)

    app = web.Application(client_max_size=50 * 1024 * 1024)
    app["admin_key"] = key
    app.router.add_get("/", index)
    app.router.add_post("/api/session", save_session)
    app.router.add_get("/ws", ws_handler)
    app.router.add_get("/admin", admin)
    app.router.add_get("/admin/session/{sid}", admin_session)
    app.router.add_get("/admin/export.json", export_json)
    app.router.add_get("/admin/export.csv", export_csv)
    app.router.add_static("/", SITE, show_index=False)

    async def on_start(app):
        app["announcer"] = asyncio.create_task(announce(args.port, args.udp_port))

    app.on_startup.append(on_start)
    ip = lan_ip()
    print(f"Study page:   http://{ip}:{args.port}/      (on this PC: http://localhost:{args.port}/)")
    print(f"Data:         http://localhost:{args.port}/admin?key={key}")
    print(f"Sessions are saved in {SESSIONS}")
    web.run_app(app, host="0.0.0.0", port=args.port, print=None)


if __name__ == "__main__":
    main()
