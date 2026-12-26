# Study server

One small program for the lab: it **hosts the study page**, **stores every session**, and **connects the page with the HoloLens app**.

## Start it (on the lab PC)

Needs Python (already installed) and `uv` (`pip install uv`, remove later with `pip uninstall uv`).

```
cd "03 HoloLens/StudyServer"
python -m uv run server.py --admin-key <choose-a-key>
```

It prints two addresses:

- **Study page:** `http://<lab-PC-IP>:8080/` — open this on the participant's screen.
  Add a participant ID if you like: `http://<lab-PC-IP>:8080/?pid=P01`
- **Data:** `http://localhost:8080/admin?key=<your key>` — list of sessions, downloads (all boards as CSV, everything as JSON).

Sessions are saved in `data/sessions/` (one JSON file per session) — automatically after every block and in full at the end.
`data/` is excluded from git: **participant data never goes to GitHub.**

## HoloLens

Start the AR_Stress app on the HoloLens. On the same network it finds the server by itself
(the server announces itself every 2 seconds). The status line in the corner of the study page
(experimenter view only) shows `● server · ● HoloLens ×1` when everything is connected; several HoloLenses can connect at once.

If the lab network blocks the announcement, set the address in Unity
(StudyApp → StudyLink → Server Url, e.g. `ws://192.168.0.10:8080/ws?role=hololens`) and rebuild.

## Reaching it from outside the lab (optional)

The server only listens on the local network. To give coauthors an https link without any hosting costs,
run a free tunnel such as Tailscale Funnel or Cloudflare Tunnel on the same PC and point it at port 8080.
The page then connects through `wss://` automatically. Check first that this fits your data-protection approval.

## When the study is over

Copy `data/` to your project storage, then stop the server. Remove `uv` if you no longer need it (`pip uninstall uv`).
