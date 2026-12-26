# Lab page for the HoloLens study

Copy of `lab.html` from the `gh-pages` branch, with everything it needs, so it can be opened
straight from this folder on the lab PC.

1. Start the AR_Stress app on the HoloLens and note its IP address
   (HoloLens: Settings → Network & Internet → Wi-Fi → Properties).
2. Open `lab.html` from this folder in Chrome or Edge, with the address added, e.g.
   `file:///C:/Users/<you>/GIT/ARStress/03%20HoloLens/LabPage/lab.html?hl=192.168.0.23`
3. The dot in the bottom-right corner (experimenter view only) turns green when the HoloLens is connected.

Open it from disk (`file://`) or plain `http://`. Browsers block the HoloLens connection from `https` pages,
so the GitHub Pages copy cannot talk to the HoloLens.
The PC and the HoloLens must be on the same network.
