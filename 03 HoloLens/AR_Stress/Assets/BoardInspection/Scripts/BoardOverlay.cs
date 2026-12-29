// AR guidance overlay for the board-inspection study.
// Draws what the website's overlaySVG() draws: numbered area frames, an outline for every part,
// a direction arrow for capacitors, diodes and chips. No guidance for resistors (for now), no fills: lines only,
// thin, so the board stays clearly visible behind them.
// The overlay lies in this object's local XY plane, centred on the board, +X right, +Y up, facing -Z.
// Size is set by boardWidth (metres); everything is built from BoardLayout, so it matches the website.

using System.Collections.Generic;
using TMPro;
using UnityEngine;

namespace ARStress.BoardInspection
{
    [ExecuteAlways]
    public class BoardOverlay : MonoBehaviour
    {
        [Tooltip("Board type to draw: A, B or P (practice).")]
        public string boardType = "A";

        [Tooltip("Physical width of the board on the monitor, in metres.")]
        public float boardWidth = 0.240f;

        [Tooltip("Show or hide the guidance (Block 3 removal switches this off).")]
        public bool guidanceVisible = true;

        public Color guidanceColour = new Color(0.31f, 0.89f, 1f, 1f); // #4fe3ff, as on the website

        Transform root;
        string builtType;
        float builtWidth;
        Material lineMat, quadMat;

        static readonly Dictionary<PartType, Vector2> PartSize = new Dictionary<PartType, Vector2>
        {
            { PartType.R, new Vector2(48, 20) }, { PartType.C, new Vector2(44, 26) },
            { PartType.D, new Vector2(40, 18) }, { PartType.U, new Vector2(68, 44) }
        };

        float Scale => boardWidth / BoardLayout.Width;

        void OnEnable() { Rebuild(); }
        void OnDisable() { if (!Application.isPlaying && root != null) { DestroyImmediate(root.gameObject); root = null; } }

        void Update()
        {
            if (builtType != boardType || !Mathf.Approximately(builtWidth, boardWidth)) Rebuild();
            bool show = guidanceVisible || !Application.isPlaying;
            if (root != null && root.gameObject.activeSelf != show) root.gameObject.SetActive(show);
        }

        public void SetBoardType(string type) { boardType = type; Rebuild(); }
        public void SetVisible(bool visible) { guidanceVisible = visible; if (root != null) root.gameObject.SetActive(visible); }

        // Board units (x right, y down, origin top-left) -> local metres (centred, y up).
        Vector3 ToLocal(float x, float y, float z = 0f) =>
            new Vector3((x - BoardLayout.Width / 2f) * Scale, -(y - BoardLayout.Height / 2f) * Scale, z);

        public void Rebuild()
        {
            if (!BoardLayout.Seeds.ContainsKey(boardType)) return;
            if (root != null) { if (Application.isPlaying) Destroy(root.gameObject); else DestroyImmediate(root.gameObject); }
            for (int i = transform.childCount - 1; i >= 0; i--)                          // leftovers after a script reload
            { var c = transform.GetChild(i); if (c.name.StartsWith("Guidance_")) { if (Application.isPlaying) Destroy(c.gameObject); else DestroyImmediate(c.gameObject); } }
            EnsureMaterials();

            root = new GameObject("Guidance_" + boardType).transform;
            root.SetParent(transform, false);
            var layout = BoardLayout.Get(boardType);

            // Area frames and number badges.
            for (int a = 0; a < 6; a++)
            {
                float ax = BoardLayout.AreaX(a), ay = BoardLayout.AreaY(a);
                AddRect(ax + 3 + 117, ay + 3 + 104, 234, 208, 0, 2f, 0.9f, "Area" + (a + 1));
                AddQuad(ax + 20, ay + 17, 24, 18, 0, guidanceColour, 0.85f, -0.0005f, "Badge" + (a + 1));
                AddText((a + 1).ToString(), ax + 20, ay + 17, 12, new Color(0.02f, 0.19f, 0.23f), -0.001f);
            }

            // Parts.
            foreach (var p in layout.Parts)
            {
                if (p.Type == PartType.R) continue;                              // resistors: no guidance for now
                var dim = PartSize[p.Type];
                AddRect(p.X, p.Y, dim.x, dim.y, p.Angle, 2.5f, 1f, p.Label);
                AddArrow(p, dim);
            }

            // Corner label, as on the website.
            AddText("GUIDANCE · TYPE " + boardType, BoardLayout.Width - 80, BoardLayout.Height - 14, 10, guidanceColour, -0.001f);

            // generated each time from BoardLayout: never saved into the scene (it is only shown in the editor)
            foreach (var tr in root.GetComponentsInChildren<Transform>(true)) tr.gameObject.hideFlags = HideFlags.DontSave;
            root.gameObject.SetActive(guidanceVisible || !Application.isPlaying);   // always visible in the editor
            builtType = boardType;
            builtWidth = boardWidth;
        }

        void EnsureMaterials()
        {
            var shader = Shader.Find("Sprites/Default");
            if (lineMat == null) lineMat = new Material(shader);
            if (quadMat == null) quadMat = new Material(shader);
        }

        // Rectangle outline centred at (cx, cy) in board units, rotated clockwise by angle (SVG convention).
        void AddRect(float cx, float cy, float w, float h, int angle, float strokeUnits, float alpha, string name)
        {
            var go = new GameObject(name);
            go.transform.SetParent(root, false);
            var lr = go.AddComponent<LineRenderer>();
            lr.useWorldSpace = false;
            lr.loop = true;
            lr.positionCount = 4;
            lr.widthMultiplier = strokeUnits * Scale;
            lr.material = lineMat;
            var c = guidanceColour; c.a = alpha;
            lr.startColor = lr.endColor = c;
            lr.numCornerVertices = 2;
            var corners = new[] { new Vector2(-w / 2, -h / 2), new Vector2(w / 2, -h / 2), new Vector2(w / 2, h / 2), new Vector2(-w / 2, h / 2) };
            for (int i = 0; i < 4; i++)
            {
                var r = Rotate(corners[i], angle);
                lr.SetPosition(i, ToLocal(cx + r.x, cy + r.y));
            }
        }

        // Filled rectangle (quad) centred at (cx, cy).
        void AddQuad(float cx, float cy, float w, float h, int angle, Color colour, float alpha, float z, string name)
        {
            var go = GameObject.CreatePrimitive(PrimitiveType.Quad);
            go.name = name;
            var col = go.GetComponent<Collider>(); if (col != null) { if (Application.isPlaying) Destroy(col); else DestroyImmediate(col); }
            go.transform.SetParent(root, false);
            go.transform.localPosition = ToLocal(cx, cy, z);
            go.transform.localRotation = Quaternion.Euler(0, 0, -angle);
            go.transform.localScale = new Vector3(w * Scale, h * Scale, 1);
            var mr = go.GetComponent<MeshRenderer>();
            mr.sharedMaterial = quadMat;
            var mpb = new MaterialPropertyBlock();
            var c = colour; c.a = alpha;
            mpb.SetColor("_Color", c);
            mr.SetPropertyBlock(mpb);
        }

        // Triangle arrow at the "marked" end, pointing in the part's direction (as on the website).
        void AddArrow(BoardPart p, Vector2 dim)
        {
            var go = new GameObject(p.Label + "_arrow");
            go.transform.SetParent(root, false);
            var mf = go.AddComponent<MeshFilter>();
            var mr = go.AddComponent<MeshRenderer>();
            mr.sharedMaterial = quadMat;
            Vector2[] tri = { new Vector2(dim.x / 2 + 4, -6), new Vector2(dim.x / 2 + 13, 0), new Vector2(dim.x / 2 + 4, 6) };
            var verts = new Vector3[3];
            for (int i = 0; i < 3; i++) { var r = Rotate(tri[i], p.Angle); verts[i] = ToLocal(p.X + r.x, p.Y + r.y, -0.0005f); }
            var mesh = new Mesh { vertices = verts, triangles = new[] { 0, 1, 2, 0, 2, 1 } };
            mesh.RecalculateBounds();
            mf.sharedMesh = mesh;
            var mpb = new MaterialPropertyBlock();
            mpb.SetColor("_Color", guidanceColour);
            mr.SetPropertyBlock(mpb);
        }

        // Small panel with the three correct stripe colours next to each resistor.
        void AddStripes(BoardPart p)
        {
            float hx = p.Angle == 0 ? p.X - 30 : p.X + 16;
            float hy = p.Angle == 0 ? p.Y - 15 : p.Y - 24;
            AddQuad(hx + 14, hy - 3, 32, 14, 0, new Color(0.02f, 0.19f, 0.23f), 0.75f, -0.0006f, p.Label + "_stripebg");
            var set = BoardLayout.Stripes[p.Value];
            for (int i = 0; i < 3; i++)
            {
                ColorUtility.TryParseHtmlString(BoardLayout.ColourHex[set[i]], out var c);
                AddQuad(hx + 2 + i * 8 + 3, hy - 7 + 4.5f, 6, 9, 0, c, 1f, -0.0008f, p.Label + "_stripe" + (i + 1));
            }
        }

        void AddText(string text, float cx, float cy, float sizeUnits, Color colour, float z)
        {
            var go = new GameObject("Text_" + text);
            go.transform.SetParent(root, false);
            go.transform.localPosition = ToLocal(cx, cy, z);
            var tmp = go.AddComponent<TextMeshPro>();
            tmp.text = text;
            tmp.color = colour;
            tmp.alignment = TextAlignmentOptions.Center;
            tmp.fontStyle = FontStyles.Bold;
            tmp.enableWordWrapping = false;
            tmp.rectTransform.sizeDelta = new Vector2(200 * Scale, 30 * Scale);
            // TMP font size 1 is about 0.1 m tall in world units at scale 1; convert board units to that.
            tmp.fontSize = sizeUnits * Scale * 10f * 1.35f;
        }

        // Clockwise rotation in board coordinates (y down), matching SVG rotate().
        static Vector2 Rotate(Vector2 v, int angleDeg)
        {
            float r = angleDeg * Mathf.Deg2Rad, c = Mathf.Cos(r), s = Mathf.Sin(r);
            return new Vector2(v.x * c - v.y * s, v.x * s + v.y * c);
        }
    }
}
