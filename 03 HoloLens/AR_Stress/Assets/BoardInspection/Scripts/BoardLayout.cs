// Board layouts for the board-inspection study.
// Port of makeFamily()/mulberry32() from the test website (gh-pages/index.html),
// so the HoloLens draws exactly the same correct board as the website shows.
// Board coordinates are website SVG units: the board is 780 x 482, origin top-left, y down.

using System.Collections.Generic;

namespace ARStress.BoardInspection
{
    public enum PartType { R, C, D, U } // resistor, capacitor, diode, chip

    public class BoardPart
    {
        public int Id;
        public PartType Type;
        public string Label;     // e.g. "R1", "U2"
        public int Area;         // 0..5, shown to participants as 1..6
        public float X, Y;       // centre in board units
        public int Angle;        // 0, 90, 180, 270 (clockwise, as in the SVG)
        public int Value = -1;   // resistor stripe set index into BoardLayout.Stripes, -1 otherwise
    }

    public class BoardLayout
    {
        public const float Width = 780f;
        public const float Height = 482f;

        public static readonly Dictionary<string, uint> Seeds = new Dictionary<string, uint>
        {
            { "A", 1101 }, { "B", 2202 }, { "P", 3303 }
        };

        // Resistor stripe colours (same order as RV on the website).
        public static readonly string[][] Stripes =
        {
            new[] { "brown", "black", "red" },     // 1 kOhm
            new[] { "red", "red", "red" },         // 2.2 kOhm
            new[] { "yellow", "violet", "red" },   // 4.7 kOhm
            new[] { "brown", "black", "orange" },  // 10 kOhm
            new[] { "orange", "orange", "brown" }, // 330 Ohm
            new[] { "green", "blue", "brown" },    // 560 Ohm
        };

        public static readonly Dictionary<string, string> ColourHex = new Dictionary<string, string>
        {
            { "black", "#111111" }, { "brown", "#7a4a1e" }, { "red", "#d12b2b" }, { "orange", "#f08a1c" },
            { "yellow", "#f2d21b" }, { "green", "#2f9e44" }, { "blue", "#2a62d6" }, { "violet", "#8a3fd1" },
            { "gold", "#c9a227" }
        };

        static readonly float[,] Pos = { { 62, 64 }, { 178, 70 }, { 116, 160 } };

        public string Name;
        public List<BoardPart> Parts = new List<BoardPart>();

        public static float AreaX(int area) => 22 + (area % 3) * 248;
        public static float AreaY(int area) => 22 + (area / 3) * 224;

        static readonly Dictionary<string, BoardLayout> cache = new Dictionary<string, BoardLayout>();

        public static BoardLayout Get(string name)
        {
            if (!cache.TryGetValue(name, out var layout))
            {
                layout = Generate(name, Seeds[name]);
                cache[name] = layout;
            }
            return layout;
        }

        public static BoardLayout Generate(string name, uint seed)
        {
            var rng = new Mulberry32(seed);
            var layout = new BoardLayout { Name = name };
            var count = new Dictionary<PartType, int> { { PartType.R, 0 }, { PartType.C, 0 }, { PartType.D, 0 }, { PartType.U, 0 } };
            PartType[] first = { PartType.R, PartType.R, PartType.C, PartType.C, PartType.D, PartType.U };
            PartType[] second = { PartType.R, PartType.C, PartType.D };
            int[] resistorAngles = { 0, 90 };
            int[] otherAngles = { 0, 90, 180, 270 };

            for (int area = 0; area < 6; area++)
            {
                bool hasChip = false;
                for (int p = 0; p < 3; p++)
                {
                    var t = rng.Pick(first);
                    if (t == PartType.U && hasChip) t = rng.Pick(second);
                    if (t == PartType.U) hasChip = true;
                    count[t]++;
                    var part = new BoardPart
                    {
                        Id = layout.Parts.Count,
                        Type = t,
                        Label = t.ToString() + count[t],
                        Area = area,
                        X = AreaX(area) + Pos[p, 0],
                        Y = AreaY(area) + Pos[p, 1],
                    };
                    // Same call order as the website: angle first, then stripe value.
                    part.Angle = t == PartType.R ? rng.Pick(resistorAngles) : rng.Pick(otherAngles);
                    if (t == PartType.R) part.Value = (int)(rng.Next() * Stripes.Length);
                    layout.Parts.Add(part);
                }
            }
            return layout;
        }
    }

    // Exact port of the website's mulberry32 PRNG (32-bit unsigned arithmetic).
    public class Mulberry32
    {
        uint a;
        public Mulberry32(uint seed) { a = seed; }

        public double Next()
        {
            unchecked
            {
                a += 0x6D2B79F5u;
                uint t = (a ^ (a >> 15)) * (1u | a);
                t = (t + ((t ^ (t >> 7)) * (61u | t))) ^ t;
                return (t ^ (t >> 14)) / 4294967296.0;
            }
        }

        public T Pick<T>(T[] items) => items[(int)(Next() * items.Length)];
    }
}
