"""Packs the TrueType fonts that come with linnetIO as WOFF, about half the size, for the web.
   python3 src/fonts.py <linnetIO folder>        The outlines and the names stay as they are."""
import pathlib, struct, sys, zlib
src, out = pathlib.Path(sys.argv[1]) / "inst/fonts", pathlib.Path(__file__).parent.parent / "docs/assets/fonts"; out.mkdir(parents=True, exist_ok=True)
four = lambda n: (n + 3) & ~3
for ttf in sorted(src.glob("*.ttf")):
    b = ttf.read_bytes(); flavor, n = struct.unpack(">IH", b[:6]); tables = [struct.unpack(">4sIII", b[12 + 16 * i:28 + 16 * i]) for i in range(n)]
    at, entries, body = 44 + 20 * n, b"", b""
    for tag, check, off, size in tables:
        raw = b[off:off + size]; z = zlib.compress(raw, 9); z = z if len(z) < size else raw
        entries += struct.pack(">4sIIII", tag, at + len(body), len(z), size, check); body += z + b"\0" * (four(len(z)) - len(z))
    total = 12 + 16 * n + sum(four(t[3]) for t in tables)
    (out / (ttf.stem + ".woff")).write_bytes(struct.pack(">4sIIHHIHHIIIII", b"wOFF", flavor, at + len(body), n, 0, total, 1, 0, 0, 0, 0, 0, 0) + entries + body)
    print(ttf.stem, len(b), "->", at + len(body))
(out / "OFL.txt").write_bytes((src / "OFL.txt").read_bytes())
