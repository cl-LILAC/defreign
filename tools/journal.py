#!/usr/bin/env python3
"""Publish DEFREIGN 48-Hour Autonomous Visual Progress Journal to Switchyard."""
import argparse, base64, ctypes, datetime, html, json, pathlib, struct, subprocess, zlib

JOURNAL_DIR = pathlib.Path.home() / "Repos/lilac/generix-games/concepts/defreign/journal"
LEDGER_JSON = JOURNAL_DIR / "entries.json"
OUT_HTML = JOURNAL_DIR / "index.html"

def png_to_webp_bytes(png_path: pathlib.Path, max_w: int = 760, quality: float = 70.0) -> bytes:
    """Fast native ffmpeg WebP downscaler (with stdlib zlib+libwebp fallback)."""
    import shutil, tempfile
    if shutil.which("ffmpeg"):
        with tempfile.NamedTemporaryFile(suffix=".webp") as tmp:
            res = subprocess.run(
                ["ffmpeg", "-y", "-v", "error", "-i", str(png_path),
                 "-vf", f"scale='min({max_w},iw)':-2", "-c:v", "libwebp",
                 "-quality", str(int(round(quality))), tmp.name],
                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            )
            if res.returncode == 0 and pathlib.Path(tmp.name).stat().st_size > 0:
                return pathlib.Path(tmp.name).read_bytes()
    data = png_path.read_bytes()
    assert data[:8] == b"\x89PNG\r\n\x1a\n"
    pos = 8
    w = h = bd = ct = 0
    idat = bytearray()
    while pos < len(data):
        ln, ctype = struct.unpack(">I4s", data[pos:pos+8])
        chunk = data[pos+8:pos+8+ln]
        pos += 12 + ln
        if ctype == b"IHDR":
            w, h, bd, ct = struct.unpack(">IIBB", chunk[:10])
        elif ctype == b"IDAT":
            idat.extend(chunk)
        elif ctype == b"IEND":
            break
    bpp = 4 if ct == 6 else (3 if ct == 2 else 4)
    raw = zlib.decompress(bytes(idat))
    stride = w * bpp
    recon = bytearray(h * stride)
    for y in range(h):
        ft = raw[y * (stride + 1)]
        row_in = raw[y * (stride + 1) + 1 : (y + 1) * (stride + 1)]
        row_out = y * stride
        for i in range(stride):
            x = row_in[i]
            a = recon[row_out + i - bpp] if i >= bpp else 0
            b = recon[row_out - stride + i] if y > 0 else 0
            c = recon[row_out - stride + i - bpp] if (y > 0 and i >= bpp) else 0
            if ft == 0: v = x
            elif ft == 1: v = (x + a) & 255
            elif ft == 2: v = (x + b) & 255
            elif ft == 3: v = (x + ((a + b) >> 1)) & 255
            else:
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                pr = a if (pa <= pb and pa <= pc) else (b if pb <= pc else c)
                v = (x + pr) & 255
            recon[row_out + i] = v
    # Downsample by integer/box step if wider than max_w
    scale = max(1, w // max_w)
    tw, th = w // scale, h // scale
    rgb = bytearray(tw * th * 3)
    di = 0
    for y in range(th):
        sy = y * scale * stride
        for x in range(tw):
            so = sy + x * scale * bpp
            rgb[di] = recon[so]; rgb[di+1] = recon[so+1]; rgb[di+2] = recon[so+2]
            di += 3
    webp = ctypes.CDLL("/usr/lib/libwebp.so.7")
    webp.WebPEncodeRGB.argtypes = [ctypes.c_void_p, ctypes.c_int, ctypes.c_int, ctypes.c_int, ctypes.c_float, ctypes.POINTER(ctypes.c_void_p)]
    webp.WebPEncodeRGB.restype = ctypes.c_size_t
    webp.WebPFree.argtypes = [ctypes.c_void_p]
    ptr = ctypes.c_void_p()
    sz = webp.WebPEncodeRGB(bytes(rgb), tw, th, tw * 3, ctypes.c_float(quality), ctypes.byref(ptr))
    out = ctypes.string_at(ptr.value, sz)
    webp.WebPFree(ptr)
    return out

def encode_image(p: pathlib.Path, force_reencode: bool = False, max_w: int = 760, quality: float = 70.0) -> str:
    ext = p.suffix.lower().lstrip(".")
    if ext == "png" and p.stat().st_size > 120_000:
        cache = p.with_suffix(".journal.webp")
        if (not force_reencode) and cache.exists() and cache.stat().st_mtime >= p.stat().st_mtime:
            wbytes = cache.read_bytes()
        else:
            wbytes = png_to_webp_bytes(p, max_w=max_w, quality=quality)
            cache.write_bytes(wbytes)
        return f"data:image/webp;base64,{base64.b64encode(wbytes).decode('ascii')}"
    mime = "image/webp" if ext == "webp" else ("image/png" if ext == "png" else "image/jpeg")
    return f"data:{mime};base64,{base64.b64encode(p.read_bytes()).decode('ascii')}"

def render_html(entries, force_reencode: bool = False, max_w: int = 760, quality: float = 70.0,
                archive_max_w: int | None = None, archive_quality: float | None = None, recent_keep: int = 24):
    cards = []
    rev_entries = list(reversed(entries))
    for idx, e in enumerate(rev_entries):
        use_archive = (archive_max_w is not None and idx >= recent_keep)
        mw = archive_max_w if use_archive else max_w
        qq = archive_quality if use_archive else quality
        shots_html = ""
        for sh in e.get("shots", []):
            p = pathlib.Path(sh["path"])
            if p.exists():
                uri = encode_image(p, force_reencode=force_reencode, max_w=mw, quality=qq)
                shots_html += f'''
                <figure class="shot">
                  <img src="{uri}" alt="{html.escape(sh["label"])}" />
                  <figcaption>{html.escape(sh["label"])}</figcaption>
                </figure>'''
        metrics_html = "".join(
            f'<div class="m"><span class="mk">{html.escape(str(k))}</span><span class="mv">{html.escape(str(v))}</span></div>'
            for k, v in e.get("metrics", {}).items()
        )
        notes_html = "".join(f"<li>{html.escape(n)}</li>" for n in e.get("notes", []))
        cards.append(f'''
        <article class="entry">
          <div class="ehd">
            <div>
              <span class="badge">{html.escape(e["milestone"])}</span>
              <h2>{html.escape(e["title"])}</h2>
            </div>
            <time>{html.escape(e["timestamp"])}</time>
          </div>
          <p class="summary">{html.escape(e["summary"])}</p>
          <div class="metrics">{metrics_html}</div>
          <div class="shots">{shots_html}</div>
          {f'<ul class="notes">{notes_html}</ul>' if notes_html else ''}
        </article>''')

    return f'''<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>DEFREIGN · 48-Hour Autonomous Visual Progress Journal</title>
<style>
  :root {{ --bg:#0b0e0e; --s1:#131817; --s2:#1b2220; --bd:#35443f; --gold:#d6a958; --jade:#5a9e8f; --lac:#c84432; --tx:#efe6d4; --mu:#9ead9f; }}
  * {{ box-sizing:border-box; }}
  body {{ margin:0; padding:18px 16px 64px; background:var(--bg); color:var(--tx); font-family:system-ui,-apple-system,sans-serif; line-height:1.48; }}
  .wrap {{ max-width:1280px; margin:0 auto; }}
  header {{ border-bottom:1px solid var(--bd); padding-bottom:14px; margin-bottom:20px; display:flex; flex-wrap:wrap; justify-content:space-between; align-items:baseline; gap:10px; }}
  h1 {{ margin:0; font-family:Georgia,serif; color:var(--gold); letter-spacing:0.1em; font-size:1.4rem; }}
  .sub {{ color:var(--mu); font-size:0.86rem; }}
  .entry {{ background:var(--s1); border:1px solid var(--bd); border-left:4px solid var(--gold); border-radius:8px; padding:16px 18px; margin-bottom:20px; }}
  .ehd {{ display:flex; flex-wrap:wrap; justify-content:space-between; align-items:baseline; gap:8px; margin-bottom:8px; }}
  .ehd h2 {{ margin:4px 0 0; font-family:Georgia,serif; font-size:1.12rem; color:var(--tx); }}
  .badge {{ display:inline-block; background:var(--lac); color:#fff; border:1px solid var(--gold); border-radius:999px; font-size:0.7rem; font-weight:700; padding:2px 9px; letter-spacing:0.06em; text-transform:uppercase; }}
  time {{ font-family:ui-monospace,monospace; font-size:0.76rem; color:var(--mu); }}
  .summary {{ margin:0 0 12px; color:var(--tx); font-size:0.9rem; }}
  .metrics {{ display:grid; grid-template-columns:repeat(auto-fit,minmax(160px,1fr)); gap:8px; margin-bottom:12px; }}
  .m {{ background:var(--s2); border:1px solid var(--bd); border-radius:6px; padding:7px 10px; }}
  .mk {{ display:block; font-size:0.68rem; text-transform:uppercase; letter-spacing:0.07em; color:var(--mu); }}
  .mv {{ display:block; font-size:0.9rem; font-weight:700; color:var(--gold); margin-top:2px; font-family:ui-monospace,monospace; }}
  .shots {{ display:grid; grid-template-columns:repeat(auto-fit,minmax(280px,1fr)); gap:10px; margin-bottom:12px; }}
  .shot {{ margin:0; background:#070909; border:1px solid var(--bd); border-radius:6px; overflow:hidden; }}
  .shot img {{ width:100%; height:auto; display:block; image-rendering:pixelated; image-rendering:crisp-edges; }}
  .shot figcaption {{ padding:6px 9px; font-size:0.75rem; color:var(--jade); border-top:1px solid var(--bd); font-weight:600; }}
  .notes {{ margin:6px 0 0; padding-left:18px; color:var(--mu); font-size:0.83rem; }}
  .notes li {{ margin-bottom:4px; }}
</style>
</head>
<body>
<div class="wrap">
  <header>
    <div>
      <h1>DEFREIGN · 48H AUTONOMOUS JOURNAL</h1>
      <div class="sub">Ink, Jade &amp; Lacquer · GLisp GPU Early-PS2 3D · Worktree-Gated Milestones · Newest on top</div>
    </div>
    <div class="sub">Milestones logged: {len(entries)}</div>
  </header>
  {"".join(cards)}
</div>
</body>
</html>'''

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--milestone", required=True)
    ap.add_argument("--title", required=True)
    ap.add_argument("--summary", required=True)
    ap.add_argument("--metric", action="append", default=[], help="key=value")
    ap.add_argument("--shot", action="append", default=[], help="Label::/path/to/img")
    ap.add_argument("--note", action="append", default=[])
    ap.add_argument("--publish", action="store_true")
    args = ap.parse_args()

    JOURNAL_DIR.mkdir(parents=True, exist_ok=True)
    entries = json.loads(LEDGER_JSON.read_text()) if LEDGER_JSON.exists() else []
    metrics = dict(m.split("=", 1) for m in args.metric if "=" in m)
    shots = []
    for s in args.shot:
        lbl, p = s.split("::", 1)
        shots.append({"label": lbl.strip(), "path": str(pathlib.Path(p.strip()).expanduser().resolve())})

    # Replace same milestone id if re-running, else append
    entry = {
        "milestone": args.milestone,
        "title": args.title,
        "summary": args.summary,
        "timestamp": datetime.datetime.now().strftime("%Y-%m-%d %H:%M %Z"),
        "metrics": metrics,
        "shots": shots,
        "notes": args.note,
    }
    entries = [e for e in entries if e["milestone"] != args.milestone] + [entry]
    # Keep total HTML comfortably < 4.5 MiB (Switchyard cap is 5 MiB)
    LEDGER_JSON.write_text(json.dumps(entries, indent=2))
    html_out = render_html(entries)
    for mw, q, amw, aq in ((720, 68.0, 460, 52.0), (660, 62.0, 380, 44.0), (540, 54.0, 320, 38.0)):
        if len(html_out.encode("utf-8")) > 4_100_000:
            html_out = render_html(entries, force_reencode=True, max_w=mw, quality=q,
                                   archive_max_w=amw, archive_quality=aq)
        else:
            break
    OUT_HTML.write_text(html_out, encoding="utf-8")
    sz = OUT_HTML.stat().st_size
    print(f"Journal rendered: {OUT_HTML} ({sz/1024:.1f} KiB, {len(entries)} milestones)")
    if args.publish:
        subprocess.run([
            str(pathlib.Path.home() / ".local/bin/switchyard"), "artifact", "publish", str(OUT_HTML),
            "--title", "DEFREIGN · 48-Hour Autonomous Refinement Journal",
            "--project", "defreign", "--slug", "48h-journal",
            "--tag", "journal", "--tag", "gamedev", "--tag", "autonomous",
            "--notes", f"{args.milestone}: {args.title}",
        ], check=True)

if __name__ == "__main__":
    main()
