#!/usr/bin/env python3
"""Publish DEFREIGN 48-Hour Autonomous Visual Progress Journal to Switchyard."""
import argparse, base64, datetime, html, json, pathlib, subprocess

JOURNAL_DIR = pathlib.Path.home() / "Repos/lilac/generix-games/concepts/defreign/journal"
LEDGER_JSON = JOURNAL_DIR / "entries.json"
OUT_HTML = JOURNAL_DIR / "index.html"

def encode_image(p: pathlib.Path) -> str:
    ext = p.suffix.lower().lstrip(".")
    mime = "image/webp" if ext == "webp" else ("image/png" if ext == "png" else "image/jpeg")
    return f"data:{mime};base64,{base64.b64encode(p.read_bytes()).decode('ascii')}"

def render_html(entries):
    cards = []
    for e in reversed(entries):
        shots_html = ""
        for sh in e.get("shots", []):
            p = pathlib.Path(sh["path"])
            if p.exists():
                uri = encode_image(p)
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
        shots.append({"label": lbl, "path": str(pathlib.Path(p).expanduser().resolve())})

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
    # Keep total HTML comfortably < 4.5 MiB by keeping up to 3 shots per older entry if needed
    LEDGER_JSON.write_text(json.dumps(entries, indent=2))
    html_out = render_html(entries)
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
