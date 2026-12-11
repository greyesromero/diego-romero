"""Post-export tweaks to the shinylive site's index.html (run after EVERY export,
because the export overwrites index.html):

  1. set the browser-tab title (the export names the page "Shiny App");
  2. inject the Cloudflare Web Analytics beacon.

Both are idempotent: running the script twice changes nothing the second time.

Usage: python3 inject_beacon.py <exported_site>/index.html <cf_beacon.html> [title]
"""
import sys

idx, snip = sys.argv[1], sys.argv[2]
title = sys.argv[3] if len(sys.argv) > 3 else "Guatecompras Data Project"

html = open(idx, encoding="utf-8").read()
beacon = open(snip, encoding="utf-8").read().strip()

# 1. browser tab title
old_title = "<title>Shiny App</title>"
if old_title in html:
    html = html.replace(old_title, f"<title>{title}</title>", 1)
    print(f"  set page title to '{title}'")
elif f"<title>{title}</title>" in html:
    print("  page title already set")
else:
    sys.exit("ERROR: could not find the <title> in index.html")

# 2. analytics beacon
if "cloudflareinsights.com/beacon.min.js" in html:
    print("  Cloudflare beacon already present")
elif "</head>" in html:
    html = html.replace("</head>", beacon + "\n</head>", 1)
    print("  injected Cloudflare beacon into app index.html")
else:
    sys.exit("ERROR: no </head> found in index.html; beacon not injected")

open(idx, "w", encoding="utf-8").write(html)
