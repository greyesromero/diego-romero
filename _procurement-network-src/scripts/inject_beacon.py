"""Inject the Cloudflare Web Analytics beacon into the exported app's index.html.

Idempotent: does nothing if the beacon is already there. The shinylive export
overwrites index.html, so this must run after every export.

Usage: python3 inject_beacon.py <exported_site>/index.html <cf_beacon.html>
"""
import sys

idx, snip = sys.argv[1], sys.argv[2]
html = open(idx, encoding="utf-8").read()
beacon = open(snip, encoding="utf-8").read().strip()
if "cloudflareinsights.com/beacon.min.js" in html:
    print("  Cloudflare beacon already present")
elif "</head>" in html:
    open(idx, "w", encoding="utf-8").write(html.replace("</head>", beacon + "\n</head>", 1))
    print("  injected Cloudflare beacon into app index.html")
else:
    sys.exit("ERROR: no </head> found in index.html; beacon not injected")
