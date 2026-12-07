#!/usr/bin/env python3
"""Fetch pinned UCD files for Unicode table generation.

Downloads the UCD 16.0.0 files used by scripts/gen_unicode.py into
data/ucd/ and verifies SHA-256 checksums recorded below. Python
standard library only.

Usage: python3 scripts/fetch_ucd.py
"""
import hashlib
import os
import sys
import urllib.request

UCD_VERSION = "16.0.0"
BASE = f"https://www.unicode.org/Public/{UCD_VERSION}/ucd/"

FILES = {
    "UnicodeData.txt": "ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f",
    "Scripts.txt": "9e88f0a677df47311106340be8ede2ecdacd9c1c931831218d2be6d5508e0039",
    "ScriptExtensions.txt": "049117ce26b9769fe2749b06eef51a50a89faef4a97764dd2d81daa715980700",
    "PropList.txt": "53d614508e2a0b2305a8aa21cd60d993de9326cdf65993660dfcce4503548583",
    "DerivedCoreProperties.txt": "39d35161f2954497f69e08bdb9e701493f476a3d30222de20028feda36c1dabd",
    "DerivedAge.txt": "60caa81b99a4dfb0bc5d38440d323073e3f356f46f9ca7869da848cd0715408b",
    "CaseFolding.txt": "6f1f9c588eb4a5c718d9e8f93b782685e5c7fec872cf05e8e6878053599e09bb",
    "PropertyValueAliases.txt": "440fd3e5460b9bfe31da67b6f923992e1989d31fe2ed91e091c4b8f8e2620bf9",
}


def main() -> int:
    here = os.path.dirname(os.path.abspath(__file__))
    outdir = os.path.join(here, "..", "data", "ucd")
    os.makedirs(outdir, exist_ok=True)
    for name, want in FILES.items():
        dest = os.path.join(outdir, name)
        if os.path.exists(dest):
            data = open(dest, "rb").read()
            digest = hashlib.sha256(data).hexdigest()
            if want is None or digest == want:
                print(f"{name}: present sha256={digest}")
                continue
        url = BASE + name
        print(f"{name}: downloading {url}")
        with urllib.request.urlopen(url, timeout=60) as resp:
            data = resp.read()
        digest = hashlib.sha256(data).hexdigest()
        if want is not None and digest != want:
            print(f"{name}: checksum mismatch: got {digest}", file=sys.stderr)
            return 1
        with open(dest, "wb") as fh:
            fh.write(data)
        print(f"{name}: ok sha256={digest}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
