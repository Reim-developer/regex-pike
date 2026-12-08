#!/usr/bin/env python3
"""FULLCASE differential oracle: Python `regex` with VERSION1|FULLCASE.

Protocol: JSON lines on stdin {"id", "pattern", "text", "mode":"find_all"};
JSON lines on stdout {"id", "ok", "matches":[{span, char_span, captures,
char_captures}], "error"}.

Find-all advancement mirrors regex-pike/Rust semantics: an empty match
at the previous match end is suppressed and the search advances one
code point.
"""
import json
import sys

import regex

FLAGS = regex.VERSION1 | regex.FULLCASE


def byte_offsets(text):
    offs = [0]
    for ch in text:
        offs.append(offs[-1] + len(ch.encode("utf-8")))
    return offs


def find_all(pat, text):
    offs = byte_offsets(text)
    out = []
    pos = 0
    last_end = -1
    n = len(text)
    while pos <= n:
        # Python regex backtracks; generated patterns can be
        # catastrophic for it. A timeout is reported as an
        # oracle timeout so the differential skips the case
        # instead of hanging.
        m = pat.search(text, pos, timeout=1)
        if m is None:
            break
        s, e = m.span()
        if s == e and e == last_end:
            pos = e + 1
            continue
        caps = []
        char_caps = []
        for g in range(0, pat.groups + 1):
            gs, ge = m.span(g)
            if gs < 0:
                caps.append(None)
                char_caps.append(None)
            else:
                caps.append([offs[gs], offs[ge]])
                char_caps.append([gs, ge])
        out.append(
            {
                "span": [offs[s], offs[e]],
                "char_span": [s, e],
                "captures": caps,
                "char_captures": char_caps,
            }
        )
        last_end = e
        pos = e if e > s else e + 1
    return out


def main():
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        req = json.loads(line)
        try:
            pat = regex.compile(req["pattern"], FLAGS)
            matches = find_all(pat, req["text"])
            reply = {"id": req["id"], "ok": True, "matches": matches, "error": None}
        except TimeoutError:
            reply = {"id": req["id"], "ok": False, "matches": [], "error": "oracle timeout"}
        except Exception as exc:  # noqa: BLE001 - oracle reports any failure
            reply = {"id": req["id"], "ok": False, "matches": [], "error": str(exc)}
        sys.stdout.write(json.dumps(reply) + "\n")
        sys.stdout.flush()


if __name__ == "__main__":
    main()
