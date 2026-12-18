"""Fills jamovi/i18n/tr.po from tools/i18n/tr.json (analyses) and tools/i18n/tr-learn.json (Learn).

Workflow after changing any user-facing string:
    tools/jmc.sh --i18n . --update tr      # refresh msgids in tr.po
    python3 tools/fill_po.py               # copy translations into tr.po
Untranslated msgids are listed so that the dictionaries can be extended.
Since 17.12.2026 the dictionary is split by owner (jamovi/CLAUDE.md "Roller"):
tr.json holds the analyses' strings (the web calculator reads only this file),
tr-learn.json the strings used only by Akamedika Learn. A key in both files must
have the same translation.
"""
import json
import re
import sys

PO = "jamovi/i18n/tr.po"
DICTS = ["tools/i18n/tr.json", "tools/i18n/tr-learn.json"]


def unescape(s):
    return s.replace('\\"', '"').replace('\\n', '\n').replace('\\\\', '\\')


def escape(s):
    return s.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n')


def main():
    tr = {}
    for path in DICTS:
        for k, v in json.load(open(path, encoding="utf-8")).items():
            if k in tr and tr[k] != v:
                sys.exit(f"{path}: different translation for a key already in {DICTS[0]}: {k}")
            tr[k] = v
    po = open(PO, encoding="utf-8").read()
    entry = re.compile(
        r'(?P<ctx>msgctxt "(?P<c>(?:[^"\\]|\\.)*)"\n)?'
        r'msgid "(?P<id>(?:[^"\\]|\\.)*)"\n(?P<more>(?:"(?:[^"\\]|\\.)*"\n)*)'
        r'msgstr "(?:[^"\\]|\\.)*"\n(?:"(?:[^"\\]|\\.)*"\n)*')
    missing = []
    filled = 0

    def repl(m):
        nonlocal filled
        raw = m.group("id") + "".join(re.findall(r'"((?:[^"\\]|\\.)*)"', m.group("more")))
        if raw == "":
            return m.group(0)
        key = unescape(raw)
        if m.group("c"):
            key = key + " [" + unescape(m.group("c")) + "]"
        if key not in tr:
            missing.append(key)
            return m.group(0)
        filled += 1
        head = m.group(0)[: m.group(0).index("msgstr")]
        return head + 'msgstr "' + escape(tr[key]) + '"\n'

    po = entry.sub(repl, po)
    open(PO, "w", encoding="utf-8").write(po)
    print(f"filled {filled} entries")
    if missing:
        print(f"{len(missing)} untranslated:")
        for k in missing:
            print("  -", k)
        sys.exit(1)


if __name__ == "__main__":
    main()
