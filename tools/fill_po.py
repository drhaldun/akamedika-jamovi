"""Fills jamovi/i18n/tr.po from tools/i18n/tr.json.

Workflow after changing any user-facing string:
    tools/jmc.sh --i18n . --update tr      # refresh msgids in tr.po
    python3 tools/fill_po.py               # copy translations into tr.po
Untranslated msgids are listed so that tools/i18n/tr.json can be extended.
"""
import json
import re
import sys

PO = "jamovi/i18n/tr.po"
DICT = "tools/i18n/tr.json"


def unescape(s):
    return s.replace('\\"', '"').replace('\\n', '\n').replace('\\\\', '\\')


def escape(s):
    return s.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n')


def main():
    tr = json.load(open(DICT, encoding="utf-8"))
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
