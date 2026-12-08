"""Rewrite the table of analyses in README.md from each analysis's front matter.

    python3 scripts/update_readme.py

Runs as part of scripts/build.sh, so the README lists every week without editing it
by hand. Only the part between the two markers in README.md is replaced:
    <!-- weeks:start -->  ...  <!-- weeks:end -->
Columns come from front matter: tt-week (or "Bonus"), title, the language category
(R / Python) and charts. Newest TidyTuesday week first.
"""
import datetime, os, re, sys

sys.path.insert(0, os.path.dirname(__file__))
from email_templates import SITE, analyses, front_matter, source  # noqa: E402

README = "README.md"
START, END = "<!-- weeks:start -->", "<!-- weeks:end -->"


def row(folder):
    fm = front_matter(source(folder))
    week = fm.get("tt-week", "")
    try:
        when = datetime.date.fromisoformat(week).strftime("%-d %b %Y")
    except ValueError:
        when = "Bonus"
    cats = fm.get("categories") or []
    tool = next((c for c in cats if c in ("R", "Python")), "")
    title = str(fm.get("title", folder)).replace("|", "\\|")
    charts = str(fm.get("charts", "")).replace("|", "\\|")
    return week or fm.get("date", ""), f"| {when} | [{title}]({SITE}tidy-analysis/{folder}/) | {tool} | {charts} |"


rows = sorted((row(f) for f in analyses()), reverse=True)
table = "\n".join(["| Week | Analysis | Tool | Charts |", "|------|----------|------|--------|"] + [r for _, r in rows])

text = open(README, encoding="utf-8").read()
if START not in text or END not in text:
    sys.exit(f"update_readme.py: add {START} and {END} around the table in {README} first")
new = re.sub(re.escape(START) + r".*?" + re.escape(END), lambda _: f"{START}\n{table}\n{END}", text, flags=re.S)
if new != text:
    open(README, "w", encoding="utf-8").write(new)
print(f"update_readme.py: {len(rows)} analyses in the README table" + ("" if new != text else " (no change)"))
