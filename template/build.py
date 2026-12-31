#!/usr/bin/env python3
"""Build the web edition of the Jargon File from jargon.xml.

Usage: build.py [OUTDIR]     (default OUTDIR: ../html)

Needs Python 3 and xsltproc (libxslt), and no network access. It replaces the
xmlto, xmlif and replace steps of the original toolchain. It also copies
jargon.css, the master stylesheet, to each place the site reads it from.
"""
import html.entities
import os
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
XML_BUILTIN = {"amp", "lt", "gt", "quot", "apos"}


def keep_web(text):
    """Keep the <?if condition='web'?> sections and drop all the others.

    The others are condition='book' (the printed edition) and history='full'
    (old revision notes, which the web edition leaves out).
    """
    out, stack = [], []
    for part in re.split(r"(<\?(?:if\s[^?]*|else|fi)\?>)", text):
        if part.startswith("<?if"):
            stack.append(re.search(r"""condition=["']web["']""", part) is not None)
        elif part in ("<?else?>", "<?fi?>"):
            if not stack:
                sys.exit(f"jargon.xml: {part} without <?if?>")
            keep = stack.pop()
            if part == "<?else?>":
                stack.append(not keep)
        elif all(stack):
            out.append(part)
    if stack:
        sys.exit("jargon.xml: <?if?> without <?fi?>")
    return "".join(out)


def declare_entities(text):
    """Declare the character entities that the DocBook DTD would supply."""
    head, body = text.split("]>", 1)
    known = set(re.findall(r"<!ENTITY\s+(\w+)", head)) | XML_BUILTIN
    # Comments may mention entities that are not real ones.
    used = set(re.findall(r"&(\w+);", re.sub(r"<!--.*?-->", "", body, flags=re.S)))
    unknown = sorted(used - known - set(html.entities.name2codepoint))
    if unknown:
        sys.exit("jargon.xml: undefined entities: " + ", ".join(unknown))
    lines = [f"<!ENTITY {n} '&#{html.entities.name2codepoint[n]};'>\n"
             for n in sorted(used - known)]
    return head + "".join(lines) + "]>" + body


def main():
    outdir = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, "html"))
    with open(os.path.join(HERE, "jargon.xml"), encoding="iso-8859-1") as f:
        source = declare_entities(keep_web(f.read()))

    with tempfile.TemporaryDirectory() as tmp:
        web = os.path.join(tmp, "jargon-web.xml")
        with open(web, "w", encoding="iso-8859-1") as f:
            f.write(source)
        built = os.path.join(tmp, "html")
        os.mkdir(built)
        run = subprocess.run(
            ["xsltproc", "--nonet", "--novalid",
             os.path.join(HERE, "jargon-chunk.xsl"), web],
            cwd=built, capture_output=True, text=True)
        problems = [l for l in run.stderr.splitlines()
                    if l and not re.match(r"Writing \S+ for ", l)]
        if problems:
            print("\n".join(problems), file=sys.stderr)
        if run.returncode:
            sys.exit(f"xsltproc failed ({run.returncode})")

        pages = sorted(os.path.relpath(os.path.join(d, f), built)
                       for d, _, files in os.walk(built) for f in files
                       if f.endswith(".html"))
        # xsltproc invents new ids on every run. Number them in page order, so
        # that a rebuild changes only the pages whose text changed.
        ids = {}
        for page in pages:
            with open(os.path.join(built, page), encoding="utf-8") as f:
                text = f.read()
            text = re.sub(r'(id="|href="[^"]*#)(id[a-z]?\d+)(?=")',
                          lambda m: m[1] + ids.setdefault(m[2], f"auto{len(ids) + 1}"), text)
            if os.path.dirname(page):   # the glossary entries, one folder down
                text = text.replace('href="jargon.css"', 'href="../../jargon.css"')
                text = text.replace('src="graphics', 'src="../graphics')
            target = os.path.join(outdir, page)
            os.makedirs(os.path.dirname(target), exist_ok=True)
            with open(target, "w", encoding="utf-8", newline="\n") as f:
                f.write(text.rstrip("\n") + "\n")

    if outdir == os.path.join(ROOT, "html"):
        for place in ("", "html", "chaff"):
            shutil.copy(os.path.join(HERE, "jargon.css"), os.path.join(ROOT, place))
    present = {os.path.relpath(os.path.join(d, f), outdir)
               for d, _, files in os.walk(outdir) for f in files if f.endswith(".html")}
    print(f"{len(pages)} pages written to {outdir}")
    for page in sorted(present - set(pages)):
        print(f"no longer generated, delete by hand: {page}")


if __name__ == "__main__":
    main()
