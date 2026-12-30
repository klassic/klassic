#!/usr/bin/env python3
"""The Klassic Book in all its languages.

The English chapters in docs/book/src are the source. docs/book/translations
has a gettext file for each other language, which maps each paragraph, heading,
list item and table cell of the English text to its translation. A translation
belongs to the exact English words: once those change it is no longer used, the
page shows the English paragraph and says so. Code blocks are never translated,
so that the examples are the tested ones in every language.

    tools/book.py build [--output DIR]      all languages into docs/book/book
    tools/book.py assistants KLASSIC        llms.txt and the library as plain text
    tools/book.py check                     errors in the translations
    tools/book.py status                    how much of each language is there
    tools/book.py missing ja [CHAPTER ...]  what is to be translated
    tools/book.py add ja FILE               take translations in
    tools/book.py prune                     drop those of text that is gone

`missing` prints each English text behind its number, `[12] Some text`. `add`
reads the same form with the translation instead of the text; do not change the
English chapters in between. The numbers are those of `missing` without chapters.
In languages without spaces between words, emphasis is `**strong**`: mdBook does
not recognize the other kind inside a word.

Needs mdbook, mdbook-i18n-helpers (`cargo install`) and polib (`pip install`);
.github/workflows/docs.yml and docs/book/requirements.txt pin the versions.
"""

import argparse
import difflib
import html
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import tomllib

import polib

BOOK = pathlib.Path(__file__).resolve().parent.parent / "docs" / "book"
TRANSLATIONS = BOOK / "translations"
SITE = "https://klassic.github.io/klassic/"
EDIT = "https://github.com/klassic/klassic/edit/main/docs/book/translations/"

CODE_SPAN = re.compile(r"(`+)(.+?)\1", re.S)
LINK_TARGET = re.compile(r"\]\(([^)\s]+)[^)]*\)")
TAG = re.compile(r"</?[a-zA-Z][^>]*>")
FENCE = re.compile(r"\s*(```+|~~~+)")
HEADING = re.compile(r"(#{1,6}) +(.*?)(?:\s*\\?\{\s*#[^}]*\})?\s*$")
HEADING_ID = re.compile(r'<h[1-6] id="([^"]*)"><a class="header"')


def languages():
    with open(BOOK / "languages.toml", "rb") as file:
        return tomllib.load(file)


def translated_languages():
    return {code: entry for code, entry in languages().items() if catalog_path(code).exists()}


def mdbook(output, book={}, source=BOOK, **settings):
    """Runs mdbook with settings that go before those of book.toml."""
    environment = dict(os.environ, RUST_LOG="warn")
    for name, value in book.items():
        environment["MDBOOK_BOOK__" + name.upper()] = value
    for name, value in settings.items():
        environment["MDBOOK_" + name] = json.dumps(value)
    subprocess.run(
        ["mdbook", "build", "--dest-dir", str(output), str(source)],
        env=environment,
        check=True,
    )


def without_code_blocks(content):
    lines, fence = [], None
    for line in content.split("\n"):
        mark = FENCE.match(line)
        if fence is None and mark:
            fence = mark[1]
        elif fence is None:
            lines.append(line)
        elif line.strip() == fence:
            fence = None
    return "\n".join(lines)


def needs_translation(text):
    text = CODE_SPAN.sub("", text)
    text = re.sub(r"<https?:[^>]*>", "", LINK_TARGET.sub("]", text))
    return re.search(r"[A-Za-z]{2}", TAG.sub("", text)) is not None


def english():
    """Every text to translate, in the order of the book, with its chapters."""
    with tempfile.TemporaryDirectory() as directory:
        prose, output = pathlib.Path(directory, "prose"), pathlib.Path(directory, "output")
        shutil.copytree(BOOK, prose, ignore=shutil.ignore_patterns("book"))
        for path in prose.glob("src/**/*.md"):
            path.write_text(without_code_blocks(path.read_text()))
        mdbook(output, source=prose, OUTPUT={"xgettext": {"granularity": 0}})
        entries = polib.pofile(str(output / "messages.pot"))
    return {
        entry.msgid: sorted({file.removeprefix("src/") for file, _ in entry.occurrences})
        for entry in entries
        if needs_translation(entry.msgid)
    }


def catalog_path(language):
    return TRANSLATIONS / f"{language}.po"


def catalog(language):
    path = catalog_path(language)
    if not path.exists():
        return {}
    entries = polib.pofile(str(path))
    return {entry.msgid: entry.msgstr for entry in entries if entry.msgstr and not entry.fuzzy}


def write_catalog(language, translations, texts):
    file = polib.POFile(wrapwidth=0)
    file.metadata = {
        "Project-Id-Version": "The Klassic Book",
        "POT-Creation-Date": "",
        "PO-Revision-Date": "",
        "Last-Translator": "",
        "Language-Team": "",
        "Language": language,
        "Plural-Forms": "nplurals=1; plural=0;",
        "MIME-Version": "1.0",
        "Content-Type": "text/plain; charset=UTF-8",
        "Content-Transfer-Encoding": "8bit",
    }
    order = {text: number for number, text in enumerate(texts)}
    for text in sorted(translations, key=lambda text: order.get(text, len(order))):
        places = [(chapter, "") for chapter in texts.get(text, [])]
        file.append(polib.POEntry(msgid=text, msgstr=translations[text], occurrences=places))
    TRANSLATIONS.mkdir(exist_ok=True)
    file.save(str(catalog_path(language)))


def parts_to_keep(text):
    """What a translation must have in common with the text."""
    spans = {match[2].strip() for match in CODE_SPAN.finditer(text)}
    rest = CODE_SPAN.sub("", text)
    return spans | set(LINK_TARGET.findall(rest)) | set(TAG.findall(rest))


def mistakes(text, translation):
    expected, found = parts_to_keep(text), parts_to_keep(translation)
    lost, added = expected - found, found - expected
    messages = []
    if lost:
        messages.append("lacks " + ", ".join(sorted(lost)))
    if added:
        messages.append("has in addition " + ", ".join(sorted(added)))
    if "\n" in translation.strip():
        messages.append("has several lines")
    return messages


def build(output):
    texts = english()
    names = {"en": "English"} | {code: entry["name"] for code, entry in translated_languages().items()}
    if output.exists():
        shutil.rmtree(output)
    mdbook(output)
    for code, entry in translated_languages().items():
        with tempfile.TemporaryDirectory() as directory:
            mdbook(
                directory,
                book={"language": code, "title": entry["title"], "description": entry["description"]},
                PREPROCESSOR={
                    "gettext": {"po-dir": "translations", "after": ["links"]},
                    "anchors": {
                        "command": f"{sys.executable} {pathlib.Path(__file__).resolve()} anchors",
                        "english": str(output),
                        "after": ["gettext"],
                    },
                },
                OUTPUT__HTML__EDIT_URL_TEMPLATE=f"{EDIT}{code}.po",
            )
            shutil.copytree(directory, output / code)
    for code, entry in ({"en": {}} | translated_languages()).items():
        done = catalog(code)
        incomplete = {
            chapter for text, chapters in texts.items() if text not in done for chapter in chapters
        }
        root = output if code == "en" else output / code
        for path in sorted(root.rglob("*.html")):
            page = path.relative_to(root)
            if code == "en" and page.parts[0] in names:
                continue
            notice = code != "en" and str(page.with_suffix(".md")) in incomplete
            path.write_text(finish(path.read_text(), code, entry, page, names, notice))


def assistants(klassic, output):
    """Plain text for AI assistants that can read the site but not run `klassic`."""

    def ask(*arguments):
        return subprocess.run(
            [klassic, *arguments], check=True, capture_output=True, text=True, encoding="utf-8"
        ).stdout

    library = output / "library"
    library.mkdir(parents=True, exist_ok=True)
    lines = []
    for line in ask("doc").splitlines():
        module, about = line.split(": ", 1)
        (library / f"{module}.txt").write_text(ask("doc", "--brief", module))
        lines.append(f"- [{module}]({SITE}library/{module}.txt): {about}")
    (output / "llms.txt").write_text(
        "# Klassic\n\n"
        "> A statically typed language that compiles to native executables. This file is all\n"
        "> that is needed to write it: the language on one page, then the standard library.\n\n"
        "Before you use a module, read its file in the list at the end: names and types are\n"
        "there, one declaration on a line. If you can run commands, install `klassic`\n"
        f"({SITE}getting-started/install.html); it answers all of this itself.\n\n"
        + ask("guide").partition("\n")[2].strip()
        + "\n\n## The standard library\n\n"
        + "\n".join(lines)
        + "\n"
    )


def finish(text, code, entry, page, names, notice):
    """Puts the choice of language and, where due, a notice into a page."""
    up = "../" * (len(page.parts) - (code == "en"))

    def address(other):
        return ("" if other == "en" else other + "/") + str(page)

    alternates = "".join(
        f'<link rel="alternate" hreflang="{other}" href="{SITE}{address(other)}">\n' for other in names
    )
    text = text.replace("</head>", alternates + "</head>", 1)
    for source, translation in entry.get("interface", {}).items():
        for attribute in ("title", "aria-label", "placeholder"):
            text = text.replace(f'{attribute}="{source}"', f'{attribute}="{html.escape(translation)}"')
    text = text.replace(">Light</button>", f">{entry.get('light', 'Light')}</button>")
    text = text.replace(">Ayu</button>", f">{entry.get('dark', 'Dark')}</button>")
    items = "".join(
        f'<li><a href="{up}{address(other)}" lang="{other}" hreflang="{other}"'
        + (' aria-current="true"' if other == code else "")
        + f">{name}</a></li>"
        for other, name in names.items()
    )
    menu = f'<details class="kl-languages"><summary>{names[code]} ▾</summary><ul>{items}</ul></details>'
    text = text.replace('<div class="right-buttons">', '<div class="right-buttons">' + menu, 1)
    if notice:
        words = html.escape(entry["untranslated"])
        link = f'<a href="{up}{address("en")}" hreflang="en">English</a>'
        text = text.replace("<main>", f'<main><p class="kl-untranslated">{words} {link}</p>', 1)
    return text


def anchors():
    """A preprocessor of mdbook: headings keep the anchors of the English ones,
    so that links to them work in every language."""
    if sys.argv[2:3] == ["supports"]:
        return
    context, book = json.load(sys.stdin)
    pages = pathlib.Path(context["config"]["preprocessor"]["anchors"]["english"])

    def visit(items):
        for item in items:
            chapter = item.get("Chapter") if isinstance(item, dict) else None
            if not chapter:
                continue
            if chapter["path"]:
                page = (pages / chapter["path"]).with_suffix(".html").read_text()
                ids = HEADING_ID.findall(page)
                chapter["content"] = with_anchors(chapter["content"], ids, chapter["path"])
            visit(chapter["sub_items"])

    visit(book["sections"])
    json.dump(book, sys.stdout)


def with_anchors(content, ids, name):
    lines, fence, count = content.split("\n"), None, 0
    for number, line in enumerate(lines):
        if mark := FENCE.match(line):
            if fence is None:
                fence = mark[1]
            elif line.strip() == fence:
                fence = None
        elif fence is None and (heading := HEADING.match(line)):
            if count < len(ids):
                lines[number] = f"{heading[1]} {heading[2]} {{#{ids[count]}}}"
            count += 1
    if count != len(ids):
        sys.exit(f"{name}: {count} headings, but {len(ids)} in English")
    return "\n".join(lines)


def check():
    texts, failed = english(), False
    known = set(languages())
    for path in sorted(TRANSLATIONS.glob("*.po")):
        if path.stem not in known:
            print(f"{path.name}: the language is not in languages.toml")
            failed = True
    for code in known:
        for text, translation in catalog(code).items():
            if text in texts:
                for message in mistakes(text, translation):
                    print(f"{code}: {message}: {translation}")
                    failed = True
    return failed


def status():
    texts = english()
    for code in languages():
        done = catalog(code)
        missing = sum(text not in done for text in texts)
        old = sum(text not in texts for text in done)
        print(f"{code}: {len(texts) - missing} of {len(texts)} translated, {missing} missing, {old} of text that is gone")


def missing(code, chapters):
    texts, done = english(), catalog(code)
    old = [text for text in done if text not in texts]
    for number, (text, places) in enumerate(texts.items()):
        if text in done or (chapters and not set(chapters) & set(places)):
            continue
        for before in difflib.get_close_matches(text, old, 1):
            print(f"# was: {before}\n# with the translation: {done[before]}")
        print(f"[{number}] {text}")


def add(code, path):
    texts, done, failed = english(), catalog(code), False
    numbered = list(texts)
    for line in pathlib.Path(path).read_text().splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        match = re.match(r"\[(\d+)\] (.+)", line)
        if not match or int(match[1]) >= len(numbered):
            print(f"not `[number] translation`: {line}")
            failed = True
            continue
        text, translation = numbered[int(match[1])], match[2].strip()
        if messages := mistakes(text, translation):
            print(f"[{match[1]}] {'; '.join(messages)}\n  {text}\n  {translation}")
            failed = True
            continue
        done[text] = translation
    write_catalog(code, done, texts)
    return failed


def prune():
    texts = english()
    for code in translated_languages():
        kept = {text: words for text, words in catalog(code).items() if text in texts}
        write_catalog(code, kept, texts)


def main():
    if sys.argv[1:2] == ["anchors"]:
        return anchors()
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("build").add_argument("--output", type=pathlib.Path, default=BOOK / "book")
    plain = commands.add_parser("assistants")
    plain.add_argument("klassic", help="the compiler to ask")
    plain.add_argument("--output", type=pathlib.Path, default=BOOK / "book")
    for name in ("check", "status", "prune"):
        commands.add_parser(name)
    listing = commands.add_parser("missing")
    listing.add_argument("language", choices=languages())
    listing.add_argument("chapters", nargs="*", help="such as tour/null.md")
    adding = commands.add_parser("add")
    adding.add_argument("language", choices=languages())
    adding.add_argument("file")
    options = parser.parse_args()
    match options.command:
        case "build":
            build(options.output.resolve())
        case "assistants":
            assistants(options.klassic, options.output.resolve())
        case "check":
            return check()
        case "status":
            status()
        case "missing":
            missing(options.language, options.chapters)
        case "add":
            return add(options.language, options.file)
        case "prune":
            prune()


if __name__ == "__main__":
    sys.exit(main())
