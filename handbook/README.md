# Tero Subtitler Handbook

This folder holds the source of the Tero Subtitler Handbook published at
<https://handbook.uruworks.net>. The whole handbook is one Markdown file per
language:

```
handbook/
├── en/handbook.md        English (the original: every translation follows it)
├── es/handbook.md        Spanish
├── <lang>/handbook.md    your language
├── images/               screenshots, shared by all languages
├── structure.json        chapter order and groups (do not translate)
├── template/             the web page design
└── tools/build.py        turns the Markdown into the web page
```

## Translating the handbook

Thank you for helping! You only need to edit one Markdown file.

1. Fork the repository.
2. Copy `handbook/en/handbook.md` to `handbook/<lang>/handbook.md`, where
   `<lang>` is the language code in lowercase: `it`, `fr`, `de`, `pt-br`,
   `zh-cn`, ...
3. Translate the file (see the rules below). You can send a partial
   translation: pages you have not translated yet can simply be left out, and
   the website shows the English page in their place.
4. Open a pull request. In its description, write which English version you
   translated from (the commit, or the date of the last change to
   `handbook/en/handbook.md`), so later changes can be tracked.

The maintainer builds the web page and publishes it. Your language then
appears in the language selector at the top of the page, and at
`https://handbook.uruworks.net/<lang>/`.

To update an existing translation, edit `handbook/<lang>/handbook.md` and send a
pull request. To see what changed in English since the last update, look at the
history of `handbook/en/handbook.md` on GitHub.

### The settings block

The file starts with a block between two `---` lines:

```
---
language: English
ui.home: Home
ui.search: Search the handbook
...
group.getting-started: Getting started
lead: Tero Subtitler is a free, open-source subtitle editor...
---
```

Translate the text **after** the colon. Never change the name **before** the
colon. `language` is the name of your language written in your language (for
example `Italiano`, `Français`, `Deutsch`); it is shown in the language
selector.

### Rules for the rest of the file

- `# Title {#page-id}` starts a page and `## Heading {#section-id}` starts a
  section. Translate the title, keep the `{#...}` part exactly as it is. The ids
  link the languages together, so a reader who switches language stays on the
  same section.
- Keep the pages in the same order as the English file. Do not add or remove
  sections.
- Screenshots look like `![Caption](../images/name.png)`. Translate the
  caption only. The screenshots show the English interface, which is fine.
- Links to other pages look like `[chapter 7](#media-and-timeline)`. Translate
  the text in brackets, keep the `#...` part.
- Keep the Markdown marks: `**bold**`, `*italic*`, `` `code` ``,
  `<kbd>Ctrl+O</kbd>`, tables with `|`, lists with `-` or `1.`.
- Do not translate keyboard keys inside `<kbd>...</kbd>` unless your keyboard
  labels them differently (for example `Strg` instead of `Ctrl` in German).
- For menu and option names (**File › Load subtitle...**), use the exact
  wording of Tero's interface in your language, if Tero is translated into it.
  If it is not, keep the English name so readers can find it on screen.
- The first sentence of each guide is shown as its summary on the home page,
  so keep it short.

You can preview the file on GitHub (it is plain Markdown), or build the real web
page yourself as described below.

## Building the web page (maintainers)

Requires Python 3 and the `markdown` package:

```
pip install markdown
python3 handbook/tools/build.py --check   # report problems only
python3 handbook/tools/build.py           # write handbook/dist/
```

The output is `handbook/dist/index.html`, one self-contained page with every
language and every screenshot, plus `handbook/dist/<lang>/index.html` for each
language, a tiny page that opens the handbook in that language. Upload the
contents of `dist/` to the web server.

The build warns about missing pages or settings (English is used in their
place), sections whose ids do not match English, and images that do not exist.

Which language a visitor sees first: the `?lang=` in the address, otherwise
the language they chose last time, otherwise their browser's language when the
handbook has it, otherwise English. With up to four languages the selector
shows buttons (EN, ES, ...); with more it becomes a drop-down list.

### Automatic publishing

`.github/workflows/handbook.yml` checks and builds the handbook on every pull
request that changes `handbook/`, and attaches the built site to the run as the
`handbook-site` artifact. Pull requests never get the server password.

On every push to `main` that changes `handbook/` (or when you click
**Run workflow** in the Actions tab), it also uploads the site to the web server
with FTPS. It needs the repository secrets `FTP_SERVER`, `FTP_USERNAME` and
`FTP_PASSWORD`. Optional repository variables: `FTP_PROTOCOL` (`ftps`, `ftp` or
`sftp`; default `ftps`), `FTP_SERVER_DIR` (the handbook folder on the server;
default the folder the account opens in) and `FTP_VERIFY_CERT` (`no` only if the
host's certificate does not match its name). Files are added and overwritten,
never deleted from the server.

### Changing the English text

Edit `handbook/en/handbook.md`. To add a page, add it to the English file and
to `structure.json` (in the right group). To add a screenshot, put the PNG in
`images/` and reference it as `![Caption](../images/name.png)` on a line of its
own.
