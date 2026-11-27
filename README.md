# emacs-config

A personal, literate Emacs configuration for an IC-design / VLSI research
workflow: Org notes (Zettelkasten with org-roam), PDF annotation, Zotero
bibliography, LaTeX export, and an optional local AI assistant.

**Emacs 30+ · Linux laptop (primary) · Android/Termux (partial) · Day-to-day branch: `testing`**

This is not a starter kit. It is opinionated and tied to my own directory
layout. Take what is useful.

---

## What it does

- Reads and annotates PDFs with `org-noter` (relative paths, portable between machines)
- Keeps a linked notes base with `org-roam`; literature notes come from Zotero via `citar`
- Exports Org to LaTeX/PDF with bibliography, acronyms and glossaries
- Captures, refiles and schedules tasks across devices
- Optional local LLM chat (Ollama + `gptel`) that never leaves `localhost`

---

## Layout

```
~/.emacs.d/
├── init.el          # Bootstraps straight.el, tangles/loads config.org
├── early-init.el    # GC tuning, package.el off, trusted-content (CVE-2024-53920)
├── config.org       # Main literate config  → config.el (generated)
├── device.el        # Auto-detects laptop / tablet / phone / generic
├── private.el       # Name, e-mail, mail paths — git-ignored, optional
├── org/             # Modules, each one tangles to its own .el
│   ├── keymaps.org  # Prefix maps and global keys (reference table inside)
│   ├── orgxtn.org   # Org, capture, refile, Babel
│   ├── roam.org     # org-roam and capture templates
│   ├── notextn.org  # PDF / org-noter / Calibre / TTS
│   ├── filetags.org # Tag taxonomy
│   ├── workflow.org # Agenda alerts (org-alert)
│   ├── latextn.org  # LaTeX / AUCTeX / CDLaTeX
│   ├── engxtn.org   # Engineering extensions
│   ├── mail.org     # mu4e (laptop only)
│   ├── ai.org       # Ollama + gptel (local AI)
│   └── yankpad.org  # Snippets (yankpad file)
├── template/        # Capture templates (roam-*.org, generic/sidecar notes)
└── snippets/org-mode/  # YASnippet snippets
```

Always edit the `.org` files. The `.el` files are generated and overwritten
on the next tangle. The `.gitignore` is a whitelist (`*` then `!file`), so new
files are not tracked until you add them there.

---

## Requirements

| Needed for | Package (Debian/Ubuntu) |
|---|---|
| Core | `emacs` (30+), `git` |
| Spell check | `hunspell` (en_GB) |
| Export to PDF | `texlive-full`, `latexmk` |
| Search (`C-c k`) | `ripgrep` |
| PDF page capture | `poppler-utils` |
| Optional | Zotero + Better BibTeX, `calibre`, `isync` + `msmtp` (mail), Piper TTS (PDF read-aloud), `zstd` + Ollama (local AI) |

Internet is needed on first start (straight.el clones packages) and when you
add or update packages.

---

## Install

```bash
git clone https://github.com/chaicurioquest/emacs-config.git ~/.emacs.d
cd ~/.emacs.d && git checkout testing
emacs
```

On first start, `init.el` tangles `config.org` and straight.el installs the
packages. Then restart once so the `org/*.org` modules are tangled and loaded.

Before relying on it, adapt the paths. They are set in `config.org`, not in
`device.el`:

| What | Where | Default (laptop) |
|---|---|---|
| Notes root (`my/notes-root-dir`) | `config.org` → "Set default directory per device" | `/wspace/org/` |
| Roam directory | `config.org` | `<notes>/roam/` |
| Bibliography (`bib-path`) | `config.org` | `<notes>/bib/references.bib` |
| LaTeX setup file | `config.org` (`setupfile`) | `<notes>/latex/setup-latex.org` |
| Glossary sources | notes root | `<notes>/glossary/{gen,tech}_acronyms.org` |

`device.el` only detects the device: Termux tablet/phone via the `PREFIX`
environment variable, otherwise `laptop` on Linux, macOS and Windows.

`private.el` (optional, git-ignored) sets identity and mail paths:

```elisp
(setq user-full-name "Your Name"
      user-mail-address "you@example.com")
```

If it is missing, Emacs still starts.

---

## Key bindings

Full table: `org/keymaps.org`.

| Key | Action |
|---|---|
| `C-c i …` | Citations, PDF, org-noter, timestamps, refile |
| `C-c r …` | org-roam: find, insert, capture, dailies, tags, graph, DB rebuild |
| `C-c A …` | Local AI: `r` start server, `k` stop, `a` chat, `s` send, `m` menu |
| `C-c g p` / `u` | Pull / push the notes git repo |
| `C-c c` / `C-c a` | Capture / agenda |
| `C-c h` / `k` / `p` / `b` | Org headings / ripgrep / find file / buffers |
| `C-c R` / `O` | Recent files / recent Org files |
| `C-c f t` | Set file tags |
| `C-c v` | PDF in vertical split |
| `C-c t` / `C-c T` | Tangle `config.org` / tangle all modules |
| `C-c m` | mu4e (laptop) |
| `M-o`, `C-x g`, `C-z` | ace-window, Magit, undo |

---

## Main packages

Managed with `use-package` + straight.el, loaded lazily where possible.

`org`, `org-roam` (+ `org-roam-ui`), `citar` + `citar-org-roam`, `org-noter` +
`org-pdftools`, `pdf-tools`, `vertico` + `orderless` + `consult` + `marginalia`
+ `embark`, `magit`, `auctex` + `cdlatex` + `reftex`, `org-glossary`,
`org-transclusion`, `org-modern`, `org-appear`, `org-fragtog`, `yasnippet` +
`yankpad`, `flyspell` + `flyspell-correct`, `org-alert`, `mu4e` (laptop),
`calibredb` (laptop), `spice-mode`, `gptel`.

---

## Design notes

- **Tangling is incremental.** `my/tangle-if-needed` retangles a module only if its `.org` is newer than its `.el`. `C-c t` forces `config.org`; `C-c T` runs all modules.
- **Agenda files are scanned, not listed.** `my/update-agenda-files` takes the notes root (top level) and `roam/` and skips `build`, `ltximg`, `images`, `bib`, `latex`, `.git` and similar.
- **org-alert runs on a timer.** `org-alert-enable` opens every agenda file at startup, so it is not used. A file opts in with `#+ALERT: yes`.
- **PDFs open in the right half.** `display-buffer-alist` routes document buffers there however they are opened.
- **Glossary `.tex` files are generated** on save from the two `glossary/*.org` sources. Duplicate keys abort generation with a warning.
- **Property drawers use UPPERCASE keys** (`:PROPERTIES:`, `:ID:`, `:ROAM_REFS:`). Literature notes carry `:ROAM_REFS: @citekey`, which is what registers the citation in org-roam v2. The `#+roam_refs:` keyword is not read by v2.

---

## Local AI (optional)

`org/ai.org` talks to a local [Ollama](https://ollama.com) server through
`gptel`. No cloud keys are configured. Cloud tools are used by hand in a
browser, and nothing is sent automatically.

Setup used here (no root, no system service):

1. Download `ollama-linux-amd64.tar.zst` from ollama.com and extract it to `/wspace/src/ollama/` (`bin/`, `lib/`).
2. Put models in `/wspace/src/ollama/models/` (the config sets `OLLAMA_MODELS`).
3. `ollama pull qwen3:8b`.
4. In Emacs: `C-c A r` to start the server, `C-c A a` for a chat buffer, `C-c A s` to send, `C-c A k` to stop.

The server listens on `127.0.0.1:11434` only. To use a different install
path, change `my/ollama-dir` in `org/ai.org`.

Honest limits: on CPU only, `qwen3:8b` produces about 7 tokens/s. It is good
for summarizing your own notes and short definitions, but it is shaky on
device-physics mechanisms. Check anything technical against a textbook.
Do not put NDA or PDK-derived text into any model.

To remove it: delete `org/ai.org` and its entry in the two module lists in
`config.org`, then `rm -r /wspace/src/ollama`.

---

## Devices

| Feature | Laptop | Tablet / phone (Termux) |
|---|---|---|
| Notes, org-roam, capture, agenda | ✓ | ✓ |
| mu4e, org-roam-ui, Calibre, Piper TTS | ✓ | — |
| PDF annotation, LaTeX export | ✓ | limited / untested |

Termux and tablet support is partly untested. A known gap: some mobile tweaks
in `config.org` test for a device name that `device.el` never returns.

---

## Troubleshooting

| Symptom | Fix |
|---|---|
| Wrong notes path | `M-: my/notes-root-dir`, then fix `config.org` |
| Config change not taking effect | `C-c t` (or `C-c T`), then restart Emacs |
| org-roam DB errors or stale links | `C-c r s` (safe rebuild) |
| Literature note not linked to its citekey | Add `:ROAM_REFS: @citekey` to its property drawer, then `C-c r s` |
| LaTeX export fails | Check `texlive-full` and `latexmk` |
| Glossary `.tex` not updating | Look for a duplicate-key warning in `*Messages*` |
| `C-c A a` gets no answer | `C-c A r` first; check `ss -ltn \| grep 11434` |
| Startup trace | `MY_DEBUG_DEVICE=1 emacs` |

The startup messages `Deferring initialization of spice-hide-line-prefix…`
and `Clearing removed files… / Processing modified files…` are normal
(`spice-mode` autoloads and the org-roam DB sync).

---

## Syncing

- **Git** for this config and, optionally, the notes repo (`C-c g p` / `u`).
- **Syncthing** for notes between devices. Keep `org-roam.db` out of sync; it is a local cache.

---

## License

MIT
