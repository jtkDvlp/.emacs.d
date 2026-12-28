# Umbau der Emacs-Konfiguration – Befund und Plan

Stand: 2026-10-21. Grundlage ist der Commit `a116aa1` („Some settings“, März
2025). Alles hier ist **Lesart des Codes** — in der Umgebung, in der der
Plan entstand, läuft kein Emacs. Was als Fehler markiert ist, wurde nicht
beobachtet, sondern aus dem Code geschlossen.

**Fortschritt:** Phase 1 ist umgesetzt (siehe dort, mit Ergebnis);
der aktuelle Aufbau steht in der CLAUDE.md.

Inhalt:

1. Bestandsaufnahme
2. Befunde zur Grundstruktur (Dateiablage, Dateiaufbau, use-package,
   Paketverwaltung)
3. Nebenbei gefundene Fehler
4. Zielbild
5. Plan: Phasen und Reihenfolge des Paket-Reviews
6. Paketinventar
7. Entschiedene Fragen

---

## 1. Bestandsaufnahme

28 Dateien, rund 2 800 Zeilen Elisp, etwa 60 Pakete (davon rund 45 von
MELPA/ELPA, der Rest eingebaut). Die Konfiguration ist über Jahre
gewachsen (erste Commits 2020) und folgt einem erkennbaren Konzept:

- **Ein eigenes Tastaturkonzept** (README): globale Präfixe je Aufgabe
  (`M-'` Bildschirme, `M-v` Versionskontrolle, `M-c` Mehrfach-Cursor,
  `M-- ` Lesezeichen, `C-M--` Org-Erfassung, `M-j` Springen), und eine
  **sprachübergreifend gleiche Belegung für strukturelles Editieren**
  (`C-<Pfeil>` bewegen, `M-<Pfeil>` slurp/barf/raise, `C-M-<Pfeil>`
  vertauschen, `C-k`/`M-k` löschen) — in Clojure, Elisp, Python, JS, TS
  und HTML jeweils sinngemäß gleich.
- **Eigene Werkzeuge**: ein IDE-Fensterlayout über `display-buffer-alist`
  (`pkg--ide`), Fenster-Spiegelung (`pkg--window-mirror`), Zoom, Narrow,
  ein umfangreicher CIDER-Aufsatz (Leiningen-Profile, figwheel-main,
  System-Start/-Stop über `user/system-go!`), Gerrit-Push in magit.
- **Technische Basis**: package.el + use-package, ivy/counsel, company,
  flycheck, projectile, smartparens, spaceline, elscreen.

Diese Basis war um 2018–2020 der Stand der Dinge. Seitdem hat sich das
Ökosystem deutlich bewegt — vor allem durch Funktionen, die **in Emacs
selbst** gelandet sind:

| Emacs-Version | eingebaut seitdem | ersetzt hier (Kandidat) |
|---|---|---|
| 26.1 | `display-line-numbers-mode` | `linum` (seit 29.1 obsolet) |
| 27.1 | `early-init.el`, `tab-bar-mode`, `windmove-swap-states-*` | `elscreen`, `buffer-move`, UI-Abschaltung in `init` |
| 28.1 | `repeat-mode`, `use-short-answers`, `undo-redo`, ausgereiftes `project.el` | `smartrep`, `defalias yes-or-no-p`, Teile von `undo-tree`, ggf. `projectile` |
| 29.1 | `use-package`, `eglot` (LSP), `treesit` (tree-sitter), `setopt`, `--init-directory`, `package-vc` | `tide`, `elpy`, `xref-js2`, `js2-mode`, … ; `custom-set-variables` im Code |
| 30.1 | `which-key`, `use-package :vc`, `completion-preview-mode` | `which-key` von MELPA |

Daraus folgt die Leitlinie für „state of the art“ in einem Satz:
**Pakete bevorzugen, die auf Emacs' Standard-Schnittstellen aufsetzen** —
`completing-read`, `completion-at-point`, `xref`, `flymake`, `project`,
`eldoc`, `display-buffer-alist`. Solche Pakete sind gegeneinander
austauschbar und brauchen keinen Klebstoff. Die heutige Konfiguration hat
viel Klebstoff, gerade weil ivy, company, flycheck und projectile je eine
eigene Welt mitbringen (`projectile-completion-system 'ivy`,
`magit-completing-read-function 'ivy-completing-read`,
`counsel-esh-history`, `company-php`-Backend, …).

---

## 2. Befunde zur Grundstruktur

Nummeriert, damit wir uns darauf beziehen können: **S** = Dateiablage,
**F** = Aufbau der Dateien, **U** = use-package, **P** = Paketverwaltung.

### Dateiablage

**S1 – Es gibt kein `early-init.el`.** Menü-, Werkzeug- und Scrollleiste
werden erst abgeschaltet, wenn `base--apperance` geladen ist, und das Fenster
wird erst am Ende maximiert — der erste Frame flackert sichtbar. Außerdem
ist `package-enable-at-startup nil` in `configuration.el` wirkungslos: Seit
Emacs 27 hat Emacs die Pakete zu diesem Zeitpunkt längst aktiviert, und das
anschließende `package-initialize` aktiviert sie ein zweites Mal.

**S2 – Konfiguration und eigene Bibliotheken liegen gemischt.**
`configuration/` enthält zwei Arten Datei: Module mit Seiteneffekten beim
Laden (Variablen setzen, Modi einschalten, Tasten binden) und Bibliotheken
ohne solche (`pkg--ide`, `pkg--zoom`, …), die nur Funktionen bereitstellen.
Die Trennung ist real — eine Bibliothek ließe sich als Paket herauslösen,
wie es mit `simple-bookmarks` und `web-mode-edit-element` offenbar schon
geschehen ist —, aber sie ist nur am Präfix ablesbar.

**S3 – Die Präfixe sagen das Falsche.** In Elisp bedeutet `--` im Namen
„intern“ (`paket--hilfsfunktion`); `base--apperance` liest sich als
„interne Funktion `apperance` des Pakets `base`“. Ein Präfix ist nötig —
Feature-Namen teilen sich einen globalen Namensraum, `(provide 'completion)`
würde kollidieren —, aber er sollte sprechend sein. Und `base` trennt
nichts: Alles, was keine Sprache ist, ist `base`. (Nebenbei: „apperance“
statt „appearance“.)

**S4 – Sammelbecken statt Themen.** Die Richtlinie verlangt Gliederung nach
Thema, nicht nach Schicht oder Gefühl. Heute:

| Datei | Zeilen | enthält u. a. |
|---|---:|---|
| `base--interface.el` | 296 | Vervollständigung (ivy, counsel, swiper), Fenster (winner, fullframe, buffer-move, elscreen, ace-window), Vergleich (ediff, ztree), Springen (ace-jump), Editieren (expand-region, undo-tree, multiple-cursors), Tastenhilfe (which-key), Zoom, Makros |
| `base--development.el` | 344 | Klammern, Einrückung, Vervollständigung im Buffer, Git, Syntaxprüfung, Snippets, Symbol-Hervorhebung, REST-Client, SQL, HTTP-Server, Markdown, Log-Betrachter, IDE-Layout |
| `base--filemanagement.el` | 204 | Projekte, Dateibaum, Lesezeichen (mit MySQL-Verbindungen), Auto-Commit, Zeichenkodierung, Auto-Revert, eine `zsh`-Funktion |

Wer etwa die Vervollständigung umbaut, sucht heute in vier Dateien
(`interface`, `filemanagement`, `development`, `shell`).

**S5 – Erzeugtes liegt verstreut.** `.gitignore` zählt zehn Einzeldateien
auf (`recentf`, `projectile.cache`, `bookmarks`, …), `.mc-lists.el` liegt
im Wurzelverzeichnis, und jedes neue Paket legt seine Datei irgendwo dazu.
`custom.el` ist versioniert **und** in `.gitignore` — eine leere Datei im
Repo, deren Änderungen niemand sieht. Das ist das Emacs-Gegenstück zur
Regel „`target/` ist jederzeit löschbar“: Es gibt kein `target/`.

**S6 – Maschinenspezifisches steht im versionierten Code.** `init.el` setzt
`env-jira-host-url`. Das gehört in eine lokale, nicht versionierte Datei.

**S7 – Was schon stimmt:** `snippets/` und `eshell/alias` sind
handgeschrieben und versioniert — das ist die Rolle von `resources/`. Das
bleibt so.

### Aufbau der Dateien

**F1 – Kein Dateikopf, kein `lexical-binding`.** Keine Datei beginnt mit
`;;; name.el --- Zweck -*- lexical-binding: t; -*-`. Damit läuft alles mit
dynamischer Bindung: Lambdas schließen keine Variablen ein, der
Byte-Compiler warnt, und neuere Emacs-Versionen melden die fehlende Angabe
ausdrücklich. Zugleich fehlt je Datei die Beschreibung von Sinn und Zweck
(`;;; Commentary:`), die die Richtlinie für jeden Namespace verlangt.

**F2 – Drei Mechanismen für Einstellungen.** `setq`/`setq-default`,
`set-default` und `custom-set-variables` — Letzteres an sieben Stellen, auch
mitten in einem `use-package … :config`. `custom-set-variables` ist das
Ausgabeformat von Customize und gehört in `custom.el`; im Code ist es
irreführend, weil Customize beim Speichern dieselben Variablen in `custom.el`
schreibt und dann zwei Stände konkurrieren. Ersatz: `:custom` in
use-package bzw. `setopt` (Emacs 29) — beide rufen, anders als `setq`, die
Setter einer `defcustom` auf.

**F3 – Duplikate.** Der Block für strukturelles Editieren (≈ 25 Zeilen)
steht **siebenmal** im Code: in `clojure-mode-map`, zweimal hintereinander
in `cider-repl-mode-map`, in `emacs-lisp-mode-map`, `python-mode-map`,
`js2-mode-map` und `tide-mode-map`. Jede Abweichung zwischen den Kopien ist
heute Zufall oder Absicht, ohne dass man es sieht. Kleiner: Die
Host-Formatierung von `simple-httpd` steht in `base--development` und
`lang--html` je einmal.

**F4 – Formatierung.** Tabulatoren in zehn Dateien, 29 Zeilen über 80
Zeichen, ein deutscher Kommentar (`base--shell`). Alles drei widerspricht
der Richtlinie.

**F5 – Veraltetes und Totes.** Obsolet: `linum`, `x-select-enable-clipboard`,
`utf-translate-cjk-mode`, `(add-to-list 'image-types 'svg)` (Behelf für alte
macOS-Builds), `cider-grimoire` (aus CIDER entfernt), `scss-mode` (seit
Emacs 25 in `css-mode` enthalten). Tot: die `eval-sexp-fu-*`-Variablen (das
Paket wird nicht geladen), auskommentiertes PHP, `google-translate`,
`spacemacs-theme`.

**F6 – Hilfsfunktionen stecken in `:config`.** Fast 70 `defun`s sind in
use-package-Blöcken definiert, darunter 100 Zeilen Leiningen-/figwheel-Logik
in `cider`. Das funktioniert, aber der Byte-Compiler sieht sie erst zur
Laufzeit (Warnungen „function not known“), und Querbezüge sind unsichtbar:
`with-elscreen` (definiert bei `elscreen`) benutzt `ediff`,
`save-all-buffers` (bei `projectile`) hat mit Projekten nichts zu tun.

### use-package

**Ist use-package „the way to go“? Ja.** Es ist seit Emacs 29 eingebaut,
der faktische Standard, deklarativ und gut lesbar. Die Alternativen:

| Alternative | Was sie anders macht | Warum nicht hier |
|---|---|---|
| reines Elisp (`with-eval-after-load`, `keymap-set`, `add-hook`) | keine Makro-Magie, alles explizit | deutlich mehr Zeilen für dieselbe Aussage; das verzögerte Laden muss man selbst bauen |
| `leaf.el` | ähnlich wie use-package, strenger | Nischenlösung; kein Vorteil, der einen Wechsel trägt |
| `setup.el` | erweiterbar, minimalistisch | dasselbe; kleinere Gemeinschaft, weniger Beispiele |
| Literate Config (`config.org`, per org-babel „getangelt“) | Prosa und Code in einem Dokument | ein Übersetzungsschritt mehr; Fehlermeldungen zeigen auf die erzeugte Datei; Byte-Compiler und Linter sehen den Code nur mittelbar. Der Dokumentationsnutzen ist mit Dateiköpfen und Kommentaren billiger zu haben. |
| Starter-Kit (Doom, Spacemacs, Prelude) | fertige Gesamtkonfiguration | würde das eigene Tastaturkonzept überschreiben — das ist hier das Wertvollste. Einzelne Ideen lohnt es zu übernehmen, etwa die `early-init`-Voreinstellungen aus `minimal-emacs.d`. |

**Aber: use-package wird heute nicht idiomatisch benutzt.**

**U1 – `:bind*` als Standard.** Fast jede Belegung geht über `:bind*`,
also in die Override-Map, die **alle** Mode-Maps schlägt. Die README sagt
das Gegenteil („dont override global bindings“). Mit `:map` wirkt das
Sternchen gar nicht (siehe CLAUDE.md, WATCHOUT). Vorschlag: `:bind` als
Regel, `:bind*` nur für wenige, bewusst globale Tasten, mit Kommentar.

**U2 – `:requires` statt `:after`.** `:requires` überspringt die
Deklaration still, wenn das Feature beim Auswerten noch nicht geladen ist.
Bei `company-php :requires flycheck` wäre das der Fall gewesen (flycheck
lädt über `:hook` verzögert) — PHP ist auskommentiert, deshalb ist es
nicht aufgefallen.

**U3 – Widersprüche in einzelnen Blöcken.** `ztree` hat `:demand t` und
`:commands` (das eine lädt sofort, das andere verzögert); `elscreen` hat
zwei `:init`-Abschnitte; `aggressive-indent` schaltet den **globalen** Modus
aus dem Hook **jedes** Programmier-Buffers ein; `pkg--*` haben ein
`:load-path`, obwohl `configuration/` schon im `load-path` steht.

**U4 – Bootstrap an use-package vorbei.** `diminish`, `smartrep`,
`doom-themes` und `exec-path-from-shell` werden von Hand installiert — und
zwar nur, wenn `doom-themes` fehlt. `exec-path-from-shell` wird danach nie
benutzt; der `PATH` wird stattdessen per `echo -n $PATH` übernommen, was in
einer GUI-Emacs unter macOS die Login-Shell nicht liest.

**Vorschlag für Konventionen** (kommen nach Absprache in die CLAUDE.md):

- Reihenfolge der Schlüsselwörter immer gleich: `:ensure`, `:demand`/
  `:defer`, `:after`, `:commands`, `:mode`, `:hook`, `:bind`, `:custom`,
  `:init`, `:config`. use-package ist das egal, dem Leser nicht.
- `:custom` für Variablen, `:config` nur für Code.
- Eingebaute Pakete mit `:ensure nil`, Emacs-Grundeinstellungen in einem
  `(use-package emacs …)`-Block statt verstreuter `setq`s.
- Kein `:requires`; `:after`, wo eine Reihenfolge nötig ist.
- Hilfsfunktionen ab einer Handvoll Zeilen in eine eigene Bibliothek unter
  `lisp/`, kleine als Top-Level-`defun` im Modul — nicht in `:config`.

### Paketverwaltung

**P1 – Archive über `http://`.** Pakete sind ausführbarer Code; sie
unverschlüsselt zu laden, ist eine offene Tür. Außerdem fehlt NonGNU ELPA,
und es gibt keine Prioritäten (welches Archiv gewinnt, wenn beide ein Paket
anbieten).

**P2 – Werkzeug.** Empfehlung: **package.el + use-package bleiben**,
ergänzt um `package-vc` für eigene Pakete direkt aus dem Git-Repo. Beides
ist eingebaut, ohne Fremdbootstrap. Der eine echte Nachteil: package.el
kennt keine Lockdatei; ein frischer Rechner bekommt die jeweils neueste
Version. Ist Reproduzierbarkeit über mehrere Rechner wichtig, ist
**elpaca** (oder `straight.el`) mit Lockdatei die Alternative — mit einem
Bootstrap-Block mehr und eigener Fehlersuche. Siehe Frage Q2.

**Entschieden (Q2): elpaca.** Gleiche Paketversionen sind wichtig. elpaca
klont jedes Paket als Git-Repo und hält die Commits in einer Lockdatei
fest; die kommt nach `etc/` und wird versioniert, der Klon-Baum
`elpaca/` nicht. Eigene Pakete bekommen ein Rezept auf ihr Repo. Was das
für Phase 1 heißt, steht dort unter 1.2.

---

## 3. Nebenbei gefundene Fehler

Aus dem Code geschlossen, nicht beobachtet. Behoben werden sie im
Paket-Review des jeweiligen Themas (entschieden, Q6) — manche Pakete
fallen dort ganz weg, und der Fehler mit ihnen.

| Nr. | Ort | Was passiert (vermutlich) |
|---|---|---|
| B1 ✅ (2.2) | `base--organisation.el:125` | `("C--" . org-narrow-to-subtree)` steht vor `:map org-mode-map`, also **global** in der Override-Map. Weil Org nach `base--interface` lädt, verdrängt es dort `narrow/narrow-dwim`: `C--` lädt in jedem Buffer Org und ruft `org-narrow-to-subtree`. |
| B2 ✅ (2.2) | `pkg--narrow.el:4` | `(narrow-to-region)` ohne Argumente — bei aktiver Region ein Fehler „wrong number of arguments“. Vom Byte-Compiler bestätigt. |
| B3 | `lang--typescript.el:9` | `before-save`-Hook auf `tide-formater-before-save`; die Funktion heißt `tide-format-before-save`. Und der Hook ist global, nicht buffer-lokal. Sobald einmal eine TS-Datei offen war, sollte **jedes** Speichern mit einem Fehler abbrechen. |
| B4 ✅ (2.2) | `lang--javascript.el:83` | `"M-J "` (mit Leerzeichen) auf `xref-pop-maker-stack` — die Funktion heißt `xref-pop-marker-stack`, seit Emacs 29 `xref-go-back`. |
| B5 ✅ (2.2) | `lang--typescript.el:57` | `"C-C M-j"` — großes C, also `C-S-c`; gemeint war wohl `C-c`. |
| B6 | `lang--basic.el:3` | `basic-mode` mit `:ensure nil`, ist aber ein MELPA-Paket — auf einem frischen Rechner fehlt es. Außerdem: `.inc`-Dateien als BASIC? |
| B7 ✅ (2.13) | `base--development.el:153` | `prettify-symbols-alist` per `setq` statt `setq-local` — die Liste gilt für alle Buffer, auch für Modi mit eigener Liste. |

---

## 4. Zielbild

Die Projektstruktur der Richtlinie (`src/`, `resources/`, `target/`,
`dev/`, `scripts/`) passt nur sinngemäß: Emacs schreibt `init.el` und
`early-init.el` im Wurzelverzeichnis vor, und `src/jtkdvlp/<artifact>/`
wäre eine Ebene, die nichts trennt. Vorschlag — als bewusste Abweichung in
der CLAUDE.md festzuhalten:

```
~/.emacs.d/
├── early-init.el     vor dem ersten Frame: GC-Grenze, Paketsystem, Frame-Voreinstellungen
├── init.el           lädt die Module in fester Reihenfolge – sonst nichts
├── modules/          Konfiguration, ein Thema je Datei          (Rolle: src/)
│   ├── init-packages.el      Archive, Prioritäten, use-package-Voreinstellungen
│   ├── init-core.el          (use-package emacs …): Kodierung, Sicherungen, Grundverhalten
│   ├── init-keys.el          Tastaturkonzept: Präfix-Maps, repeat-mode, which-key
│   ├── init-completion.el    Vervollständigung im Minibuffer
│   ├── init-project.el
│   ├── init-windows.el       Fenster, Arbeitsbereiche, IDE-Layout
│   ├── init-editing.el
│   ├── init-structural-editing.el   die eine sexp-Belegung für alle Sprachen
│   ├── init-vc.el            magit, ediff
│   ├── init-shell.el
│   ├── init-org.el
│   ├── init-appearance.el
│   ├── init-lang-clojure.el, init-lang-elisp.el, …
│   └── init-logview.el, init-restclient.el, …   je Werkzeug, auch wenn klein
├── lisp/             eigene Bibliotheken, ohne Seiteneffekte    (Rolle: src/)
│   ├── jtk-ide.el, jtk-window-mirror.el, jtk-zoom.el, jtk-narrow.el
│   └── jtk-cider.el          Leiningen-/figwheel-Helfer aus lang--clojure
│                     (auch die handgeschriebenen yasnippet-Vorlagen und
│                     eshell-Aliase, Rolle: resources/)
├── etc/              von Paketen geschriebene Konfiguration (no-littering),
│                     versioniert, was gepflegt ist (z. B. mc-lists)
├── var/              Zustand und Caches (no-littering), inkl. custom.el,
│                     nicht versioniert                            (Rolle: target/)
├── local.el          maschinenspezifisch (Jira-URL, …), nicht versioniert
├── elpaca/, eln-cache/  Paket-Klone und native Kompilate, nicht versioniert
│                     (die elpaca-Lockdatei liegt versioniert in etc/)
└── dev/              plan.md, tmp/ (nicht versioniert)
```

Begründung der Ebenen nach der Frage „Was trennt sie *heute*?“:

- `modules/` ↔ `lisp/` trennt Konfiguration (Seiteneffekte beim Laden) von
  Bibliotheken (nur Definitionen). Bibliotheken lassen sich einzeln
  byte-kompilieren, testen und als Paket herauslösen.
- `etc/` ↔ `var/` übernimmt die Unterscheidung von
  [no-littering](https://github.com/emacscollective/no-littering): gepflegte
  Dateien gegen wegwerfbaren Zustand. `var/` ist damit fast das
  löschbare `target/` — bis auf Verläufe (recentf, savehist), die man beim
  Löschen verliert, ohne dass etwas kaputtgeht.
- Präfix `init-` für Module (verbreitet, z. B. bei purcell/emacs.d), `jtk-`
  für eigene Bibliotheken und deren Symbole — statt heute `zoom/inc`, was
  nicht der Elisp-Konvention entspricht und mit dem MELPA-Paket `zoom`
  kollidieren kann.

**Tastaturkonzept als eigenes Thema.** Die README beschreibt es, der Code
verteilt es. `init-keys.el` legt die Präfix-Maps an (`defvar-keymap` bzw.
`bind-keys :prefix-map`, mit which-key-Beschriftung), die Themen-Module
hängen sich hinein. Das strukturelle Editieren wird **eine** Keymap, die
jede Sprache übernimmt und nur dort überschreibt, wo sie wirklich abweicht
(JS: Zeilen statt sexps vertauschen; HTML: Elemente statt sexps).

**Sichtung billig machen.** Neben der Parallel-Instanz per
`--init-directory` (siehe CLAUDE.md) ein Prüfskript, das Emacs im
Batch-Modus mit der Konfiguration lädt und alle Module byte-kompiliert.
Dasselbe läuft als GitHub-Action, damit jeder Push ohne lokales Emacs
geprüft wird. Beides ist freigegeben (Q5).

*Korrektur (nach Umsetzung):* Hier stand, das Prüfskript fange Fehler wie
B3 und B4 ohne Zutun. Das stimmt nicht. Funktionsnamen in `:hook`,
`:bind` und `:commands` sind für den Byte-Compiler Daten, kein Aufruf;
er meldet sie nicht. (B2 dagegen meldet er, weil dort eine Funktion
mit falscher Argumentzahl aufgerufen wird.) Das fängt erst eine Prüfung nach dem Laden, die
jedes gebundene Kommando und jede Hook-Funktion auf `fboundp` prüft — und
dafür müssten die verzögert geladenen Pakete erst geladen werden. Offener
Punkt für das Prüfskript.

---

## 5. Plan

Zwei Grundsätze für die Reihenfolge:

1. **Erst umziehen, dann umbauen.** Phase 1 ändert die Struktur, aber
   nicht das Verhalten. So bleibt jeder spätere Diff klein und zeigt nur
   die fachliche Änderung — und wenn nach Phase 1 etwas anders ist, ist es
   ein Fehler des Umzugs, keine Absicht.
2. **Im Paket-Review zuerst das, worauf anderes aufsetzt.** Wer zuerst
   eine Sprache aufräumt und danach die Vervollständigung tauscht, fasst
   die Sprache zweimal an.

### Phase 0 – Klären und messen (bei dir)

- ~~Offene Fragen in Abschnitt 7 beantworten.~~ Erledigt, siehe dort.
- Die neueste stabile Emacs-Version installieren. Welche das ist und
  welcher macOS-Build sich empfiehlt (Kandidat: `emacs-plus` über Homebrew,
  mit nativer Kompilierung), sehe ich vor Phase 1 nach — siehe unten,
  „Netzzugriffe“.
- Im Paketinventar (Abschnitt 6) die Spalte „benutzt?“ füllen. Was nicht
  mehr benutzt wird, fliegt ohne Review — das ist der billigste Gewinn.
- Baseline festhalten: Emacs-Version (`M-x emacs-version`), Startzeit
  (`M-x emacs-init-time`, dreimal, nach eingeschwungenem System), und mit
  `(setq use-package-compute-statistics t)` am Anfang von `init.el` die
  Ausgabe von `M-x use-package-report`. Die Zahlen kommen in die CLAUDE.md.
  Gemessen wird mit der **heutigen Konfiguration auf dem neuen Emacs** —
  sonst vergleicht der Wert nach dem Umbau zwei Dinge auf einmal. Startet
  die heutige Konfiguration dort nicht, ist genau das der erste Befund.

### Phase 1 – Fundament, verhaltensneutral (ein PR, mehrere Commits)

**Netzzugriffe, am Stück vor Beginn:** aktuelle stabile Emacs-Version und
empfohlener macOS-Build; elpaca-Bootstrap-Block, Lockdatei-Funktionen und
use-package-Anbindung in der aktuellen Doku; Variablenliste von
no-littering (welche Pfade es umbiegt, etwa für eshell); die
GitHub-Action zum Installieren von Emacs (`purcell/setup-emacs`) und die
dort verfügbaren Versionen. Danach läuft Phase 1 ohne weitere Zugriffe —
bis auf die CI-Läufe selbst, die auf GitHub stattfinden.

| Schritt | Inhalt | löst |
|---|---|---|
| ✅ 1.0 | Prüfskript unter `scripts/` (Batch-Laden der Konfiguration, Byte-Compile aller Module, Warnungen gesammelt ausgeben) und GitHub-Action, die es bei jedem Push ausführt — **zuerst, gegen den heutigen Stand.** Die Warnungen von heute sind die Baseline; jeder folgende Schritt zeigt, ob er welche hinzufügt. | — |
| ✅ 1.1 | `early-init.el`: ~~GC-Grenze für den Start~~ (nicht ohne Messung, also Phase 3), `package-enable-at-startup nil` (verlangt elpaca ohnehin), Frame-Voreinstellungen (Leisten aus, maximiert) über `default-frame-alist` | S1 |
| ✅ 1.2 | Paketverwaltung auf elpaca: Bootstrap, `elpaca-use-package-mode`, Lockdatei nach `etc/`, Rezepte für die eigenen Pakete auf ihre Repos; Bootstrap-Pakete (`diminish`, `smartrep`, …) als normale Deklarationen; `exec-path-from-shell` statt PATH-Eigenbau | P1, P2, U4 |
| ✅ 1.3 | `no-littering`; `.gitignore` auf `var/`, `elpaca/`, `eln-cache/`, `local.el`, `dev/tmp/` reduzieren; `custom-file` nach `var/`, `custom.el` aus dem Repo; `local.el` für `env-jira-host-url` | S5, S6 |
| ✅ 1.4 | Dateiköpfe mit `lexical-binding` und Commentary; Tabs zu Leerzeichen; Kommentare englisch. ~~Zeilen über 80 Zeichen~~ → Phase 2, siehe unten | F1, F4 |
| ✅ 1.5 | Umzug in `modules/` und `lisp/`: **nur `git mv` und Verschieben ganzer Blöcke**, kein Inhalt geändert, eigener Commit je Thema | S2–S4 |
| ✅ 1.6 | Einstellungen vereinheitlichen: `custom-set-variables` → `:custom`/`setopt`. ~~`(use-package emacs …)`~~ — `setopt` in `init-core` sagt dasselbe ohne Makro | F2 |
| ✅ 1.7 | Eigene Bibliotheken: Präfix `jtk-`. ~~Hilfsfunktionen aus `:config` nach `lisp/`~~ → Phase 2, siehe unten | F6 |
| ✅ 1.8 | Eine Keymap für strukturelles Editieren statt sieben Kopien; Abweichungen je Sprache sichtbar machen (vorher Tabelle der heutigen Unterschiede, damit nichts still verloren geht) | F3 |

**WATCHOUT für 1.2:** elpaca installiert und aktiviert Pakete
**asynchron, nach** dem Durchlauf von `init.el`. Code außerhalb eines
`use-package`-Blocks, der ein Paket voraussetzt — heute etwa
`(require 'smartrep)` und `(load-theme 'doom-one t)` auf oberster Ebene —
läuft dann, bevor das Paket da ist. Alles Paketabhängige gehört deshalb
in den jeweiligen Block (`:config`), notfalls hinter `elpaca-wait`. Und
eingebaute Pakete brauchen weiterhin `:ensure nil`, sonst holt elpaca eine
zweite Fassung aus Git (bei `org` womöglich gewollt — Entscheidung in 2.10).

Toter Code und obsolete Aufrufe (F5) bleiben in Phase 1 stehen, wo ihr
Entfernen Verhalten ändert (`linum`), und fliegen, wo es keines ändert
(`eval-sexp-fu-*`, Auskommentiertes).

**Ergebnis 1.0–1.3** (Messwerte in der CLAUDE.md):

- Die Baseline gibt es nur halb. Der Stand vor dem Umbau lädt im
  Batch-Modus nicht: `(scroll-bar-mode -1)` gibt es in einem Emacs ohne
  GUI nicht, und die Builds in CI haben keine. Die Zahl der Warnungen
  von heute ist damit nicht messbar; die erste Zahl ist die nach 1.3.
- Danach: Laden ok, 93 Pakete aus der Lockdatei, 0 Compile-Fehler, 52
  Warnungen. Davon 23 „file has no `lexical-binding' directive“ (eine
  je Konfigurationsdatei, das erledigt 1.4), 14 Funktionen aus Paketen,
  die erst zur Laufzeit geladen werden, und 15 Einzelbefunde — darunter
  B2 (`narrow-to-region` ohne Argumente) und das obsolete `linum`.
- Eine Neuinstallation aus der Lockdatei ergibt dieselben Commits; ein
  absichtlich älter gesetzter Commit wird genau so installiert; ein
  fehlender Eintrag lässt `--verify-lock` scheitern.

**Reihenfolge für 1.4–1.8:** 1.5 (Umzug) vor 1.4 (Dateiköpfe), weil der
Dateikopf den Dateinamen trägt — sonst würde jeder Kopf zweimal
geschrieben.

**Vorarbeit für 1.8 — die sieben Kopien heute.** „gleich“ heißt: derselbe
Befehl wie in Clojure; „fehlt“: die Taste ist in dieser Mode-Map nicht
belegt (es gilt dann, was global oder in der Mode selbst liegt).

| Taste | Befehl in Clojure | CIDER-REPL | Elisp | Python | JS (js2) | TS (tide) | HTML (web-mode) |
|---|---|---|---|---|---|---|---|
| `C-<left>` | `sp-backward-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-backward` |
| `M-<left>` | `sp-forward-barf-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-edit-element-elements-contract-over-border` |
| `C-M-<left>` | `sp-backward-barf-sexp` | gleich | gleich | gleich | gleich | gleich | fehlt |
| `C-<right>` | `sp-forward-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-forward` |
| `M-<right>` | `sp-forward-slurp-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-edit-element-elements-expand-over-border` |
| `C-M-<right>` | `sp-backward-slurp-sexp` | gleich | gleich | gleich | gleich | gleich | fehlt |
| `C-<up>` | `sp-backward-up-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-parent` |
| `M-<up>` | `sp-convolute-sexp` | gleich | gleich | gleich | fehlt | fehlt | `web-mode-element-vanish` |
| `C-<down>` | `sp-down-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-child` |
| `M-<down>` | `sp-raise-sexp` | gleich | gleich | gleich | `js2r-unwrap` | fehlt | `web-mode-edit-element-elements-raise` |
| `C-M-<up>` | `sp-backward-transpose-sexp` | gleich | gleich | gleich | `js2-mode-forward-transpose` | `js2-mode-forward-transpose` | `web-mode-edit-element-elements-transpose-backward` |
| `C-M-<down>` | `sp-forward-transpose-sexp` | gleich | gleich | gleich | `js2-mode-backward-transpose` | `js2-mode-backward-transpose` | `web-mode-element-transpose` |
| `M-"` | `sp-wrap-doublequote` | gleich | gleich | gleich | fehlt | fehlt | fehlt |
| `C-(` | `sp-wrap-round` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-wrap` |
| `M-[` | `sp-wrap-square` | gleich | gleich | gleich | gleich | gleich | fehlt |
| `M-{` | `sp-wrap-curly` | gleich | gleich | gleich | gleich | gleich | fehlt |
| `C-M-(` | `sp-rewrap-sexp` | gleich | gleich | gleich | fehlt | fehlt | `web-mode-element-rename` |
| `C-k` | `sp-kill-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-element-kill` |
| `C-S-K` | `sp-unwrap-sexp` | gleich | gleich | gleich | gleich | gleich | `web-mode-edit-element-elements-dissolve` |
| `M-k` | `sp-splice-sexp-killing-forward` | gleich | gleich | gleich | gleich | gleich | `web-mode-edit-element-elements-kill-siblings-next` |
| `M-K` | `sp-splice-sexp-killing-backward` | gleich | gleich | gleich | fehlt | fehlt | `web-mode-edit-element-elements-kill-siblings-previous` |
| `C-M-k` | `sp-splice-sexp-killing-around` | gleich | gleich | gleich | gleich | gleich | `web-mode-edit-element-elements-kill-siblings` |
| `C-;` | `comment-dwim` | `sp-comment-dwim` | gleich | gleich | fehlt | fehlt | `web-mode-comment-or-uncomment` |

Was die Tabelle zeigt:

- Clojure, CIDER-REPL, Elisp und Python sind gleich — bis auf `C-;` in der
  REPL (`sp-comment-dwim` statt `comment-dwim`). Das ist der gemeinsame
  Kern.
- JS und TS sind eine Teilmenge; vertauscht wird zeilenweise
  (`js2-mode-*-transpose`), und `M-<down>` ist in JS `js2r-unwrap`.
  Die TS-Map benutzt dabei Funktionen, die erst `js2-mode`s `:config`
  definiert — ohne geladenes `js2-mode` zeigen die Tasten ins Leere.
- HTML belegt dieselben Tasten mit Element-Befehlen und lässt einige
  frei. Das bleibt eine eigene Map; gemeinsam ist dort nur die
  Tastenbedeutung, nicht der Befehl.
- Ob die Lücken in JS/TS (`M-<up>`, `M-"`, `C-M-(`, `M-K`, `C-;`) Absicht
  sind oder Versehen, weißt nur du — **Frage an dich** vor 1.8.

**Umzug auf dem Mac**, einmal nach dem Ziehen dieses Stands. Vorher
sichern; Emacs dabei beenden:

```
cd ~/.emacs.d
cp -a . ~/emacs.d-backup-$(date +%F)

mkdir -p var/projectile var/treemacs var/eshell
[ -s custom.el ]               && mv custom.el var/custom.el
[ -f recentf ]                 && mv recentf var/recentf-save.el
[ -f bookmarks ]               && mv bookmarks var/bookmark-default.el
[ -f projectile-bookmarks.eld ] && mv projectile-bookmarks.eld var/projectile/known-projects.el
[ -f simple-bookmarks ]        && mv simple-bookmarks var/simple-bookmarks.el
[ -f .cache/treemacs-persist ] && mv .cache/treemacs-persist var/treemacs/persist.org
[ -f eshell/history ]          && mv eshell/history var/eshell/history
[ -d transient ]               && mv transient var/transient

# Nur noch Cache bzw. vom alten package.el; elpaca baut neu auf.
rm -rf elpa projectile.cache auto-save-list .cache
```

Was danach in `git status` als unversioniert auftaucht, stammt aus dem
alten Stand und gehört entweder nach `var/` oder weg. Der erste Start
klont alle Pakete (einige Minuten).

**Ergebnis 1.4–1.8:**

- Jeder Schritt wurde gegen den Schnappschuss geprüft (Tastenbelegungen,
  Optionen, Hooks, Dateizuordnungen nach dem Laden aller Pakete). Leer
  blieb der Diff bei: Umzug der Sprachmodule, Dateiköpfen,
  `lexical-binding`, Tabs, Übersetzungen, toter Konfiguration. Beim
  Aufteilen der `base--`-Module änderte sich nur die Reihenfolge in
  `prog-mode-hook`; die dadurch getauschten Keymaps teilen keine Taste.
  Bei `setopt` fiel `inhibit-startup-echo-area-message` weg (war `t` und
  damit nie wirksam). Die `jtk-`-Umbenennung zeigt genau die neuen Namen,
  die gemeinsame Struktur-Keymap genau die fünf neuen Tasten in
  JavaScript.
- Beim Aufteilen sind alle 107 Formen wortgleich wieder angekommen
  (eigener Vergleich, Kommentare ausgenommen).
- `lexical-binding` hätte eine Stelle still gebrochen: `sql-mysql-for`
  (MySQL-Lesezeichen) bindet Variablen von `sql.el`, bevor es geladen
  ist. Behoben; alle anderen `let`-Bindungen auf Paket-Variablen geprüft.
- Warnungen: 31 statt 52 (nach 1.3).

**Bewusst nach Phase 2 verschoben**, weil es die Stellen ohnehin anfasst
und sonst zweimal: die 34 Zeilen über 80 Zeichen (ohne den elpaca-
Installer, der wörtlich wie upstream bleibt), die Hilfsfunktionen in
`:config` (F6), `:bind*` ohne Absicht (U1), `:requires` (U2), die
Widersprüche in einzelnen Blöcken (U3).

**Neue Befunde für Phase 2** (aus Schnappschuss und Prüfskript):

- `which-key` entfernt (2026-10-25): Das GNU-ELPA-Rezept klonte das ganze
  Emacs-Repository, auf dem Mac hing daran der erste Start. Das
  Prüfskript scheitert seitdem an solchen Paketen.
- `typescript-mode` ist nicht installiert — die aktuelle `tide`-Fassung
  zieht es nicht mehr mit. Der ganze `tide`-Block (`:after
  typescript-mode`) läuft deshalb nie; die TypeScript-Konfiguration ist
  wirkungslos, B3 damit auch.
- `basic-mode` ist nicht installiert (B6 bestätigt).
- `scss-mode` ist installiert, lässt sich aber nicht laden.
- `indium` legt `indium-chrome-profile/` im Wurzelverzeichnis an.
- `success-face` ist ohne `eval-sexp-fu` unbenutzt.

**Sichtung nach Phase 1:** Parallel-Instanz starten. Startet ohne Fehler
und ohne Warnungen im `*Messages*`-Buffer; Theme und Modeline wie bisher;
Stichproben der Tasten (`C-s`, `C-x f`, `M-#`, `M-v g`, `C-M-- t`,
`C-<rechts>` in Clojure und Elisp); ein Projekt öffnen, eine
Clojure-REPL starten, eine Org-Erfassung anlegen. Startzeit gegen die
Baseline.

Die Fehler B1–B7 aus Abschnitt 3 bleiben in Phase 1 bewusst stehen; sie
werden im Paket-Review behoben (Q6).

### Phase 2 – Paket-Review

Je Block ein PR. Für jedes Paket dieselben Fragen, in dieser Reihenfolge:

1. Benutzt du es noch? — Nein: raus.
2. Kann Emacs das inzwischen selbst?
3. Wird es noch gepflegt?
4. Setzt es auf die Standard-Schnittstellen auf (siehe Abschnitt 1)?
5. Ist die Konfiguration minimal, und passen die Tasten ins Konzept?

| Block | Inhalt (heute) | Warum an dieser Stelle | Kandidaten |
|---|---|---|---|
| 2.1 Vervollständigung | ivy, counsel, swiper, counsel-projectile (counsel-Teil) | Am stärksten verflochten: Projectile, magit, eshell-Verlauf, Suche, Buffer- und Dateiwahl hängen daran. Jeder spätere Block müsste sonst zweimal angefasst werden. | vertico, orderless, marginalia, consult, embark — alle auf `completing-read` |
| 2.2 Tastatur-Infrastruktur | smartrep, which-key, diminish, `bind-key`-Gebrauch | Legt fest, wie Präfix-Maps und Wiederholungs-Tasten gebaut werden — das benutzen alle folgenden Blöcke. | `repeat-mode`, eingebautes which-key (30), `defvar-keymap`; Lichter in der Modeline ggf. über die Modeline-Wahl in 2.11 |
| 2.3 Projekte | projectile, treemacs-projectile | Eshell-Prompt, Fenstertitel, elscreen, httpd, CIDER-Helfer und dashboard fragen das Projekt ab. | `project.el` (eingebaut) — oder projectile bewusst behalten; beides vertretbar |
| 2.4 Fenster und Arbeitsbereiche | elscreen, winner, ace-window, buffer-move, fullframe, `pkg--ide`, `pkg--window-mirror`, ediff/ztree-Anbindung | Hängt an 2.3 (Arbeitsbereich je Projekt). elscreen ist seit Jahren ungepflegt. | `tab-bar-mode`, `windmove-swap-states-*`, Side-Windows in `display-buffer-alist` für das IDE-Layout |
| 2.5 Editieren | undo-tree, ~~ace-jump-mode, expand-region~~ (in 2.2 ersetzt), multiple-cursors, smartparens, aggressive-indent, highlight-symbol, kmacro, narrow | Grundlage für die Sprachen; die gemeinsame sexp-Keymap aus 1.8 hängt an smartparens. | vundo + `undo-redo`, avy, expreg, symbol-overlay; smartparens vs. paredit/puni |
| 2.6 Prüfen, Vervollständigen im Buffer, Snippets | company, company-quickhelp, flycheck, yasnippet, yasnippet-snippets | Vor den Sprachen, weil LSP (2.7) sich daran anschließt. | corfu + cape (auf `completion-at-point`), flymake (eingebaut, eglot nutzt es), yasnippet bleibt wohl |
| 2.7 Sprach-Infrastruktur (LSP) | — (heute je Sprache eigene Lösung: tide, elpy, xref-js2, company-php) | Grundsatzentscheidung einmal treffen statt je Sprache. Nach 2.1 und 2.6, weil ein LSP-Client Vervollständigung und Prüfung beliefert. | **Neu aufgenommen (2026-10-25):** LSP-Client plus Language-Server je Sprache, dazu tree-sitter-Modi (`*-ts-mode`); Kandidaten im Inventar unter „Neue Pakete“ |
| 2.8 Sprachen | nach Gewicht: Clojure (cider, clj-refactor, parseedn, flycheck-clj-kondo, Einrückungsregeln, Leiningen-Helfer), Elisp, JS/TS (js2-mode, js2-refactor, xref-js2, indium, tide, npm-mode), HTML/CSS (web-mode, web-mode-edit-element, scss-/sass-mode), Python (elpy), C++ (platformio-mode), PHP, BASIC | Setzt 2.5–2.7 voraus. Clojure zuerst, weil es am meisten benutzt wird. | Clojure: clojure-lsp über eglot **neben** CIDER, ggf. clojure-ts-mode, `deps.edn` neben Leiningen. Übrige: meist eglot + `*-ts-mode` |
| 2.9 Werkzeuge | magit (Gerrit), git-auto-commit-mode, ediff, ztree, eshell, eshell-up, esh-autosuggest, restclient, sql, simple-httpd, logview, csv-mode, markdown-mode, simple-bookmarks | Weitgehend unabhängig; nach den Grundlagen, weil Vervollständigung und Projekte hineinspielen. | magit bleibt; restclient ist meines Wissens archiviert → `verb` prüfen; **eshell und eat** gemeinsam prüfen (gewünscht 2026-10-29): eshell bleibt die Shell in Emacs, eat als Terminal für Programme, die eins brauchen, und als Anzeige in eshell (`eat-eshell-mode`) |
| 2.10 TRAMP | — (vorher nichts eingestellt, Emacs' Vorgaben) | Gewünscht 2026-11-08: entfernte Rechner schnell und effizient nutzen. Nach 2.9, weil die Shells hineinspielen. | Kandidaten und offene Fragen im Abschnitt 2.10 |
| 2.11 Shell mit Clojure | eshell, eat, mistty, babashka | Gewünscht 2026-11-08: eine Shell mit Emacs' Funktionen, normalen Shell-Befehlen und Clojure wie mit Babashka, auch über TRAMP, die mit der Konfiguration kommt | eshell als Hauptshell, eat für Vollbild-Programme (ghostel später), `bbe` als Brücke zu Babashka |
| 2.12 Organisation | org (GTD), dashboard | Unabhängig, aber persönlich — braucht dein Urteil mehr als Technik. | org: eigene Konfiguration entfernt, dashboard entfernt (2026-11-09, beides nicht mehr gebraucht) |
| 2.13 Aussehen | doom-themes, spaceline, linum, rainbow-mode, rainbow-delimiters, Hervorhebung von `TODO`/`WATCHOUT`, Fenstertitel | Zuletzt: die Modeline zeigt Segmente aus 2.3, 2.4 und 2.6 (Projekt, IDE-Fenster, Prüfergebnisse) — erst wenn die feststehen, lohnt ihr Umbau. | doom-modeline oder eingebaute Modeline, `display-line-numbers-mode`, hl-todo |

#### ✅ 2.1 Vervollständigung (entschieden und umgesetzt 2026-10-25)

**Ersatz:** ivy, counsel, swiper und counsel-projectile durch
**vertico** (Liste im Minibuffer), **orderless** (Leerzeichen trennt
Suchbegriffe in beliebiger Reihenfolge, wie bei ivy), **marginalia**
(Zusatzinfos neben den Einträgen, etwa Tastenbelegung bei `M-x`),
**consult** (Befehle mit Vorschau: Buffer, Zeilen, grep, Verlauf) und
**embark** mit **embark-consult** (Aktionen auf einem Eintrag, Export in
einen Buffer). Alle setzen auf `completing-read` auf: Jeder Befehl, der
eine Auswahl fragt — auch magit, projectile und die CIDER-Helfer —,
bekommt dieselbe Oberfläche ohne eigenen Klebstoff. Verworfen:
ivy behalten (eigene Welt, siehe Abschnitt 1); nur eingebautes
`fido-vertical-mode` (keine Vorschau, kein Gegenstück zu `swiper`).

**Tasten bleiben, wo sie sind.** Was sich dahinter ändert:

| Taste | heute | künftig | Unterschied für dich |
|---|---|---|---|
| (alle Auswahlen) | `ivy-mode` | `vertico-mode` + orderless + marginalia | gleiche Bedienung; 15 Zeilen, Umlauf am Ende wie bisher |
| `M-x`, `C-h f`, `C-h v` … | von `counsel-mode` umgelenkt | die eingebauten Befehle in vertico | Tastenbelegung und Doku-Zeile stehen per marginalia daneben |
| `C-o` in einer Auswahl | `ivy-occur` | `embark-export` | dasselbe: Liste in einen Buffer |
| `C-s`, `C-r` | `swiper` | `consult-line` | mit Vorschau beim Blättern |
| `C-r` in der Suche | `swiper-query-replace` | — | **entfällt:** stattdessen `C-o` (Export nach occur), dort `e` zum Bearbeiten |
| `C-S-s` | `counsel-git-grep` (Region als Vorgabe) | `consult-git-grep` (Region als Vorgabe) | mit Vorschau |
| `C-S-r` | `counsel-git-grep-query-replace` | `consult-git-grep`, `C-o`, dann bearbeiten (Paket **wgrep**) | Ersetzen über mehrere Dateien in einem bearbeitbaren grep-Buffer statt per Abfrage |
| `C-S-y` | `counsel-yank-pop` | `consult-yank-pop` | mit Vorschau |
| `C-x b` | `counsel-switch-buffer` | `consult-buffer` | zeigt auch zuletzt geöffnete Dateien (wie `ivy-use-virtual-buffers`) |
| `C-x B` | `counsel-projectile-switch-to-buffer` | `consult-project-buffer` | Buffer und zuletzt benutzte Dateien des Projekts |
| `C-x f` | `counsel-find-file` | `find-file` | — |
| `C-x F` | `counsel-projectile-find-file` | `projectile-find-file` | — |
| `C-x C-f` | `counsel-recentf` | `consult-recent-file` | mit Vorschau |
| `C-x D` | `counsel-projectile-find-dir` | `projectile-find-dir` | — |
| `C-x x f` | `counsel-projectile-switch-project` | `projectile-switch-project` | — |
| `C-x x F` | `counsel-projectile` (Buffer und Dateien in einer Liste) | `consult-project-buffer` | wie `C-x B` |
| `M-P` in eshell | `counsel-esh-history` | `consult-history` | — |

**Nebenbei:** `delete-selection-mode` stand in counsels `:config` und
zieht nach `init-editing`; `magit` und `projectile` verlieren ihre
ivy-Einstellungen (beide nehmen dann einfach `completing-read`);
`etc/mc-list.el` nennt `counsel-M-x` und `counsel-yank-pop`, die durch ihre
Nachfolger ersetzt werden.

**Entschieden:** vertico und Verwandte ja; Ersetzen über Export und
Bearbeiten im Buffer; embark ohne eigene Taste, nur `C-o`.

**Abweichung beim Umsetzen:** wgrep war freigegeben, wird aber nicht
gebraucht. Emacs 31 macht grep-Buffer selbst bearbeitbar
(`grep-edit-mode`: `e`, dann `C-c C-c`); geprüft an einem Buffer in der
Form, die embark-consult beim Export erzeugt. Die Änderungen landen in
den Buffern der Dateien und werden wie gewohnt gespeichert.

**Ergänzt, weil der Schnappschuss es zeigte:** counsel belegte im
Minibuffer `C-r` mit der Suche im Verlauf; das macht jetzt
`consult-history`. Dazu kamen `savehist-mode` (vertico sortiert nach dem
Verlauf, der jetzt Neustarts überlebt) und `recentf-mode` ab dem Start
(`consult-recent-file` schaltet es, anders als `counsel-recentf`, nicht
selbst ein).

#### ✅ 2.2 Tastatur-Infrastruktur (entschieden und umgesetzt 2026-10-28)

**Ersatz:** smartrep durch das eingebaute **`repeat-mode`**. Die vier
Wiederhol-Präfixe sind `defvar-keymap`s mit `:repeat`:

| Präfix | Map | Wiederholbare Tasten |
|---|---|---|
| `M-+ f` | `jtk-zoom-map` | `# + - 1 2 3` (Schriftgröße) |
| `M-+ w` | `jtk-frame-map` | `#` (Frame maximieren) |
| `M-m` | `jtk-highlight-symbol-map` | `n p r` (Symbol vor, zurück, ersetzen) |
| `C-a` in HTML | `jtk-html-attribute-map` | `C-<left>`, `C-<right>`, `C-M-<left>`, `C-M-<right>`, `C-(`, `C-M-(`, `C-k`, `M-SPC` (Attribute) |

Mit `repeat-mode` gelten auch die Wiederhol-Maps, die Emacs mitbringt
(`C-x o o`, `C-x u u`, `M-g n n` …). `repeat-check-key` steht auf dem
Standard `t`: Eine Map greift nur, wenn die letzte Taste des Aufrufs in
ihr steht — `M-x highlight-symbol-next` startet also keine Folge.

**Entschieden und umgesetzt:**

| Nr. | Was | Ergebnis |
|---|---|---|
| A | Wiederholtasten | `repeat-mode` statt smartrep, mit Emacs' eigenen Maps; smartrep aus der Lockdatei |
| B | `:bind*` | `:bind` als Regel. Nur `C-#` (Org-Tabellen) und `C-:` (clojure-mode) bleiben in der Override-Map |
| C | Fehler B1, B2 | Org legt `C--` in `org-mode-map`; `jtk-narrow-dwim` verengt auf die Region |
| D | `("C-v" . nil)` | gestrichen, wirkte nie |
| E | Tastenhilfe | `C-h` nach einem Präfix ruft `embark-prefix-help-command` |
| F | Verlaufssuche im Minibuffer | `M-P` (wie eshell und CIDER-REPL); `C-r` tut dort nichts (`ignore`), statt auf das globale `consult-line` durchzufallen |
| G | Präfixe | benannte Präfix-Map je Modul, Tabelle in der README |
| H | Kleinkram | `C-m`/`RET`-Trennung nach `init-keys`; macOS-Modifier ohne `when` |

`diminish` bleibt bis 2.11.

**Was der Vergleich der wirksamen Tasten zeigte:** Verglichen wurde je
Buffer-Typ (Grundmodus, Elisp, Org, Clojure, HTML mit
`web-mode-edit-element`, Logview, Minibuffer, vertico), was
`key-binding` für jede belegte Taste liefert, vorher gegen nachher. Außer
den Präfixen, die jetzt einen Namen statt einer namenlosen Keymap
liefern, änderte sich nur:

| Taste | Buffer | vorher | nachher |
|---|---|---|---|
| `C--` | alle außer Org | `org-narrow-to-subtree` (B1) | `jtk-narrow-dwim` |
| `C-- s`, `C-- t`, `C-+` | Logview | von der Override-Map verdeckt | logviews eigene Befehle |
| `C-r` | Minibuffer | `consult-history` | nichts (`ignore`) |
| `M-P` | Minibuffer | — | `consult-history` |
| `M-'` | Minibuffer | `M-' c`/`C` aus der Override-Map | `undefined`, wie elscreen es dort setzt |

**Nachgezogen auf Wunsch (Vorschläge 1 und 4 aus dem Bericht zu 2.2):**

- **Sprungtasten für alle Sprachen gleich.** `M-j d` (Definition),
  `M-j r` (Verwendungen), `M-J` (zurück) und `C-h h` (Doku an der
  Stelle) sind global und gehen über xref und eldoc. Eine Sprache
  belegt eine Taste nur noch, wo sie Besseres hat: CIDER, elpy und
  tide für die Definition, CIDER und tide für die Doku; CIDERs `M-j r`
  bleibt `cider-apropos`. Gestrichen sind die Belegungen, die nur das
  Globale wiederholten, darunter B4; B5 ist korrigiert. Mit eglot (2.7)
  füllt dann der Language-Server dieselben Tasten.
- **xref-js2 hing global am Hook** und hätte nach dem ersten JS-Buffer
  `M-j d` in jedem Modus ohne eigenes Backend übernommen; jetzt nur in
  js2-mode-Buffern.
- **avy statt ace-jump-mode, expreg statt expand-region**, aus 2.5
  vorgezogen, gleiche Tasten. Die beiden HTML-Befehle, die
  expand-region-Funktionen riefen, markieren selbst; verglichen in einem
  web-mode-Buffer: gleiche Regionen, und ein Wert in einfachen
  Anführungszeichen wird jetzt markiert, wo expand-region nichts tat.

**Nebenbei aufgefallen:** Die elscreen-Tasten unter `M-'` außer `c`
und `C` wirkten erst, nachdem elscreen geladen war; davor kannte `M-'`
nur die beiden Override-Tasten. Jetzt lädt `M-'` elscreen beim ersten
Druck (`:bind-keymap`), und alle Tasten wirken sofort.

#### ✅ 2.3 Projekte (entschieden und umgesetzt 2026-10-28)

**Ersatz:** projectile durch das eingebaute **project.el**. consult,
xref, magit und ab 2.7 eglot fragen ohnehin project.el; projectile-mode
hängte sich bisher selbst dort ein (`project-find-functions`), sodass
alle über projectile liefen. Verworfen: projectile behalten — dann gäbe
es ab 2.7 zwei Projektbegriffe.

| Taste | vorher | nachher |
|---|---|---|
| `C-x F` | `projectile-find-file` | `project-find-file` |
| `C-x d` / `C-x D` | `projectile-dired` / `projectile-find-dir` | `project-dired` / `project-find-dir` |
| `C-x K` | `projectile-kill-buffers` | `project-kill-buffers` |
| `C-x x f` | `projectile-switch-project` (gleich die Dateiauswahl) | `project-switch-project`: RET öffnet die Dateiauswahl, `M-x` bietet die Projektbefehle an (2.3a) |
| `C-x C-S-F` | `projectile-recentf` | `consult-project-buffer` (wie `C-x B`; die Liste enthält die zuletzt benutzten Dateien des Projekts) |
| `M-! s s` | `projectile-run-eshell` | `project-eshell` |
| `M-' c` | `projectile-elscreen-create` | `jtk-elscreen-create-for-project` (umbenannt) |
| `M-x` | `projectile-httpd/start`, `…/stop` | `jtk-httpd-start-project`, `jtk-httpd-stop-project` (umbenannt) |

Was nach dem Projektwechsel geschieht und wo die Projektbefehle liegen,
regelt 2.3a. Ein Zwischenstand dieses PRs bot nach jedem Wechsel eine
Liste an; 2.3a hat ihn abgelöst.

**Umgesetzt:** Wurzel und Name des Projekts kommen aus `lisp/jtk-project.el`
(`jtk-project-root`, `jtk-project-name`) — für Fenstertitel,
eshell-Prompt, elscreen, httpd, CIDER-Helfer und HTML-Vorschau. Die
ignorierten Ordner stehen in `project-vc-ignores`; `.projectile` bleibt
eine Projektwurzel. Das IDE-Layout kennt den eshell-Buffernamen von
project.el. consults projectile-Adapter und treemacs-projectile fallen
weg.

**Geprüft** in einem Test-Repository: Wurzel absolut, Name, Fenstertitel
und eshell-Prompt wie zuvor; `node_modules/` und `dist/` fehlen in der
Dateiliste, ein Unterordner mit `.projectile` ist ein eigenes Projekt;
`project-eshell` heißt `*repo-eshell*` und landet im IDE-Fenster.
`project-current` kostet 0,015 ms je Aufruf (Emacs 31.1, 1000 Aufrufe),
der Fenstertitel braucht also keinen Zwischenspeicher.

**Unterschied, der bleibt:** Ein Ordner **ohne git** mit `project.clj`,
`deps.edn` oder `package.json` war für projectile ein Projekt, für
project.el ist er keins. Abhilfe bei Bedarf: diese Dateien in
`project-vc-extra-root-markers` aufnehmen — dann wird allerdings auch
jedes Unterprojekt in einem git-Repository zu einem eigenen Projekt.

**Nebenbei:** Das Dashboard holte seine Projektliste schon immer aus
project.el (`dashboard-projects-backend` ist `project-el`), nicht aus
projectile; die Liste füllt sich jetzt mit den benutzten Projekten.

#### ✅ 2.3a Standard, Ausnahme, Suche (entschieden und umgesetzt 2026-10-29)

Anlass: Das Projektmenü aus 2.3 (`jtk-project-act`, eine Liste nach jedem
Projektwechsel) funktioniert, kostet aber im Normalfall einen Schritt, und
Kürzel fehlen. Daraus ist eine allgemeinere Frage geworden: wie Auswahl,
Menü und Befehlssuche zusammenpassen, ohne viele Mechanismen.

**Anforderungen**

1. Projektwechsel: Im Normalfall eine Datei im Projekt öffnen; als
   Ausnahme dort eshell, Magit oder anderes.
2. Die Ausnahmen erst auf Nachfrage, dann mit Kürzeln.
3. Befehle je Projektart (CIDER bei Clojure, npm bei JavaScript), die
   meist eine Datei dieser Art voraussetzen.
4. Statt ein Menü abzusuchen: unscharfe Suche über die Befehle, die
   Kürzel daneben, damit man sie lernt.
5. Wenig verschiedene Mechanismen. Kein which-key; `C-h` nach einem
   Präfix ist die gewollte Hilfe. Lese-Menüs mit Schaltern (transient)
   nur in Werkzeugen, die sie mitbringen, wie magit.

**Einordnung: vier Arten, drei Mechanismen**

| Art der Auswahl | Beispiel | Mechanismus | Kürzel sichtbar über |
|---|---|---|---|
| Dynamische Daten | Dateien, Buffer, Projekte | vertico-Liste; RET tut das Übliche | — |
| Ausnahme zu einem Eintrag | Projekt → eshell, Magit; Datei → umbenennen; Buffer → schließen | embark auf dem Eintrag; die Aktionen sind eine Keymap | `C-h` in embark |
| Tastenfamilie | `M-c`, `M-v`, `C-c M-j` | Präfix-Map | `C-h` nach dem Präfix |
| Befehl suchen, Kürzel lernen | „wie startet hier die REPL?“ | `M-X`: Befehle, die zum Buffer passen | marginalia daneben |

Menüs sind damit immer Keymaps, Listen immer vertico, und die Hilfe ist
überall dieselbe: `C-h` öffnet eine durchsuchbare Liste mit Kürzel,
Befehl und Beschreibung.

**Vorschlag**

*A – Projektwechsel: Standard mit RET, Ausnahmen mit embark.*

- `C-x x f` (und `C-x p p`): Projektliste; RET öffnet die Dateiauswahl im
  Projekt, wie früher bei projectile (`project-switch-commands` auf
  `project-find-file`).
- Eine embark-Taste auf dem markierten Projekt (`M-x`, x wie execute;
  zuerst `M-o`) bietet die Ausnahmen an — **mit denselben Tasten wie
  die Projektbefehle auf `C-x x p`**: `C-x x p e` ist eshell im
  aktuellen Projekt, `M-x e` in der Liste eshell im markierten; einmal
  gelernt, an beiden Stellen gültig.
- `C-x x p` ist `jtk-project-map`: Emacs' `project-prefix-map` (`C-x p`)
  als Elternmap, darüber die eigenen Werkzeuge: `b`
  `consult-project-buffer`, `g` `consult-git-grep`, `v` und `m` Magit.
  `C-x p` selbst bleibt Emacs' Vorgabe.
- Projektarten: Ein Modul legt eine Keymap für seine Projektart an und
  meldet sie mit Markerdateien an (`project.clj`, `deps.edn` …).
  embark nimmt sie unter `j` in die Aktionen auf, nur bei Projekten
  dieser Art. Neben jedem Projekt in der Liste steht seine Art.
- `jtk-project-act` und `jtk-project-actions` aus 2.3 fallen wieder weg;
  die Daten stecken dann in Keymaps.

*B – Projektart-Befehle im Buffer: dieselbe Keymap unter einem Präfix.*

- Die Keymap der Projektart liegt in den Buffern dieser Art unter einem
  für alle Sprachen gleichen Präfix, Vorschlag `C-c M-j` — dort, wo
  CIDER heute schon seine Startfamilie hat (`J j S s B b`). `M-x j J`
  in der Projektliste ist dann `C-c M-j J` im Buffer.
- Weitere Arten in 2.8: npm (`package.json`), PlatformIO
  (`platformio.ini`), Python.

*C – Befehle suchen, Kürzel lernen.*

- `M-X` (eingebaut, schon belegt) zeigt die Befehle, die zum Buffer
  passen; marginalia schreibt Kürzel und Beschreibung daneben. Kein Code.
- Wahlweise `consult-mode-command`: alle Befehle der aktiven Modi, auch
  die ohne Kürzel, gruppiert nach Haupt- und Nebenmodus.
- Wahlweise `embark-bindings` auf `C-h b`: alle belegten Tasten des
  Buffers als durchsuchbare Liste statt als Hilfe-Buffer.

**Was der Prototyp zeigte** (Batch, Emacs 31.1, Wegwerfcode; die
embark-Taste war damals noch `M-o`):

| Eingabe in der Projektliste | Ergebnis |
|---|---|
| Clojure-Projekt, RET | `project-find-file` im Clojure-Projekt |
| Clojure-Projekt, `M-o e` | `*clj-eshell*` im Clojure-Projekt |
| anderes Projekt, `M-o m` | Magit im anderen Projekt |
| Clojure-Projekt, `M-o j` | jack-in im Clojure-Projekt |
| Projekt ohne `project.clj`, `M-o j` | keine Aktion: `j` gibt es dort nicht |

Technisch trägt das so (alles gegen den Quelltext geprüft):

- Die Kandidaten der Projektliste haben die Kategorie `project-file`;
  embark behandelt sie heute als Dateien. Über
  `marginalia-command-categories` bekommen sie eine eigene Kategorie.
- Ein embark-Transformer bestimmt die Projektart.
- `embark-keymap-alist` setzt die Aktionen aus mehreren Keymaps
  zusammen.
- Ein `:always`-Hook in `embark-around-action-hooks` lässt die Aktion
  im markierten Projekt laufen (`project-current-directory-override`,
  `default-directory`). embark selbst macht es mit `embark--cd` für
  shell und eshell genauso.
- **Mehrere Arten zugleich** (Clojure mit `package.json`) braucht einen
  kleinen Kniff, weil der Transformer nur einen Typ liefert. Lösung:
  den Typ aus den Arten zusammensetzen und seine Keymaps beim ersten
  Mal eintragen.

**Gegenvorschläge**

| Variante | Wie | Dafür | Dagegen |
|---|---|---|---|
| Liste nach jedem Wechsel (Stand 2.3) | wie jetzt, Kürzel in der Anzeige ergänzen | nichts Neues | der Normalfall kostet immer einen Schritt |
| Zwei Befehle, ohne embark | `C-x x f` Projekt + Datei; eine zweite Taste Projekt + Aktionsliste | am einfachsten, keine embark-Taste | man muss vor der Projektwahl wissen, dass man die Ausnahme will; die Aktionsliste ist ein eigenes Datenformat neben den Keymaps |
| embark, Projektarten nur über eine Liste | statische Aktions-Keymap; `j` öffnet eine Suchliste der Befehle dieser Art | kein Transformer-Kniff | eine Stufe mehr; im Buffer anders als in der Liste |
| transient-Projektmenü | magit-artig | Gruppen, Überschriften | Lese-Menü ohne Suche; bei einem Menü ohne Schalter kein Gewinn (verworfen) |
| which-key für alle Präfixe | Anzeige nach Verzögerung | ein Mechanismus für die Anzeige | nicht gewollt (verworfen) |
| project.els eigenes Menü | `project-switch-commands` als Liste | eingebaut | einzeilig im Echo-Bereich, ohne Suche (verworfen) |

**Entschieden (2026-10-29)**

| Nr. | Frage | Entscheidung |
|---|---|---|
| 1 | Weg A oder „zwei Befehle“ | Weg A mit embark |
| 2 | Taste für `embark-act` | zuerst `M-o`, dann `M-x` im Minibuffer (x wie execute; `M-x` wird sonst nur global gebraucht); im Buffer offen |
| 3 | Anzeige der Aktionen | nur auf `C-h` |
| 4 | `C-x p` umstellen | nein: eigene Map auf `C-x x p`, wie die übrigen Projekttasten unter `C-x x`; dort auch die Projektart-Befehle (`j`) |
| 5 | Präfix im Buffer | `C-c M-j` in allen Sprachen mit Projektart-Befehlen |
| 6 | Befehlssuche | `M-X` wie eingebaut, dazu `embark-bindings` auf `C-h b`; kein `consult-mode-command` |
| 7 | Wohin | in PR #4 |

**Umgesetzt, mit einer Abweichung vom Plan:** `j` ist kein eigener
embark-Typ je Projektart, sondern ein Befehl
(`jtk-project-run-kind-command`), der die Tasten der Projektart erst
liest, wenn das Projekt schon feststeht. Damit gibt es einen Weg für
die Liste und für `C-x x p`, und mehrere Arten zugleich brauchen keinen
Kniff: Ihre Keymaps werden zusammengesetzt. `C-h` nach `j` zeigt sie als
durchsuchbare Liste.

| Projektart | Marker | Tasten (unter `j` und `C-c M-j`) |
|---|---|---|
| Clojure | `project.clj`, `deps.edn`, `shadow-cljs.edn`, `bb.edn` | `jtk-clojure-project-map`: `J` jack-in, `j` connect, `S`/`s` ClojureScript, `B`/`b` beides — wie bisher unter `C-c M-j` |
| npm | `package.json` | npm-modes eigene Map (`i` install, `r` run, `s` install --save, …), dieselbe wie unter npm-modes `C-c n` |
| PlatformIO | `platformio.ini` | platformio-modes eigene Map (`b` build, `u` upload, `m` monitor, …), dieselbe wie unter `C-c i` |

- Bei gleicher Taste gewinnt die zuerst angemeldete Art (Clojure vor npm
  vor PlatformIO). In einem ClojureScript-Projekt mit `package.json` ist
  `j s` also CIDERs connect, nicht npms install --save.
- Python und TypeScript bekommen ihr `C-c M-j` in 2.8; in TypeScript
  belegt tide die Taste heute mit `tide-restart-server`.
- Nebenbei behoben: `cider-jack-in-dwim` (`J`) las die Profile immer aus
  `project.clj` und brach in Projekten ohne diese Datei ab; jetzt startet
  es dort das übliche jack-in.

**Geprüft** (Batch, Emacs 31.1, Tastenfolgen über
`execute-kbd-macro`; die Zielbefehle protokollierten nur, wo sie
liefen; alle Zeilen mit `M-x`):

| Eingabe | lief in |
|---|---|
| `C-x x f` Clojure-Projekt RET | `project-find-file` im Clojure-Projekt |
| `C-x x f` Clojure-Projekt `M-x e` | `*clj-eshell*` |
| `C-x x f` Clojure-Projekt `M-x v` / `M-x g` (aus einem anderen Projekt heraus) | Magit / `consult-git-grep` im Clojure-Projekt |
| `C-x x f` Clojure-Projekt `M-x j J` | `cider-jack-in-dwim` im Clojure-Projekt |
| `C-x x f` npm-Projekt `M-x j i` | `npm-mode-npm-install` im npm-Projekt |
| `C-x x f` ClojureScript + npm `M-x j s` / `M-x j i` | `cider-connect-cljs` / `npm-mode-npm-install` |
| `C-x x f` PlatformIO-Projekt `M-x j b` | `platformio-build` |
| `C-x x f` Projekt ohne Art `M-x j` | Meldung „No commands for this kind of project“ |
| `C-x x f` Clojure-Projekt `M-x j C-h` | die durchsuchbare Liste (`embark-bindings-in-keymap`) |
| `C-x x f` Clojure-Projekt `M-x C-h @ e` | eshell: `@` und Taste wirken auch in der Liste |
| in einer `.clj`-Datei `C-x x p j J`, `C-c M-j J`, `C-x x p g` | jack-in bzw. grep im Clojure-Projekt |
| in einer `.clj`-Datei `C-h b @ C-c M-j J`, `C-x x p j C-h @ J` | jack-in im Clojure-Projekt |

Neben jedem Projekt in der Liste stehen seine Arten („Clojure, npm“).

**Befehlssuche (C), entschieden für `M-X` und `C-h b`:**

| Weg | Was er zeigt | Dafür | Dagegen |
|---|---|---|---|
| `M-X` (eingebaut, belegt) | Befehle, die an einen Modus des Buffers gebunden sind oder in einer seiner Keymaps liegen | kein Code; Kürzel und Beschreibung über marginalia | was ein Paket weder bindet noch einem Modus zuordnet, fehlt; Keymaps, die überall aktiv sind (smartparens), füllen die Liste |
| `consult-mode-command` | alle Befehle aus den Dateien der aktiven Modi, auch ohne Kürzel, gruppiert nach Haupt- und Nebenmodus | vollständig je Paket (alle `cider-…`); eingrenzbar | braucht eine Taste; die Zuordnung über Dateien ist eine Heuristik; Befehle globaler Nebenmodi nur nach Eingrenzen |
| `embark-bindings` auf `C-h b` | alles, was im Buffer eine Taste hat | genau das Werkzeug zum Kürzel-Lernen; ersetzt den langen Hilfe-Buffer | Befehle ohne Taste fehlen |

**Kürzel direkt in Listen:** In jeder Liste, die `C-h` öffnet
(Aktionen nach `M-x`, Tasten nach einem Präfix, `C-h b`), führt `@` und
dann die Taste den Befehl direkt aus. Ohne `@` filtern Buchstaben die
Liste; beides auf denselben Tasten geht nicht.

**Exportierte Listen:** Was `C-o` in einen embark-Buffer exportiert
(etwa die Projektliste; Dateien, Zeilen und grep-Treffer gehen nach
dired, occur und grep), nimmt die Aktionstasten direkt auf dem Eintrag
unter dem Cursor an, wie nach `M-x` im Minibuffer (embarks
Direktmodus, immer an; `M-a` schaltet ihn ab). Geprüft im Batch auf der
exportierten Projektliste, aus einem anderen Projekt heraus: `e`
eshell, `v` Magit, `j J` jack-in, `j i` npm install, jeweils im
Projekt des Eintrags; `C-h` listet die Aktionen.

**Gefunden beim Umbau, älter als 2.3:** CIDER legt `cider-jack-in-clj`
in `clojure-mode-map` zweimal auf `C-c M-j`: aus seinen Autoloads, wenn
clojure-mode lädt, und noch einmal, wenn cider.el lädt. Die Familie
`J j S s B b` stand in CIDERs `:bind` und verlor gegen das zweite Mal.
Auf master war `C-c M-j` deshalb in jedem Clojure-Buffer CIDERs
normales jack-in, die Familie war nie erreichbar — geprüft im Batch mit
einer Spur aller `define-key` auf diese Taste. Jetzt wird sie nach
beiden Malen gesetzt. Der Schnappschuss konnte das nicht zeigen: Er
lädt alle Pakete auf einmal und sieht nur den Endzustand.

**Reihenfolge**

1. ✅ A und B für Clojure, npm und PlatformIO.
2. ✅ C: `embark-bindings` auf `C-h b`.
3. B für Python und TypeScript im jeweiligen Review in 2.8.

#### ✅ 2.4 Fenster und Arbeitsbereiche (entschieden und umgesetzt 2026-10-29)

| Vorher | Nachher | Warum |
|---|---|---|
| elscreen (`M-'`) | `tab-bar-mode`; `M-'` ist `jtk-tab-map` mit Emacs' `C-x t` als Elternmap | elscreen hat seit 2018 keinen Commit. |
| winner, `C-M-#` über `winner-undo` | `tab-bar-history-mode` auf denselben Tasten (`C-c ←`/`→`); `C-M-#` (`jtk-window-toggle-single`) merkt sich die verdeckten Fenster selbst | winner führt einen Verlauf je Frame und brächte nach einem Tab-Wechsel die Fenster des anderen Tabs zurück. |
| buffer-move (`C-M-'` + Pfeil) | `windmove-swap-states-*` auf denselben Tasten | Eingebaut, gleiches Verhalten: Der Cursor wandert mit dem Buffer. `buffer-move-stay-after-swap` war gesetzt, die installierte Fassung liest es aber nicht. |
| fullframe für magit | eigene `magit-display-buffer-function` (`jtk-vc-display-buffer`), `q` über `magit-restore-window-configuration` | Ein Paket weniger; das `:requires fullframe` an magit fällt weg. |
| `jtk-ide` (172 Zeilen) | eingebaute Seitenfenster in `display-buffer-alist`; `jtk-window-open-side-windows` statt `jtk-ide-setup` | Dieselbe Aufteilung; neu: `C-x w s` blendet alle Seitenfenster aus und ein. |
| `jtk-window-mirror` | entfernt | Nicht mehr benutzt. |
| ediff über Advice auf drei Befehle | Tab je Sitzung über `ediff-before-setup-hook` und `ediff-quit-hook` | Siehe unten. |
| ztree mit `:demand t` | lädt bei `ztree-diff` | `:demand` widersprach `:commands` (U3). |
| ace-window | bleibt | Gepflegt, kein Ersatz nötig. |

**Tasten unter `M-'`:** `c` neuer Tab, nach dem Projekt benannt; `C`
Tab kopieren; `k` schließen, `K` schließen samt den Buffern seiner
Fenster; `n`/`p` wechseln (wiederholbar, auch `o`/`O`), `N` zuletzt
benutzter Tab; `t` umbenennen; `f` per Auswahl. Dazu alles aus
`C-x t`, etwa `u` (geschlossenen Tab wiederholen) und `p` (Projekt in
neuem Tab). Die Leiste bleibt ausgeblendet (nach der Sichtung so
entschieden); die Namen zeigt `M-' f`.

**Tab-Namen:** Ein Tab aus `c` behält den Namen seines Projekts, auch
wenn darin Fenster anderer Projekte offen sind. Ein Tab ohne Namen
(`C`, `C-x t 2`, ediff) zeigt den Buffer des ausgewählten Fensters und
wechselt mit ihm.

**Gefunden beim Umbau, älter als 2.4:**
- Die Advice auf `ediff-quit` schloss den Screen auch, wenn man „Quit
  this Ediff session?“ mit `n` beantwortete. `ediff-quit-hook` läuft nur
  beim wirklichen Ende. Neu: Auch `magit-ediff` und `vc-ediff` bekommen
  einen Tab.
- `C-M-#` über einen Verlauf hätte mit `tab-bar-history` jedes zweite
  Mal zu weit zurückgesprungen: Der Verlauf überspringt denselben Befehl
  mehrmals hintereinander.

**Geprüft im Batch:** Tasten und Wiederholung unter `M-'`; `K` tötet
die Buffer, verweigert den letzten Tab; ediff öffnet einen Tab, `n`
lässt ihn stehen, `y` schließt ihn. `C-M-#` viermal hintereinander
wechselt zwischen einem und drei Fenstern, auch über einen Tab-Wechsel
hinweg. magit-status und beide Logs füllen den Frame, `q` bringt zwei
Fenster zurück, ein Diff aus dem Status erscheint daneben. Help und
Flycheck landen rechts (Slot 0 und 1), eshell und compilation unten;
`C-x 1` lässt sie stehen, `C-x o` überspringt sie, `C-x w s` blendet sie
aus und ein. Schnappschuss-Diff: nur die erwarteten Tasten, Hooks und
Optionen.

**Gesichtet in der GUI:** Die Größen der Seitenfenster (30 % der Höhe
bzw. Breite; vorher 300 bzw. 500 Pixel) passen. Die Tab-Leiste war
eingeblendet und ist wieder aus. Das „IDE“-Segment der Modeline
erscheint in den Seitenfenstern.

#### ✅ 2.5 Editieren (entschieden und umgesetzt 2026-10-29)

| Vorher | Nachher | Warum |
|---|---|---|
| undo-tree (`C-/`, `C-?`, `M-_`, `C-x u`) | eingebautes Undo, `undo-redo` auf `C-?` und `M-_`, vundo auf `C-x u` | undo-tree hat seit 2021 keinen Commit; Wiederholen kann Emacs seit 28.1. vundo: letzter Commit 2026-08. |
| aggressive-indent über `prog-mode-hook` | global ab dem Start | Der Hook rief den globalen Modus auf (U3): aus bis zum ersten Programmier-Buffer, danach überall. |
| highlight-symbol | symbol-overlay auf denselben Tasten (`C-m`, `M-m n/p/r`, Hervorheben nach 1,5 s) | highlight-symbol hat seit 2016 keinen Commit; symbol-overlay: 2026-07. |
| smartparens, Sprachregeln einzeln von Hand | `smartparens-config` lädt sie je Modus | Siehe unten. |
| `delete-trailing-whitespace` vor jedem Speichern | nur in `prog-mode` | In Markdown sind zwei Leerzeichen am Zeilenende ein Umbruch. |
| `cider-eval-dwim` mit `paredit-backward-up` | `backward-up-list` (eingebaut) | paredit kam nur als Abhängigkeit von clj-refactor mit. |
| multiple-cursors, kmacro, narrow, delete-selection | bleiben | multiple-cursors gepflegt (2026-10), der Rest eingebaut bzw. eigen. |

**Gefunden beim Umbau, älter als 2.5:**
- In Lisp wurde `'` zu `''` und `` ` `` zu ``` `` ``` gepaart, weil die
  Sprachregeln von smartparens fehlten. `smartparens-config` lädt sie
  jetzt; in JS und Python bleiben beide gepaart.
- `M-"` (Einfassen in doppelte Anführungszeichen) brach mit einem Fehler
  ab und hinterließ `(foo`: `sp-rewrap-sexp` nimmt ein Paar, keinen
  String. Jetzt über `sp-wrap-with-pair`.
- Nach `undo-redo` hätte aggressive-indent eingerückt und damit eine
  neue Änderung erzeugt; seine Schutzliste kannte nur undo-trees Befehle.

**Umbenannt:** Die eigenen Befehle standen im Namensraum von
smartparens: `sp-forward-transpose-sexp`, `sp-backward-transpose-sexp`,
`sp-wrap-doublequote` heißen jetzt `jtk-structural-editing-…`, auch in
`etc/mc-list.el`.

**Nebenwirkung von `smartparens-config`:** In Clojure gehören Präfixe
wie `#`, `'` und `@` jetzt zum Ausdruck, Sprünge und Slurp nehmen sie
mit (`sp-sexp-prefix`).

**Geprüft im Batch:** `C-/ C-/` und `C-?` in einem Elisp-Buffer, `C-x u`
öffnet vundo; aggressive-indent ist gleich nach dem Start in Elisp und
CSS an, in Python, Markdown, conf und fundamental aus; `M-m n` springt
zum nächsten Vorkommen, `C-m` markiert, ein danach getipptes `n` wird
eingefügt; Paarung von `' ` ( "` in Elisp, Clojure, JS und Python;
Vertauschen mit `C-M-<up>`/`<down>` und `M-"`; Leerzeichen am
Zeilenende fallen beim Speichern in `.el` weg, in `.md` und `.txt`
nicht; `cider-eval-dwim` wertet in vier Fällen (in `comment`, in einem
String, ohne `comment`, `deftest`) dieselbe Form aus wie mit paredit.
Schnappschuss-Diff: nur die erwarteten Tasten, Hooks und Optionen.

**Gesichtet in der GUI:** `M-_` fehlte als Wiederholen und ist wieder
da. Die Farben von symbol-overlay wirken schwächer als früher; sie
bleiben vorerst, wie das Theme sie vorgibt. Offen: die vundo-Ansicht.

#### ✅ 2.6 Prüfen, Vervollständigen im Buffer, Snippets (entschieden und umgesetzt 2026-10-29)

| Vorher | Nachher | Warum |
|---|---|---|
| company in `prog-mode` und der CIDER-REPL, company-quickhelp | corfu überall (`global-corfu-mode`), Doku über `corfu-popupinfo`, Verlauf über `corfu-history` | corfu setzt auf `completion-at-point` und `completion-styles` auf, im Buffer gilt also dieselbe orderless-Suche wie im Minibuffer. Letzter Commit 2026-10. |
| — | cape: Dateinamen und Wörter der offenen Text- und Code-Buffer, wo der Modus nichts anbietet | Gewünscht: Begriffe des Buffers und zuletzt getippte. cape: 2026-09. |
| elpy (Python) | entfernt, mit highlight-indentation und pyvenv | Python wird nicht mehr benutzt. `.py` öffnet Emacs' eigenes `python-mode`. |
| yasnippet-snippets | entfernt | Nicht benutzt; die eigenen Vorlagen bleiben. |
| flycheck, flycheck-clj-kondo | bleiben bis 2.7 | Entschieden: flymake, aber zusammen mit eglot, damit keine Zwischenpakete entstehen. |
| yasnippet | bleibt | Gepflegt; eglot nutzt es für Vorlagen des Language-Servers. |

**Verhalten von corfu:**
- Das Popup erscheint von selbst nach 0,2 s, sobald drei Zeichen getippt sind (wie bei company).
- `TAB` vervollständigt, `RET` übernimmt, `C-g` bricht ab; die Doku erscheint nach 0,2 s.
- Schon einmal gewählte Einträge stehen oben und bleiben über savehist erhalten.
- Emacs 30 bietet in Text-Modi Wörter aus dem Rechtschreibwörterbuch an; das ist aus (`text-mode-ispell-word-completion`).

**Woher die Vorschläge kommen:**
- Zuerst fragt corfu die Vervollständigung des Modus: Elisp, CIDER mit verbundener REPL, eshell.
- Nur wo diese nichts liefert, antworten Dateinamen und dann Wörter aller offenen Text- und Code-Buffer, der aktuelle zuerst. Das gilt in Text, Org, Kommentaren und in Clojure ohne REPL.
- Im Code mischen sich die Wörter also nicht unter die Symbole des Modus. Ginge mit `cape-capf-super`, ist aber nicht eingebaut.

**company bleibt installiert,** als Abhängigkeit von esh-autosuggest, indium und tide, wird aber nirgends eingeschaltet. esh-autosuggest nutzt es in eshell nur für den Vorschlag aus dem Verlauf.

**Geprüft im Batch:**
- Vorschlagsquelle je Modus:
  - Text und Org: Wörter, auch aus einem anderen Text-Buffer;
  - Elisp: Symbole im Code, Wörter im Kommentar;
  - Clojure ohne REPL: Wörter;
  - Text mit Pfad: Dateinamen.
- corfu, popupinfo und history sind an, `corfu-history` steht in `savehist-additional-variables`.
- Die eigenen Vorlagen kommen an: 7 in Clojure, 7 in web-mode.
- Schnappschuss-Diff: weg sind die Tasten von elpy und python sowie die von ido und hideshow (elpy zog beide mit); dazu kommen die Tasten und Optionen von corfu und cape.
- corfu selbst schaltet sich im Batch nicht ein (`noninteractive`); das Popup zeigt erst die GUI.

**Gesichtet in der GUI:** Popup und Doku, Vorschläge aus Code,
Kommentar, Org und der CIDER-REPL, corfu in eshell neben dem
Verlaufsvorschlag von esh-autosuggest — alles in Ordnung.

#### ✅ 2.7 Sprach-Infrastruktur (entschieden und umgesetzt 2026-10-29)

| Thema | Entschieden | Warum |
|---|---|---|
| LSP-Client | **eglot** (eingebaut), Grundeinstellungen in `init-lsp` | Liefert an xref, eldoc, `completion-at-point` und flymake, also an die Tasten und Oberflächen, die alle Sprachen schon haben. Verworfen: lsp-mode (eigene Welt, viel Konfiguration). |
| Server | nur **clojure-lsp** (vorhanden, per brew), in jedem Clojure-Buffer neben CIDER | Gearbeitet wird fast nur in Clojure/ClojureScript. |
| Prüfen | **flymake** statt flycheck, überall in `prog-mode`; flycheck-clj-kondo entfällt | eglot meldet nur an flymake; clj-kondo kommt über clojure-lsp. |
| tree-sitter | eingebaut über `treesit-enabled-modes`; zunächst JSON, CSS, Shell, YAML, TOML, Dockerfile | Emacs 31 leitet die Modi um und installiert Grammatiken auf Nachfrage. Verworfen: treesit-auto (überflüssig). |

**eglot:**
- Ein Server endet mit seinem letzten Buffer; das Protokoll-Log ist aus.
- Tasten: `M-r R` umbenennen, `M-r A` Code-Aktionen, `M-r O` Importe ordnen, `M-r =` formatieren.
- Großbuchstaben, weil clj-refactor in Clojure fast alle Kleinbuchstaben nach `M-r` belegt.

**Nach der ersten Sichtung:**
- **Kein Hinweis auf Code-Aktionen** (`eglot-code-action-indications` leer). Das `↯` am Rand stand in fast jeder Zeile, weil clojure-lsp überall Aktionen anbietet; `M-r A` zeigt sie auf Nachfrage.
- **Referenzzahlen** zeigt `jtk-lsp-lens-mode` (`lisp/jtk-lsp-lens.el`) am Ende der Zeile jeder Definition, etwa `2 references`.
  - eglot fragt Code Lenses nicht ab. Das Paket `eglot-codelens` wurde verworfen: 3 Commits, alle im Dezember 2024; es fragt nach jeder Änderung synchron und holt jede Lens einzeln.
  - Der eigene Zusatz wartet nie: Er fragt 1 s nach der letzten Änderung und beim Speichern, verwirft verspätete Antworten und löst nur die sichtbaren Lenses auf.
  - **Gemessen** an 10 000 Zeilen mit 2 001 Definitionen: clojure-lsp antwortet nach 2,4 bis 13 s, Emacs arbeitet derweil weiter; die Overlays kosten 10 ms, eine Auflösung 2 ms.
  - Wird das in der Praxis langsam, kommt stattdessen die Zahl nur für das Symbol am Cursor in der Doku-Zeile.

**flymake:**
- `C-c ! n`/`p` springen zum nächsten bzw. vorigen Befund, wiederholbar; `C-c ! l` listet die Befunde im Buffer, `C-c ! L` im Projekt.
- Die Modeline zählt die Befunde über ein eigenes spaceline-Segment, weil spaceline nur flycheck kennt.
- **Vertrauenswürdige Dateien:** Elisp prüft flymake mit dem Byte-Compiler nur in Dateien, denen Emacs vertraut (`trusted-content`). Sonst läuft nur checkdoc, still: Im Batch stand das nur im `*Flymake log*`. Jetzt sind `early-init.el`, `init.el`, `modules/` und `lisp/` eingetragen, die Pakete unter `elpaca/` nicht.

**tree-sitter:** Ohne Grammatik öffnet ein tree-sitter-Modus ohne Hervorhebung. Emacs fragt deshalb bei der ersten Datei einer Art, ob er die Grammatik installieren soll; das braucht einen C-Compiler, auf dem Mac die Xcode-Command-Line-Tools. SCSS, Clojure und Markdown bleiben bei ihren Modi: Für SCSS und Clojure bringt Emacs keinen tree-sitter-Modus mit, für Markdown ist markdown-mode eingerichtet.

**Geprüft im Batch:**
- **clojure-lsp 2026.10.15** an einem kleinen `deps.edn`-Projekt:
  - Befunde von clj-kondo (Namespace ungenutzt, Binding ungenutzt, unbekanntes Symbol) und von clojure-lsp selbst (öffentliche Var ungenutzt);
  - `M-j d` findet die Definition;
  - Vervollständigen bietet die Funktionen des Projekts an.
  - `eglot-ensure` startet den Server erst nach dem nächsten Befehl, im Batch also erst nach `post-command-hook`.
- **flymake in Elisp:** checkdoc überall, Byte-Compiler-Befunde in der eigenen Konfiguration; `C-c ! n` und die Wiederholung funktionieren.
- **tree-sitter:** Die sechs Dateiarten öffnen im tree-sitter-Modus; SCSS, Clojure und Markdown bleiben bei ihren Modi.
- **Schnappschuss-Diff:** nur eglot, flymake, die Umleitungen und die Hooks.

**re-frame:** clojure-lsp kennt re-frame ohne Zusatz. `M-j d` auf
`::subs/name` in einem `subscribe` oder `dispatch` springt zum `reg-sub`
bzw. `reg-event-*`, `M-j r` findet alle Verwendungen, und an jeder
Registrierung steht die Zahl ihrer Verwendungen als Code Lens. Geprüft im
Batch an einem kleinen Projekt ohne re-frame im Classpath; das klappt
erst, wenn clojure-lsp das Projekt eingelesen hat — vorher springt
`M-j d` auf das Keyword selbst.

**Für 2.8 entschieden:** Außer Clojure/ClojureScript, SCSS, etwas CSS, HTML und JS, JSON, Jenkinsfile, Shell und Markdown wird nichts gebraucht; der Rest kann weg. Neu gewünscht: ein ordentliches Setup für XML und XSLT. Wichtig ist die Leistung in großen Dateien.

**Offen für die Sichtung in der GUI:** clojure-lsp im echten Projekt neben CIDER (Vervollständigen, `M-j d`, Befunde in der Modeline); die Nachfrage nach der Grammatik beim ersten JSON- oder CSS-File.

#### ✅ 2.8 Sprachen (entschieden und umgesetzt 2026-10-30)

**Umfang (entschieden 2026-10-29):**
- **Bleibt:** Clojure/ClojureScript, SCSS, etwas CSS, HTML und JS, JSON, Jenkinsfile, Shell, Markdown.
- **Neu:** XML/XSLT.
- **Weg:** der Rest.
- **Wichtig:** Leistung in großen Dateien.

**Gemessen** (Batch, Emacs 31.1, Cloud, volle Konfiguration; Dateien erzeugt):

| Datei | Modus | Öffnen (ms) | Ein Bildschirm einfärben (60 Zeilen, ms) | Ein Tastendruck (ms) | Einrücken einer Form durch aggressive-indent (ms) |
|---|---|---:|---:|---:|---:|
| Clojure, 7 700 Zeilen, mit linum | clojure-mode | 56 | 72 | 876 | 0,7 |
| Clojure, 7 700 Zeilen | clojure-mode | 43 | 45 | 3,5 | 0,7 |
| Clojure, 7 700 Zeilen | clojure-ts-mode | 1 924 | 13 | 2,9 | 174 |
| JSON, 5,8 MB | js-json-mode | über 300 000 (abgebrochen) | — | — | — |
| JSON, 5,8 MB | json-ts-mode | 41 | 92 | 62 | 0,5 |
| XML, 4,6 MB | web-mode | über 300 000 (abgebrochen) | — | — | — |
| XML, 4,6 MB | nxml-mode | 1 307 | 124 | 0,3 | — |
| Markdown, 18 000 Zeilen | markdown-mode | 192 | 11 | 8 | — |
| Markdown, 18 000 Zeilen | md-mode | 2 207 | 41 | 1,7 | — |

Ohne den Zusatz „mit linum“ ist linum durch `display-line-numbers-mode` ersetzt. Den Tastendruck in Clojure zerlegt, jeweils einen Nebenmodus abgeschaltet: Nur ohne linum fiel er von 561 auf 0,5 ms. Im 0,9-MB-JSON kostete linum 75 s je Taste.

| Thema | Entschieden | Warum |
|---|---|---|
| Zeilennummern | `display-line-numbers-mode` statt linum | siehe Messung; linum ist seit 29 veraltet |
| Entfernt | tide, PHP, basic-mode, platformio-mode, indium, js2-mode, js2-refactor, xref-js2, npm-mode, clj-refactor, scss-mode- und sass-mode-Paket; mit ihnen flycheck, projectile, paredit, haml-mode | nicht mehr gebraucht bzw. ersetzt |
| JS | js-ts-mode mit TypeScripts eigenem Language-Server (`tsc --lsp --stdio`, ab TypeScript 7) über eglot; ohne `tsc` kein Server | eingebaut; der Server liefert, was js2-refactor und xref-js2 lieferten. typescript-language-server verworfen: braucht `tsserver.js`, das TypeScript 7 nicht mehr hat |
| Node, npm | envrc (direnv, Node-Version je Projekt aus `.envrc`), eigene npm-Befehle über `compile` unter `C-c M-j` und `j` | npm-mode (2019) und nvm.el (2024-09) stehen still; npm.el zog über jest js2-mode, magit-popup und projectile nach |
| Clojure-Modus | bleibt clojure-mode | clojure-ts-mode färbt schneller ein, öffnet aber langsamer, aggressive-indent braucht dort 174 statt 0,7 ms, und die Einrückungsregeln gälten nicht |
| Clojure-Refactoring | clojure-lsp statt clj-refactor; `M-r r/a/o/=` | ohne REPL; beendet `M-r` als clj-refactor-Präfix in jedem Buffer |
| CIDER-Tasten | `M-j d`/`r` über xref, clojure-lsp zuerst (`cider-xref-fn-depth` 90); Apropos auf `M-j a`; `M-j D` weg | `M-j r` war Apropos statt Referenzen; `cider-grimoire` gibt es nicht mehr |
| Leiningen-Profile | über die Klammern gelesen statt mit parseedn; Helfer als `jtk-clojure-…` | `project.clj` ist kein EDN: `#(…)` ließ parseedn scheitern |
| XML/XSLT | nxml-mode, Strukturtasten, hideshow, `xmllint --format`, lemminx über eglot, wo installiert | web-mode kam mit 4,6 MB nicht durch; nxml prüft gegen das mitgelieferte XSLT-1.0-Schema |
| SCSS | eingebautes scss-mode | kein tree-sitter-Modus; die Grammatik steht seit 2022 still |
| Jenkinsfile | jenkinsfile-mode auf groovy-mode | beide klein und stabil, seit 2023 ohne Commit |
| Markdown | md-mode zum Ausprobieren; markdown-mode bleibt per `M-x` | md-mode zeigt Tabellen gerendert im Buffer (`C-c C-v`); markdown-ts-mode ist in 31 experimentell |
| Doku | README: Abschnitt „External tools“ | Server und Programme außerhalb Emacs |

**Gefunden beim Umbau:**
- md-mode setzt `truncate-lines` bei jedem Einfärben selbst (breite Tabellenzeilen bleiben seitlich scrollbar); `toggle-truncate-lines` hielt nur bis zum Neuzeichnen. In md-mode schaltet der Befehl deshalb `visual-line-mode` (nachgezogen 2026-11-09), über eine Advice statt eines Remaps: Ein Remap gilt nur für Tasten, `M-x toggle-truncate-lines` lief daran vorbei.
- Emacs 31 hat `hs-special-modes-alist` abgekündigt; nxml bekommt seine hideshow-Einstellungen buffer-lokal.
- clojure-ts-modes eigener Grammatik-Installer legt unter `tree-sitter/` im Konfigurationsverzeichnis ab, nicht unter `var/`. Nur beim Messen aufgetreten, weil clojure-ts-mode nicht eingebunden ist.
- `eshell/nvm` (init-shell) ruft `nvm-use` aus dem nie installierten nvm.el. Bleibt für 2.9; mit envrc ist es überflüssig.

**Geprüft im Batch:**
- **JS:** js-ts-mode mit Parser; `C-M-<up>` vertauscht Zeilen. Mit TypeScript 7.0.2 (`tsc --lsp --stdio`) verbindet eglot (Server „typescript-go“), findet Definition und Referenzen. Befunde gibt es in reinem JS erst mit `checkJs` in einer `jsconfig.json`.
- **JS wie Clojure:** Mit `javascript.referencesCodeLens` in `eglot-workspace-configuration` liefert TypeScript 7 Referenzzahlen an jeder Funktion; `jtk-lsp-lens-mode` zeigt sie am Zeilenende. Ungenutzte Imports, Funktionen und Variablen meldet der Server ohne Zusatz als Hinweis (6133). Mit `"checkJs": true` in einer `jsconfig.json` kommen Typ- und Namensfehler dazu. Eine globale Vorgabe dafür liest TypeScript 7 nicht (unter seinen Einstellungen keine für `checkJs` oder eine „implicit project config“); pro Datei wirkt `// @ts-check`. Eine `jsconfig.json` im Home-Verzeichnis ginge, machte aber alle JS-Dateien darunter zu einem einzigen Projekt.
- **npm:** Projektart in einem Projekt mit `package.json`; die Skripte werden aus `package.json` gelesen; Befehle laufen in der Projektwurzel.
- **Clojure:** `M-r r/a` sind eglot; `M-j d/r` gehen über xref, und eglot steht vor CIDER; außerhalb von eglot ist `M-r` wieder Emacs' eigenes.
- **Profile:** aus einem `project.clj` mit `#(…)`, `#"…"`, `^:replace` und `~(…)` richtig gelesen; ein kaputtes `project.clj` startet ohne Profil.
- **XSLT:** prüft gegen `xslt.rnc` und meldet ein unbekanntes `xsl:`-Element; Zuklappen und Formatieren klappen.
- **Dateizuordnung:** SCSS → scss-mode, Jenkinsfile (auch `ci/Jenkinsfile.release`) → jenkinsfile-mode, `.md` → md-mode mit gerenderter Ansicht.
- **Schnappschuss-Diff:** nur die erwarteten Tasten, Modi und Dateizuordnungen.

**Offen für die Sichtung in der GUI:**
- TypeScripts Language-Server in einem JS-Projekt;
- lemminx und Formatieren in XML;
- md-mode im Alltag;
- direnv mit `.envrc` in einem Node-Projekt.

#### ✅ 2.9 Werkzeuge (entschieden und umgesetzt 2026-11-08)

| Thema | Entschieden | Warum |
|---|---|---|
| Gerrit | bleibt; Befehle als `jtk-vc-gerrit-push…` unter `P`/`U`/`A` im magit-Push | wird benutzt |
| git-auto-commit-mode | **entfernt** | nicht benutzt |
| eshell | Prompt, `eshell/repl` und `eshell/open` bleiben; `eshell/nvm`, `zshell` und die Umbelegung über `eshell-mode-map*` fallen weg | nvm.el nie installiert, envrc liefert die Node-Version; `<up>`, `<down>`, `M-p` waren immer eshells eigene Verlaufstasten |
| Vorschlag aus dem Verlauf | eingebautes `completion-preview-mode` mit `cape-history` statt esh-autosuggest | gleicher Vorschlag, ohne company; `TAB` nimmt ihn |
| sql | eingebaut, nur noch `sql-mysql`; Windows-Optionen weg | nur macOS |
| simple-httpd | bleibt; Befehle `jtk-httpd-start`/`-stop`/`-start-project`; HTML zeigt `C-c M-k` über den Server, wenn er die Datei ausliefert | wie Auswerten in den anderen Sprachen |
| simple-bookmarks | **ersetzt** durch Emacs' eigene Lesezeichen und `consult-bookmark` unter `M--` (`l`, `c`, `m`, `k`, `e`); MySQL-Verbindungen als Lesezeichen mit eigenem Handler, Passwort aus auth-source | eingebaut; das Passwort stand bisher im Klartext in der Lesezeichendatei |
| restclient, logview, eshell-up | bleiben | gepflegt (restclient: letzter Commit 2026-06) |
| Terminal | eat statt `ansi-term` (`M-! s t`), dazu `eat-eshell-visual-command-mode`: Vollbild-Programme aus eshell laufen in eat; ghostel sieht sich der Nutzer an | eat ist reines Elisp und braucht kein Modul; ghostel wäre schneller (libghostty), ist aber jung |
| Echte Shell mit Emacs-Editieren | mistty mit zsh auf `M-! s z`, im Projekt in dessen Wurzel; das schnellere Terminal-Modul (alacritty) holt `M-x mistty-install` bei Bedarf | eshell ist keine echte Shell (kein `nvm use`, keine `~/.zshrc`); `M-x shell` verlöre den Zeileneditor der zsh. mistty gepflegt (letzter Commit 2026-11-07, Version 2.2.1) |

**Gemessen: Durchsatz der Shells** (2026-11-08; Batch, Emacs 31.1, Cloud, bash ohne rc; Zeit vom Absenden bis zur letzten Zeile im Buffer, ohne Bildschirmaufbau, denn den gibt es im Batch nicht):

| Shell | 100 000 Zeilen, 590 KB (s) | 20 000 rot gefärbte Zeilen (s) |
|---|---:|---:|
| eshell | 0,04 | 0,30 |
| `M-x shell` | 0,05–0,07 | 0,54 |
| ansi-term | 1,28–1,38 | 0,43 |
| eat | 1,25–1,36 | 0,46 |
| mistty mit Emacs' Terminal (eterm) | 3,75–4,66 | 1,02–1,25 |
| mistty mit Modul (alacritty) | 2,77–3,00 | 0,71 |

Spannen aus zwei bis drei Läufen. ghostel und vterm sind nicht gemessen (nicht installiert). Die Shells im Buffer (eshell, `M-x shell`) sind um gut eine Größenordnung schneller als jede Terminal-Emulation; mistty ist die langsamste, mit Modul etwa doppelt so langsam wie eat.

**Umzug der Lesezeichen (einmal):** `M-x jtk-bookmarks-import-simple-bookmarks` liest `var/simple-bookmarks.el`. Die Passwörter der MySQL-Einträge landen nicht in den Lesezeichen, sondern als Zeilen für `~/.authinfo.gpg` in einem eigenen Buffer.

**Geprüft im Batch:**
- **Lesezeichen:** `M--`-Tasten; der Import legt Dateien, Verzeichnisse und MySQL-Verbindungen an, übergeht Unbekanntes mit Meldung und listet nur nicht leere Passwörter; der Sprung ruft `sql-mysql` mit Benutzer, Server, Datenbank und dem Passwort aus auth-source, ohne Passwort fragt `sql-mysql` danach.
- **eat:** `M-! s t` öffnet eat, die Shell antwortet; eshell schaltet `eat-eshell-visual-command-mode` beim Laden ein.
- **mistty:** `M-! s z` öffnet die Shell, aus einer Projektdatei in der Projektwurzel, sonst im aktuellen Verzeichnis; Befehle laufen und antworten (geprüft mit bash, die Cloud hat keine zsh).
- **eshell:** der Verlauf schlägt „git st“ zu „git status --short“ vor; Prompt mit Projekt, Zweig und Pfad.
- **Schnappschuss-Diff:** neben den erwarteten Tasten fehlen company, esh-autosuggest, git-auto-commit und simple-bookmarks. Außerdem fehlen die Optionen von `em-prompt` und `desktop`: Die entfernten Pakete hatten beide Bibliotheken beim Laden mitgeladen. Der Schnappschuss führt eine Option erst, wenn ihre Bibliothek geladen ist; `eshell-prompt-function` setzt die Konfiguration trotzdem, und den Prompt zeigt die Probe.

#### ✅ 2.10 TRAMP (entschieden und umgesetzt 2026-11-08)

Ziel: Server schnell und effizient nutzen. **Antworten des Nutzers:**
Verbindung meist über ssh, Dateien oft auch per scp; auf den Servern
navigieren, Dateien lesen und schreiben, Programme ausführen; Server
mal im LAN, mal extern.

| Thema | Entschieden | Warum |
|---|---|---|
| Modul | `init-tramp`, nach `init-vc` | eigenes Thema |
| Methode | `/remote:` als eigener Name der bevorzugten Methode, heute eine Kopie von `scp` (Wunsch 2026-11-08); `scp` bleibt Vorgabe | `scp` kopiert Dateien über 10 KB per scp, `ssh` schickt alles durch die Login-Shell; ein Wechsel der Methode ist eine Zeile in `init-tramp` |
| Programme | `tramp-direct-async-process` für `ssh`, `scp` und `remote` (connection-local) | Programme starten per ssh direkt statt über TRAMPs Shell; gemessen 80 → 0 Befehle für fünf Starts |
| Versionskontrolle | aus für Dateien auf Servern (`vc-ignore-dir-regexp`) | fragte git bei jeder geöffneten Datei; magit geht weiter. Nebenwirkung: Auf Servern gibt es kein Projekt mehr (`project-current` ist nil), die Shell-Befehle suchen dort also keins |
| Sperrdateien | aus (`remote-file-name-inhibit-locks`) | keine zweite Emacs-Sitzung bearbeitet dieselbe Datei |
| dired | `dired-check-symlinks` aus auf Servern; `dired-dwim-target` an | ein Hin und Zurück je Link gespart; Kopieren zwischen lokalem und Server-Fenster mit `C` ersetzt scp von Hand |
| Kopieren zwischen Servern | direkt (`tramp-use-scp-direct-remote-copying`) | nicht über den Mac |
| mistty auf einem Server | startet die Shell des Servers (connection-local `mistty-shell-command` nil) | `/bin/zsh` gibt es dort nicht unbedingt |
| Nicht übernommen | `remote-file-name-inhibit-cache` nil, tramp-hlo | der Cache sähe Änderungen anderer an Logdateien zu spät; tramp-hlo erst, wenn eine Messung Bedarf zeigt |

**Gemessen** (Batch, Emacs 31.1, Cloud, ssh-Server auf localhost, Methode `scp`; „Befehle“ zählt, was TRAMP an den Server schickt, jeder ist ein Hin und Zurück. Auf localhost dauert das kaum etwas, bei einem externen Server mit 30 ms je Hin und Zurück kosten 30 Befehle rund 0,9 s):

| Ablauf | Befehle vorher (Anzahl) | Befehle nachher (Anzahl) | Zeit vorher (s) | Zeit nachher (s) |
|---|---:|---:|---:|---:|
| Verbinden | 35 | 35 | 0,90 | 0,85 |
| kleine Datei öffnen | 28 | 15 | 0,59 | 0,31 |
| speichern | 10 | 5 | 0,19 | 0,09 |
| zweite Datei öffnen | 15 | 5 | 0,32 | 0,12 |
| dired mit 52 Einträgen | 23 | 21 | 0,48 | 0,39 |
| ein Programm synchron (`process-file`) | 1 | 1 | 0,02 | 0,02 |
| fünf Programme asynchron | 80 | 0 | 1,71 | 1,00 |
| eshell im Server-Verzeichnis öffnen | 4 | 2 | 0,21 | 0,17 |
| `*ls` in dieser eshell | 23 | 7 | 0,51 | 0,33 |
| 6,8-MB-Datei herkopieren | 2 | 3 | 0,14 | 0,18 |
| 6,8-MB-Datei hinkopieren | 4 | 4 | 0,28 | 0,27 |
| 6,8-MB-Datei öffnen | 10 | 1 | 0,41 | 0,18 |

**Geprüft im Batch:** mistty aus einem Server-Verzeichnis startet dort `/bin/sh` im richtigen Verzeichnis; `jtk-project-root` ist dort nil. `/remote:` öffnet und speichert, startet Programme direkt (0 Befehle), kopiert 6,8 MB per scp (3 Befehle), dired und `cd /remote:…` in eshell gehen.

**Gefunden: ein Fehler in Emacs 31.1.** Der direkte Programmstart fragt `tramp-ssh-controlmaster-options` als Funktion nach den ssh-Optionen; tramp-sh nennt sie inzwischen `tramp-ssh-or-plink-options`, und `tramp-compat-funcall` liefert still nil. So teilte der Programmstart TRAMPs Verbindung nicht, baute eine eigene auf und konnte nach keinem Passwort fragen. Ein Alias in `init-tramp` behebt das (WATCHOUT dort). Geprüft mit einem Schlüssel mit Passphrase gegen den Test-ssh-Server:

| Fall | ohne Alias | mit Alias |
|---|---|---|
| erster Zugriff (Datei öffnen) | Passphrase im Minibuffer | Passphrase im Minibuffer |
| Programm bei offener Verbindung | scheitert: ssh fragt selbst, Exit 9 | läuft ohne Rückfrage |
| Programm nach geschlossener Verbindung | scheitert | TRAMP öffnet die Verbindung neu, fragt einmal im Minibuffer, dann läuft es |

**Nachgezogen (2026-11-08, nach Rückmeldung):**

| Thema | Umgesetzt | Warum |
|---|---|---|
| `cd` auf dem Server | absolute Verzeichnisse, `~` und `cd` allein bleiben auf dem Server; `cd /local:DIR` bzw. `cd /local:` geht auf den Mac | eshell nahm sie als lokal; so verhält es sich wie eine Shell auf dem Server, und `/local:` heißt dasselbe wie beim Programmstart. eshell ersetzt `~` vor `cd` durch das lokale Home; der Code dreht das zurück (WATCHOUT) |
| Vollbild-Programme auf dem Server | eat startet sie dort als `env -u TERMINFO TERM=xterm-256color PROGRAMM`, mit Namen, wie der Server sie sieht | eat reichte den vollen TRAMP-Namen (`/remote:host:/bin/top`) weiter, den der Server nicht findet („not found“); und TRAMP setzt `TERM=dumb` über eats Typ, den ein Server ohnehin nicht kennt. Geprüft mit `top` interaktiv und im Batch |

Nicht geändert: Lisp-Befehle wie `ls` oder `cat` mit absolutem Pfad meinen in eshell weiterhin den Mac.

**Offen für die Sichtung:** echte Server im LAN und extern; unter macOS legt TRAMP den ControlMaster-Socket mit relativem Pfad an (`tramp.%C`), das Teilen der Verbindung dort ist nur am Mac zu sehen.

#### ✅ 2.11 Shell mit Clojure (entschieden und umgesetzt 2026-11-08)

Wunsch: eine Shell in Emacs mit Emacs' Funktionen (Suche, Editieren),
normalen Shell-Befehlen und Clojure wie mit Babashka, auch über TRAMP,
und mit der Konfiguration ausgeliefert statt einer eigens
eingerichteten zsh.

| Thema | Entschieden | Warum |
|---|---|---|
| Hauptshell | eshell | kommt mit der Konfiguration, auch auf entfernte Rechner (`cd /ssh:…`); Ausgabe ist Text mit allen Emacs-Funktionen; mit Abstand am schnellsten (Messung in 2.9) |
| Vollbild-Programme | eat (`eat-eshell-visual-command-mode`); ghostel als schnellere Alternative später | eshell selbst emuliert kein Terminal |
| Clojure | `bbe` in eshell: wertet mit einem **lokalen** Babashka aus, Eingabe aus einer Pipe als `*input*` (Zeilen), Folgen zeilenweise | Auf einem entfernten Verzeichnis laufen Programme dort, `bbe` aber hier (eshells `/local:`, `eshell-remote-command`); der Server braucht kein Babashka, die Daten kommen durch die Pipe |
| Name | `bbe` (Babashka eval), dazu `clje` (Clojure eval) als zweiter Name; nicht `clj` | `clj` verdeckte in eshell das `clj` der Clojure-CLI |
| zsh | mistty (`M-! s z`) bleibt für den Fall, dass doch eine echte zsh gebraucht wird | |

**Geprüft im Batch** (Babashka 1.13.229; „entfernt“ über TRAMPs Testmethode `mock`, eine Shell auf demselben Rechner, die TRAMP als entfernt behandelt):
- `bbe '(+ 1 2)'` → `3`; eine Folge zeilenweise.
- `seq 1 4 | bbe '(map … *input*)'` → `2 4 6 8`.
- Im entfernten Verzeichnis läuft `bbe` lokal (`user.dir` ist das lokale Home); `cat app.log | bbe '(filter …)'` liest die Datei dort und filtert hier, mit eshells eigenem `cat` wie mit dem externen.
- 100 000 Zeilen durch die Pipe in `bbe` lokal wie über TRAMP unter 0,25 s netto; eine Auswertung ebenso.
- Ein Fehler in Clojure zeigt Babashkas Meldung.

**Gefunden:** Der Befehl muss eshell den Prozess zurückgeben; mit bloß `t` verbindet eshell die Pipe nicht, und die Eingabe erscheint unverarbeitet auf dem Bildschirm (WATCHOUT im Code).

**Zweiter Teil (umgesetzt):**

| Thema | Umgesetzt | Warum |
|---|---|---|
| Ort | `lisp/jtk-babashka.el`, eingebunden in `init-shell` und `init-lang-clojure` | die Brücke ist mehr als ein paar Zeilen und gehört keinem Modul allein |
| Dateien vom Server | Argumente nach dem Ausdruck, die im entfernten Verzeichnis eine Datei nennen, holt `file-local-copy` her; sie kommen als `*command-line-args*` an und werden nach dem Lauf gelöscht | Clojure-Code kann TRAMP-Pfade nicht lesen; so liest er die Datei wie eine lokale |
| Vervollständigung | `TAB` im Ausdruck von `bbe`/`clje`: `clojure.core` und Babashkas Aliase (`str/`, `fs/`, `json/` …), einmal von bb erfragt | Namen von bb selbst, also stimmen sie mit der Version |
| Hervorhebung | `C-o` bearbeitet den Ausdruck in einem Clojure-Buffer (Hervorhebung, strukturelles Editieren); `C-o`/`C-c C-c` setzt ihn gequotet zurück, `C-c C-k` verwirft | eshell färbt Eingaben nicht; so gilt alles aus clojure-mode. `C-o` wie im Minibuffer: etwas in einen eigenen Buffer holen (Wunsch 2026-11-08, statt `C-c '` wie in Org). Auf jeder anderen Eingabe fügt `C-o` weiter einen Buffernamen ein, wie zuvor (auch `C-c M-b`). `bbe`/`clje` werden überall erkannt, wo ein Befehl beginnen kann (Anfang, nach `|`, `;`, `&`), nicht in Anführungszeichen; so auch in `seq 1 3 \| clje '…' \| sort` |
| Tasks aus `bb.edn` | Projektart „Babashka“, `t` unter `C-c M-j`/`j`; läuft über `compile` | wie npm; die Tasks liest bb selbst (`bb tasks`), denn `bb.edn` darf mehr als EDN |
| REPL ohne Projekt | `M-! b`: Scratch-Buffer `var/babashka/scratch.clj` mit Babashka-REPL über CIDER | ein leeres `bb.edn` daneben macht das Verzeichnis zum Babashka-Projekt, so fragt CIDER nichts |

**Nachgezogen (2026-11-08, nach Rückmeldung):** `C-o` und die Vervollständigung finden `bbe`/`clje` auch nach `|`, `;`, `&` und über mehrere Zeilen der Eingabe; nach einem Verzeichnis hängt die Vervollständigung kein Leerzeichen mehr an (pcomplete tat das, sobald die Vorschau oder corfu übernahm); auf einem Pfad bleibt der Verlauf aus dem Weg, `TAB` vervollständigt Dateien (Pfad heißt: mit `/`, beginnt mit `~` oder `.`, oder Anfang eines lokalen Dateinamens).

**Farben in eshell (2026-11-08, Wunsch):** Die Eingabe hebt eshell-syntax-highlighting (MELPA, letzter Commit 2024-12) beim Tippen hervor; auf Servern nicht, das wäre ein Weg über die Leitung je Prüfung (Vorgabe des Pakets). Programme sehen `TERM=dumb-emacs-ansi` (Farben, keine Cursorsteuerung, so von Emacs für comint empfohlen); unter `TERM=dumb` oder ohne `TERM`, wie aus der GUI, ließen git und grep ihre Farben weg. Der Wert steht in `eshell-variable-aliases-list`, nicht im `process-environment` des Buffers: envrc setzt das in jeder eshell zurück, mit oder ohne `.envrc` (am Mac zeigte `$TERM` deshalb `dumb`; in der Cloud fiel es erst mit installiertem direnv auf). Geprüft mit direnv: `TERM` bleibt beim Öffnen und bei `cd` in und aus einem Verzeichnis mit `.envrc`, dessen Variablen kommen und gehen. Geprüft im Batch, ausgehend von `TERM=dumb`: `TERM=dumb-emacs-ansi` kommt an, git färbt; Eingabe: Befehl, Option, String, Variable, Datei je eigene Farbe, `notacommand` als ungültig, `bbe` als bekannt (dafür je ein Platzhalter `eshell/bbe`, `eshell/clje`, den eshell nie aufruft, weil der Hook vorher greift). `eshell-prompt-regexp` entfällt: seit Emacs 30 veraltet und ohne Wirkung, eshell erkennt den Prompt an Feldern. Nicht umgesetzt: `ls` nach Dateiart färben (Punkt 3 des Vorschlags).

**Geprüft im Batch:** `clje '(+ 1 2)'` → `3`; im entfernten Verzeichnis zählt `bbe '(count … (slurp (first *command-line-args*)))' clj-app.log` die 4 Zeilen der Datei dort, die Kopie ist danach weg; `str/joi` vervollständigt zu `str/join`, außerhalb von `bbe` bietet sich nichts an; `C-o` zeigt `(+ 1 2)` in clojure-mode, zurück wird aus `(str 'it "'s")` die eshell-Eingabe `bbe '(str ''it "''s")'`, die `it's` ausgibt; ein Projekt mit `bb.edn` ist „Clojure“ und „Babashka“, `bb tasks` liefert `hello` und `build` (nicht das private `-private`), `t` führt `hello` aus; `M-! b` startet die REPL, `(+ 1 2)` ergibt dort `3` mit Babashka 1.13.229.

#### ✅ 2.13 Aussehen (entschieden und umgesetzt 2026-11-09)

| Thema | Entschieden | Warum |
|---|---|---|
| Modeline | doom-modeline statt spaceline und powerline; die Markierung „IDE“ der Seitenfenster in `mode-line-misc-info` | spaceline (letzter Commit 2023-09) und powerline (2022-11) stehen still, spaceline kannte nur flycheck; doom-modeline (2026-11) zeigt flymake, eglot, Projekt und Zweig von sich aus. Symbole brauchen eine Nerd Font; fehlt sie, holt der erste Start in der GUI sie selbst (`nerd-icons-install-fonts`, nach `~/Library/Fonts`; Wunsch 2026-11-09) |
| B7 | `prettify-symbols-alist` buffer-lokal und an die Liste des Modus angehängt; `jtk-appearance-prettify-symbols` | die Liste galt in allen Buffern und überschrieb die der Modi |
| Eigene Faces | `success-face` gestrichen (unbenutzt), CIDER nimmt für Fehler Emacs' `error` | 2 Warnungen weniger |
| Schlüsselwörter | hl-todo statt eigenem Lambda; Fehler (`FIXME`, `BUG`, `WTF`) in `error`, Warnungen (`WATCHOUT`, `HACK`) in `warning`, `TODO` als Schlüsselwort, Erklärungen (`NOTE`, `INFO`, `IDEA`) in `success`; `M-j t`/`M-j T` springen, `t`/`T` wiederholen | vorher alles in einer Farbe; NOTE erklärt, WATCHOUT warnt |
| rainbow-mode | nur in CSS/SCSS (`css-base-mode`), web-mode und Elisp | in jedem Programmiermodus hielt es Farbwörter und Hex-Zahlen für Farben |
| Theme | bleibt `doom-one`; Alternativen zum Ausprobieren im Bericht | Wunsch |
| Startseite | dashboard wieder, aufgehübscht (Clojure-Logo, beim ersten GUI-Start nach `var/` geholt, weil es nicht ins öffentliche Repository gehört, sonst Emacs' Logo; nerd-icons, zentriert; Projekte, letzte Dateien, Lesezeichen; `p`/`r`/`m`); kein `*empty*` mehr | Wunsch 2026-11-09 nach Vergleich mit enlight und einer eigenen Seite |
| Nachgezogen | `M-j t`, dann `n`/`p` statt `t`/`T`; die Nerd Font wird über `font-family-list` erkannt | `t`/`T` war untypisch; mit `find-font` wurde die Schrift am Mac nie geholt, vermutlich weil `find-font` für eine fehlende Familie eine Ersatzschrift liefert |

**Geprüft im Batch:** doom-modeline an; die IDE-Markierung ergibt im Seitenfenster `"IDE "` (die Form; `format-mode-line` liefert im Batch für jede `:eval`-Form leer); in Elisp `prettify-symbols-alist` buffer-lokal mit `lambda`, global weiter `nil`; Faces von `NOTE`, `WATCHOUT`, `FIXME`, `TODO` wie oben; `M-j t` springt zur nächsten Stelle, `t` weiter, `T` zurück, Wiederhol-Map gesetzt; rainbow-mode an in Elisp und `css-mode`, aus in Clojure; CIDERs Fehler-Face `error`. Schnappschuss: nur die erwarteten Hooks.

**Offen für die Sichtung in der GUI:** die Modeline selbst (nur dort sichtbar), das selbsttätige Holen der Nerd Font (im Batch geprüft: ohne GUI nichts, in der GUI ohne Schrift einmal, mit Schrift nichts), rainbow-mode in `css-ts-mode` (in der Cloud fehlt die Grammatik).

### Offene Punkte nach Phase 2 (aufgenommen 2026-11-10)

| Punkt | Worum es geht | Zu klären |
|---|---|---|
| ✅ Org wieder einrichten (umgesetzt 2026-11-10 in `init-lang-org`: nur strukturierte Notizen und To-do-Listen, ohne Agenda, Erfassen, GTD; Listen falten wie Überschriften, Struktur-Tasten über `jtk-structural-editing-bind` mit Orgs Befehlen, `C--` verengt auf den Teilbaum, TODO-Schlüsselwörter und Anzeige wie zuvor; geprüft im Batch: Tasten in `org-mode-map`, Verengen auf Teilbaum und Region. Dabei behoben: `C--` scheiterte ohne gesetzte Marke, auch das globale `jtk-narrow-dwim`) | 2.12 hat die eigene Org-Konfiguration entfernt (GTD, Agenda, Erfassen auf `C-M--`); sie wird doch gebraucht | Welcher Teil: Notizen, Aufgaben, Agenda, Erfassen? Die alte GTD-Konfiguration zurück oder schlanker neu, nach den Konventionen (`jtk-`, Struktur-Tasten über `jtk-structural-editing-bind`) |
| ✅ Rechtschreibvorschläge in der Vervollständigung (umgesetzt 2026-11-10 in `init-spelling`: jinx unterstreicht Deutsch und Englisch, `M-$` korrigiert; `cape-dict` mit Wortlisten aus aspell, beim ersten Bedarf nach `var/dict/` erzeugt, in Textmodi überall, im Code nur in Kommentaren und Strings; geprüft: Vorschläge im Kommentar, String und Markdown, keine im Code; jinx streicht im Code nur Kommentar und String an) | Beim Schreiben (Kommentare, Markdown, Commit-Nachrichten, Org) sollen Wörter aus dem Wörterbuch in corfu erscheinen | Sprachen (Deutsch, Englisch), Quelle (Emacs' `ispell-completion-at-point`, cape-dict, jinx), in welchen Modi; ob auch Prüfen beim Tippen (Unterstreichen) dazugehört |
| ✅ Leerzeichen in der Suche (umgesetzt 2026-11-10: zwei Leerzeichen werden vor dem Zerlegen zu `\ `, in orderless über `orderless-component-separator`, in consults eigenem Zerlegen über eine Advice auf `consult--split-escaped`; geprüft: `hello world` findet beide Reihenfolgen, `hello  world` nur die mit Leerzeichen, die Projektsuche sucht `foo bar`) | Ein Leerzeichen trennt Suchbegriffe (orderless; in der Projektsuche verbindet consult sie mit „und“). Mit ivy standen zwei Leerzeichen für ein echtes Leerzeichen; das geht nicht mehr. Nach der Doku von orderless und consult hilft heute ein Backslash davor (`\ `), ungeprüft | Zwei Leerzeichen wieder als echtes Leerzeichen, in `consult-line` wie in der Projektsuche (`C-S-s`); prüfen, ob `\ ` an beiden Stellen greift |
| ✅ Verschobenes Highlighting in Clojure (behoben 2026-11-11 in `init-lsp`: eglot fragt keine Semantic Tokens mehr; clojure-lsp antwortete direkt nach einer Änderung mit Tokens des alten Texts, eglot malte sie bis zur nächsten Änderung versetzt; nachgestellt im Batch, 3 von 3 Läufen, mit Referenzen wie ohne; danach 0 falsch gefärbte Stellen) | Farben um einige Zeichen verschoben | Ursache; ob die eingeblendeten Referenzen beteiligt sind (nein) |
| ✅ Unnötig Mitlaufendes (2026-11-11 in `init-lsp`: auch die Hervorhebung des Symbols durch den Server aus, `symbol-overlay` tut das schon. CPU von Emacs für 80 Zeichen Tippen und 60 Cursorhalte in 2 700 Zeilen Clojure: 2,48–2,86 s vorher, 1,33 s nachher; aggressive-indent, symbol-overlay, jinx, rainbow-delimiters je unter 0,3 s, im Rauschen) | Emacs soll performant sein | Was läuft doppelt oder unnötig |
| ✅ Terminal: ghostel statt eat (2026-11-17, Issues #16 und #20). Gemessen in Emacs 31.1 ohne GUI, je zwei Läufe, bis die Ausgabe ganz im Buffer steht: 100 000 Zeilen (589 KB) eshell 0,04 s, eshell mit `eat-eshell-mode` 1,83–1,90 s (behält 131 KB), eat 1,58–1,65 s (131 KB), ghostel 0,10–0,11 s; 20 000 rote Zeilen (469 KB) eshell 0,32–0,33 s, mit `eat-eshell-mode` 0,56–0,59 s, eat 0,55–0,61 s, ghostel 0,06–0,07 s. Entschieden: ghostel für `M-! s t`, die Vollbild-Programme aus eshell und `v BEFEHL`; `eat-eshell-mode` nicht global; eat entfernt. Modul aus den Quellen (Zig 0.17), nie geladen. `TERM=xterm-ghostty`, Programme mit setuid bekommen `xterm-256color` (macOS' `top` scheiterte, weil ncurses dort `TERMINFO` ignoriert; mit `ls -l /usr/bin/top` bestätigt). Offen: Vollbild-Programme aus eshell auf einem Server; in der Cloud läuft ghostel nicht (Modul nicht baubar, Hosts gesperrt) | Alle externen Befehle in eshell durch ein Terminal (#16); ghostel einbinden (#20) | — |
| ✅ Terminal: Fehler beim Programmende bleiben sichtbar (2026-11-19). Ein Programm aus eshell, das mit einem Status außer 0 endet (C-c, also 130, ausgenommen), schreibt seine letzte Ausgabe und den Status über den Prompt der eshell, aus der es kam; danach schließt sein Buffer wie sonst. Mit `ghostel-exec` allein gestartet bleibt der Buffer offen. zsh (`M-! s t`) schließt immer, weil ihr Status der des letzten Befehls ist. Nachgestellt ohne Modul (in der Cloud nicht baubar), mit einem Ersatz für `ghostel-exec`: fünf Fälle wie erwartet; das Einfügen wartet auf den Prompt, sonst landete ein Sofortfehler über der Befehlszeile | Fehler eines Vollbild-Programms gingen mit seinem Buffer verloren | — |
| ✅ Vervollständigung: Pfeiltasten schließen das Popup (2026-12-02). Nachgestellt in Org und Markdown (Emacs 31.1 ohne GUI, tmux): Pfeiltasten allein öffnen corfu nie; nach dem Tippen aber blieb das Popup bei `←`/`→` offen, solange der Cursor im Wort stand, und `↓`/`↑` gingen dann in die Liste statt in die nächste Zeile. Jetzt schließen alle vier Pfeiltasten das Popup und bewegen den Cursor, `C-n`/`C-p` blättern | Navigieren mit den Pfeiltasten landete in den Wörterbuch-Vorschlägen | — |
| ✅ Markdown in ediff als Quelle (2026-12-16, Issue #22). Nachgestellt (Emacs 31.1 ohne GUI, tmux): Frisch geöffnete Dateien vergleicht ediff als Quelle; ist eine Datei aber schon in der gerenderten Ansicht offen, nimmt ediff diesen Buffer, und verglichen wurden Rahmen statt Tabellen und Links ohne Ziel. Jetzt zeigt ediff die Quelle und rendert beim Beenden wieder, was gerendert war (geprüft: gerendert vorher und nachher, unverändert; ein vorher nicht gerenderter Buffer bleibt Quelle). Der Rückweg muss vor `ediff-cleanup-mess` laufen, das ediff beim Laden an den Anfang von `ediff-quit-hook` setzt | Gerenderte Markdown-Ansicht in ediff | — |
| ✅ magit-Diffs in den Farben der Sprache (2026-12-16). Eingebaut seit magit 4.6, experimentell: `magit-diff-fontify-hunk` `t`: ein Hunk, sobald der Cursor ihn erreicht, auf einer Datei-Überschrift alle Hunks der Datei (23 Dateien, 53 Hunks: Öffnen 0,11 s mit `t`, 0,72 s mit `all`, 0,06 s ohne; Sprung in eine andere Datei 0,2 s), dazu eigene Faces für `+`/`-`. Gemessen (Emacs 31.1, Cloud, Batch), ohne/mit Färbung: 99 Zeilen 0,04/0,13 s, 822 Zeilen 0,05/0,39 s, 4 532 Zeilen 0,07/0,50 s, beim ersten Mal 0,3–0,4 s mehr. doom-one färbt den Text hinzugefügter und entfernter Zeilen grün und rot; magits Schalter dagegen erreicht Theme-Faces nicht, deshalb nimmt `init-vc` ihnen Schriftfarbe und Fettdruck. Fehlt einer Datei im Diff die Tree-sitter-Grammatik (in der Cloud Bash), fragt Emacs beim Öffnen des Diffs nach der Installation; im Batch hing die Messung daran. Verworfen: magit-delta (externes `delta`, eigene Sprachdefinitionen statt der Modes) | Diffs in magit ohne Farben der Sprache | — |
| Theme | `doom-one` bleibt, bis eines der Alternativen aus 2.13 gewählt ist | Wahl |
| Startzeit | Phase 3, nur bei Bedarf; zuletzt gemessen nach Phase 1 | ob der Start zu langsam ist |

### Phase 3 – Startzeit (nur bei Bedarf)

Gegen die Baseline aus Phase 0 messen. Erst wenn eine Zahl stört,
optimieren — `:demand t` reduzieren, `use-package-always-defer`,
native Kompilierung prüfen — und danach erneut messen.

---

## 6. Paketinventar

Spalte „benutzt?“ ist für dich. **e** = eingebaut, **M** = MELPA/ELPA.
„Einschätzung“ ist mein Stand ohne Netzrecherche; vor jeder Entscheidung
im Review wird der aktuelle Pflegestand nachgesehen.

| Paket | Quelle | heute in | wofür | Einschätzung | benutzt? |
|---|---|---|---|---|---|
| use-package | e | configuration | Deklaration | bleibt | Ja |
| diminish | M | Bootstrap | Modeline-Lichter ausblenden | bleibt (2.13); doom-modeline zeigt Nebenmodi von sich aus nicht | Ja |
| smartrep | M | Bootstrap | Wiederholtasten | **ersetzt** (2.2) durch `repeat-mode` | Ja |
| exec-path-from-shell | M | Bootstrap | PATH aus Login-Shell | installiert, **nie benutzt** — einsetzen | |
| doom-themes | M | apperance | Theme `doom-one` | bleibt (2.13), gepflegt (2026-08) | |
| spaceline | M | apperance | Modeline | **ersetzt** (2.13) durch doom-modeline; spaceline (2023) und powerline (2022) stehen still | |
| linum | e | apperance | Zeilennummern | **ersetzt** (2.8) durch `display-line-numbers-mode`: linum machte große Dateien unbenutzbar | Ja |
| rainbow-mode | M | apperance | Farbwerte einfärben | bleibt (2.13), nur noch in CSS/SCSS, web-mode und Elisp | Ja |
| rainbow-delimiters | M | apperance | Klammern einfärben | ok | Ja |
| kmacro | e | interface | Makros | ok | |
| ivy / counsel / swiper | M | interface | Vervollständigung, Suche | **ersetzt** (2.1) durch vertico, orderless, marginalia, consult, embark, embark-consult | Ja |
| winner | e | interface | Fensterlayout zurück | **ersetzt** (2.4) durch `tab-bar-history-mode` (Verlauf je Tab) | Ja |
| fullframe | M | interface | magit im Vollbild | **ersetzt** (2.4) durch eine eigene `magit-display-buffer-function` | Ja |
| buffer-move | M | interface | Buffer tauschen | **ersetzt** (2.4) durch `windmove-swap-states-*` | Ja |
| elscreen | M | interface | Bildschirme je Projekt | **ersetzt** (2.4) durch `tab-bar-mode`; letzter Commit 2018 | Ja |
| ediff | e | interface | Vergleich | ok | Ja |
| ztree | M | interface | Verzeichnisvergleich | bleibt (2.4), gepflegt; lädt erst bei Bedarf | Ja |
| ace-jump-mode | M | interface | Springen | **ersetzt** (2.2) durch avy, das ace-window ohnehin mitbringt. Die frühere Einschätzung „ungepflegt“ war falsch: Es bekommt 2026 noch Commits | |
| ace-window | M | interface | Fensterwahl | gepflegt | Ja |
| expand-region | M | interface | Auswahl erweitern | **ersetzt** (2.2) durch expreg | Ja |
| which-key | M | interface | Tastenhilfe | **entfernt** (2026-10-25): das Rezept klonte das ganze Emacs-Repository, der erste Start hing; nicht mehr gebraucht | |
| undo-tree | M | interface | Undo-Baum | **ersetzt** (2.5) durch `undo-redo` und vundo | Ja |
| multiple-cursors | M | interface | Mehrfach-Cursor | bleibt (2.5), gepflegt | Ja |
| counsel-projectile / projectile | M | filemanagement | Projekte | counsel-projectile **entfernt** (2.1); projectile **ersetzt** (2.3) durch project.el, bleibt aber als Abhängigkeit von platformio-mode installiert | Ja |
| git-auto-commit-mode | M | filemanagement | Auto-Commit (wofür?) | **entfernt** (2.9), nicht benutzt | |
| treemacs (+ -icons-dired, -magit) | M | filemanagement | Dateibaum | gepflegt; treemacs-projectile **entfernt** (2.3), treemacs fragt project.el | Ja |
| simple-bookmarks | M? | filemanagement | Lesezeichen, MySQL-Verbindungen | **ersetzt** (2.9) durch bookmark.el und `consult-bookmark`; Passwörter aus auth-source | Ja |
| org | e | organisation | GTD | eigene Konfiguration **entfernt** (2.12), dann schlank **neu** (2026-11-10, `init-lang-org`): Notizen und To-do-Listen, ohne Agenda und Erfassen | Ja |
| dashboard (+ page-break-lines) | M | startup | Startbildschirm | **entfernt** (2.12), dann **wieder aufgenommen** (2.13): aufgehübscht mit Logo, nerd-icons, zentriert, Projekte, letzte Dateien, Lesezeichen; `*empty*` als Start-Buffer entfällt | |
| smartparens | M | development | Klammern, sexp-Editieren | bleibt (2.5), gepflegt; Sprachregeln über `smartparens-config` | Ja |
| aggressive-indent | M | development | Einrücken beim Tippen | bleibt (2.5), global ab dem Start | Ja |
| company / company-quickhelp | M | development | Vervollständigung im Buffer | **ersetzt** (2.6) durch corfu und cape; als Abhängigkeit mit esh-autosuggest **entfernt** (2.9) | Ja |
| magit | M | development | Git | bleibt | Ja |
| flycheck | M | development | Syntaxprüfung | **ersetzt** (2.7) durch flymake; bleibt als Abhängigkeit von tide installiert | Ja |
| yasnippet / yasnippet-snippets | M | development | Snippets | yasnippet bleibt (2.6); yasnippet-snippets **entfernt**, nicht benutzt | Ja |
| highlight-symbol | M | development | Symbol hervorheben | **ersetzt** (2.5) durch symbol-overlay | Ja |
| restclient | M | development | HTTP-Anfragen | bleibt (2.9), gepflegt (letzter Commit 2026-06); die frühere Einschätzung „archiviert“ war falsch | Ja |
| sql | e | development | MySQL | bleibt (2.9); Verbindungen als Lesezeichen | Ja |
| simple-httpd | M | development | lokaler HTTP-Server | bleibt (2.9) | |
| markdown-mode | M | development | Markdown | bleibt installiert (2.8); `.md` öffnet zum Ausprobieren md-mode | |
| logview | M | development | Logdateien | gepflegt | Ja |
| eshell / eshell-up / esh-autosuggest | e/M/M | shell | Shell | eshell und eshell-up bleiben (2.9); esh-autosuggest **ersetzt** durch `completion-preview-mode` | Ja |
| csv-mode | M | csv | CSV | bleibt (2.8), gepflegt | |
| clojure-mode | M | clojure | Clojure | bleibt (2.8); clojure-ts-mode gemessen und verworfen | Ja |
| cider | M | clojure | REPL | bleibt | Ja |
| clj-refactor | M | clojure | Refactoring | **entfernt** (2.8), clojure-lsp | Ja |
| parseedn | M | clojure | `project.clj` lesen | nicht mehr selbst benutzt (2.8); bleibt als Abhängigkeit von CIDER | |
| flycheck-clj-kondo | M | clojure | Linter | **entfernt** (2.7), clj-kondo kommt über clojure-lsp | |
| js2-mode / js2-refactor / xref-js2 | M | javascript | JS | **ersetzt** (2.8) durch js-ts-mode + TypeScripts Language-Server | |
| indium | M | javascript | JS-Debugger | **entfernt** (2.8), letzter Commit 2021 | |
| tide / npm-mode | M | typescript | TS | **entfernt** (2.8); npm-Befehle eigene, Node-Version über envrc | |
| web-mode | M | html | HTML/XML/XSL | bleibt für HTML (2.8); XML an nxml-mode | |
| web-mode-edit-element | M | html | strukturelles HTML-Editieren | eigenes Paket (eigenes Repo), womöglich veraltet — Review wie ein Fremdpaket | |
| scss-mode / sass-mode / css-mode | M/M/e | css | Stylesheets | Pakete **entfernt** (2.8); eingebautes scss-mode und css-ts-mode | Ja |
| elpy | M | python | Python | **entfernt** (2.6), Python wird nicht mehr benutzt | |
| c++-mode / platformio-mode | e/M | c | Arduino/PlatformIO | **entfernt** (2.8), mit projectile | |
| basic-mode | M | basic | ASP/BASIC | **entfernt** (2.8), damit auch B6 | |
| php-mode / geben / company-php | M | php (inaktiv) | PHP | **entfernt** (2.8) | |

### Neue Pakete (Kandidaten)

Noch nicht in der Konfiguration; aufgenommen auf deinen Wunsch
(2026-10-25). Entschieden wird im genannten Block.

| Paket bzw. Programm | Art | Block | wofür | Einschätzung |
|---|---|---|---|---|
| eglot | Emacs-Paket, eingebaut seit 29 | 2.7 | LSP-Client | **aufgenommen** (2.7) |
| lsp-mode (+ lsp-ui, dap-mode) | Emacs-Paket, MELPA | 2.7 | LSP-Client, Gegenkandidat | **verworfen** (2.7): eigene Welt, viel Konfiguration |
| flycheck-eglot | Emacs-Paket, MELPA | 2.6/2.7 | eglot-Befunde in flycheck | **nicht nötig** (2.7): flymake |
| emacs-lsp-booster (+ eglot-booster) | Programm + Emacs-Paket | 2.7, Phase 3 | schnellere JSON-Verarbeitung | nur, wenn eine Messung Bedarf zeigt |
| treesit-auto | Emacs-Paket, MELPA | 2.7 | `*-ts-mode` und Grammatiken automatisch | **verworfen** (2.7): Emacs 31 kann das selbst (`treesit-enabled-modes`, Installation auf Nachfrage) |
| clojure-lsp | Language-Server | 2.7 | Navigation, Refactoring, clj-kondo-Befunde | **aufgenommen** (2.7), neben CIDER; Überschneidung mit clj-refactor klärt 2.8 |
| clojure-ts-mode | Emacs-Paket, NonGNU ELPA | 2.8 Clojure | tree-sitter-Modus für Clojure | **verworfen** (2.8) nach Messung: langsameres Öffnen, aggressive-indent 250-mal langsamer, eigene Einrückungsregeln gälten nicht |
| typescript-language-server | Language-Server (npm) | 2.8 JS | JavaScript | **verworfen** (2.8): kann TypeScript 7 nicht nutzen; dessen `tsc --lsp --stdio` ersetzt ihn |
| basedpyright bzw. pyright, dazu ruff | Language-Server | 2.8 Python | Python | ersetzt elpy |
| vscode-langservers-extracted | Language-Server (npm) | 2.8 HTML/CSS | HTML, CSS/SCSS, JSON | scss ist als benutzt markiert |
| eat | Emacs-Paket, NonGNU ELPA | 2.9 Werkzeuge | Terminal-Emulator in Emacs; kann in eshell Programme mit Vollbild-Ausgabe zeigen (`eat-eshell-mode`) | **aufgenommen** (2.9), **ersetzt** (2026-11-17) durch ghostel |
| mistty | Emacs-Paket, MELPA, Modul optional | 2.9 Werkzeuge | zsh mit Emacs-Editieren an der Eingabezeile | **aufgenommen** (2.9) auf `M-! s z` |
| ghostel | Emacs-Paket, MELPA, mit Modul (libghostty) | 2026-11-17 | Terminal, Vollbild-Programme aus eshell, `v BEFEHL` | **aufgenommen** (2026-11-17); Modul mit Zig 0.17 aus den Quellen |
| magit-blame-color-by-age | Emacs-Paket, nur GitHub (jdtsmith) | 2026-11-20 | Färbt die Überschriften von `magit-blame` (in der GUI auch den Rand) nach dem Alter des Commits | **aufgenommen** (2026-11-20) auf Wunsch; eingeschaltet, sobald magit-blame geladen ist, nicht über `magit-blame-mode-hook` wie in seiner README: so blieb der erste Blame ungefärbt (nachgemessen: 0 statt 4 Altersfarben in `init-vc.el`) |
| lemminx | Language-Server | 2.8 XML | XML Schema, DTD, Formatieren | **aufgenommen** (2.8), startet nur, wo installiert |
| envrc | Emacs-Paket, MELPA | 2.8 | direnv je Buffer | **aufgenommen** (2.8) |
| md-mode | Emacs-Paket (GitHub) | 2.8 Markdown | gerenderte Ansicht mit Tabellen | **zum Ausprobieren** (2.8) |
| jenkinsfile-mode / groovy-mode | Emacs-Pakete, MELPA | 2.8 | Jenkinsfile | **aufgenommen** (2.8) |
| combobulate | Emacs-Paket (GitHub) | später | strukturelles Editieren auf tree-sitter (HTML, CSS, JS, JSON) | Kandidat für eine Überarbeitung von web-mode-edit-element |
| clangd | Language-Server | 2.8 C++ | C++ | **nicht nötig** (2.8): C++ entfernt |
| marksman | Language-Server | 2.8 Markdown | Links und Überschriften in Markdown | optional |

**WATCHOUT: Language-Server sind Programme außerhalb von Emacs.** Die
Lockdatei pinnt sie nicht; ihre Version kommt aus Homebrew bzw. npm.
Gleiche Versionen auf jedem Rechner (Q2) brauchen dafür einen eigenen
Ort, etwa ein Brewfile im Repo — zu entscheiden in 2.7. Und CI prüft
bisher nur Emacs-Pakete; ob die Action Server mitinstalliert, gehört
zur selben Entscheidung.

---

## 7. Entschiedene Fragen

Am 2026-10-21 beantwortet; die Begründungen stehen in der CLAUDE.md unter
„Entscheidungen“.

| Frage | Antwort |
|---|---|
| Q1 – Zielversion und Plattformen | Neueste stabile Emacs-Version, nur macOS. |
| Q2 – Reproduzierbarkeit über Rechner hinweg | Wichtig → elpaca mit Lockdatei statt package.el. |
| Q3 – Zielbild (`modules/`, `lisp/`, `etc/`/`var/`, Präfixe `init-`/`jtk-`) | Passt. |
| Q4 – `simple-bookmarks`, `web-mode-edit-element` | Eigene Pakete mit eigenem Repo, womöglich veraltet → Bezug aus dem Repo, Review wie Fremdpakete. |
| Q5 – Prüfskript unter `scripts/` und GitHub-Action | Beides freigegeben → Phase 1, Schritt 1.0. |
| Q6 – Fehler B1–B7 vorziehen? | Nein, im Review des jeweiligen Pakets. |
