# elm-notebook

A **Jupyter-style notebook for exploring data in real Elm**, in the browser — built on the
[elm-lang](https://github.com/tunguski/elm-lang) compiler.

Live site: **https://tunguski.github.io/elm-notebook/**

The site is a **workspace** of notebooks — create / name / open / search / copy / delete them,
set who can read or edit each one (owners & readers, users or groups, private / public), comment on
cells in threads, import data from a URL, run SQL (with a database backend) and export any step to
CSV / JSON / Excel. All of that comes from the reusable
[elm-workspace](https://github.com/tunguski/elm-workspace) library (a declared source dependency
in `elm.vendored.json`); this repo supplies the **notebook** document — its kernel, cells and
editor.

A notebook is an ordered list of **cells**. A cell is either *Markdown* (prose) or *Code* — one
Elm expression the **kernel** evaluates. The kernel is stateful: a `name = expr` cell publishes
`name` to every later cell, and `_` is the most recent result. The language is **real Elm**, run
by the [`elm-in-elm` interpreter](https://github.com/tunguski/elm-editor) reused from elm-editor
— so cells have the full `List` / `String` /
`Dict` / `Maybe` libraries, records and `.field` access, `case`, tuples and lambdas. As you go,
the app reads your last result and **suggests concrete next steps**.

```elm
people =
    [ { name = "Ada",   dept = "Eng",    salary = 95 }
    , { name = "Grace", dept = "Eng",    salary = 110 }
    , { name = "Lin",   dept = "Design", salary = 80 }
    ]

List.filter (\r -> r.salary > 90) people     -- a table, rendered as a grid
mean (List.map (\r -> r.salary) people)       -- 92.5
groupBy (\r -> r.dept) people                 -- nested table: one group per dept
```

## Features

- **A workspace of notebooks** — many notebooks managed in one place (create, name, open, search,
  copy, delete), each persisted to the browser. Sharing & **permissions** (owners / readers, users
  or groups, private / public), threaded **comments** on cells (with markers and a show / hide
  toggle), **URL import** (JSON / CSV), gated **SQL** queries, and **export** of any step to CSV /
  JSON (Excel with a backend) — all from the shared
  [elm-workspace](https://github.com/tunguski/elm-workspace) component.
- **Real Elm cells** — code cells run genuine Elm (full `List`/`String`/`Dict`/`Maybe`, records,
  `case`, tuples, lambdas) via the reused interpreter, with a stateful kernel and `_` for the
  last result.
- **Live syntax highlighting**, **code completion**, and auto-growing editors (the `CodeEditor`
  from elm-editor); **Shift/Ctrl/Cmd+Enter** runs a cell, and failing cells get **smart error
  hints** ("did you mean …?").
- **Rich output** — scalars, records, nested tables (recursively), 2-D grids, a **chart
  toggle** (Bar / Line / Scatter) on any chartable result drawn by the sister
  [elm-svg](https://github.com/tunguski/elm-svg) library, plus column **heat-map** shading and
  inline **sparklines**.
- **Interactive input widgets** — slider / number / text / checkbox cells that bind a name and
  re-run the notebook live (ipywidgets-style parameters).
- **Data tools over a table** — per-column **profiling**, a **correlation matrix**, **pivots**,
  group-and-aggregate and filtering.
- **Suggested next steps**, one-click **guided lessons** and starter **templates**, a searchable
  **function reference**, plus a **variables inspector** listing every binding (type + preview).
- **CSV / TSV & JSON import** — paste a spreadsheet or JSON export and it becomes a real `List`
  of records.
- **Summary stats and more** — `describe` / `median` / `stdev`, correlation, least-squares
  `linfit` / `predict`, quantiles and group-and-aggregate in the prelude.
- **Presentation mode** — the notebook re-read as a **slide deck** (a slide per top-level
  heading), with a sidebar **outline / overview** for navigation and inline `$…$` **math** in
  Markdown cells.
- **Share by link** and **autosave** — the notebook serialises into a URL-safe token, and also
  persists to the browser's local storage and restores on return.
- **Localised UI** — the editor chrome is driven by a typed translation record.

## Why reuse the interpreter

Rather than ship a toy language, elm-notebook **reuses the real Elm interpreter** that powers
[elm-editor](https://github.com/tunguski/elm-editor) (`Lexer` → `Parser` → `Eval`, written in
Elm) — declared as a source dependency in `elm.vendored.json` and resolved by the compiler at
build time. The notebook therefore teaches *genuine, portable Elm*, and gets the whole standard
library for free. The main addition is a **prelude**
([`Notebook.Prelude`](src/Notebook/Prelude.elm)) of data-exploration helpers written in plain Elm
and loaded as the base scope — summary stats (`mean` / `median` / `stdev` / `describe`),
correlation and a least-squares `linfit` / `predict`, `quantile` / `percentile`, group-and-
aggregate (`groupBy` / `countBy` / `summarize`), and date / text conveniences.

The same [`CodeEditor`](https://github.com/tunguski/elm-editor) + `Highlight` (from elm-editor)
give every cell live syntax highlighting and an auto-growing editor (transparent `<textarea>`
over a highlighted `<pre>`).

## The processing model (mirrors Jupyter)

| Jupyter             | elm-notebook                                           |
| ------------------- | ------------------------------------------------------ |
| Notebook (`.ipynb`) | `Notebook.Doc` — ordered cells + a kernel              |
| Cell (md / code)    | `Notebook.Cell` — `Markdown` or `Code`, with output    |
| Kernel (Python)     | `Notebook.Kernel` — `Lang.Globals` + execution count   |
| `In [n]` / `Out [n]`| execution count threaded per cell                      |
| Rich display        | `Notebook.View` — scalars, records, nested tables, 2-D grids |

**Run all** re-executes the whole notebook from a fresh kernel, and per-cell **Run** re-runs
every cell above first — so outputs are always a reproducible function of the source, with no
hidden out-of-order state.

## Architecture

- **`elm.vendored.json`** — declared source dependencies the compiler resolves at build time:
  the elm-in-elm interpreter + `CodeEditor` / `Highlight` from
  [elm-editor](https://github.com/tunguski/elm-editor), the workspace shell from
  [elm-workspace](https://github.com/tunguski/elm-workspace), and the chart primitives from
  [elm-svg](https://github.com/tunguski/elm-svg). (These were formerly hand-copied under
  `vendor/`; the local forks were upstreamed and this now tracks upstream.)
- **`Notebook.Prelude`** — data-exploration helpers in real Elm (stats, correlation, `linfit`,
  `quantile`, `groupBy` / `summarize`, date / text helpers), the base global scope.
- **`Notebook.Value`** — display & introspection helpers over `Lang.Value` (safe equality,
  table / 2-D detection, formatting).
- **`Notebook.Cell` / `Notebook.Kernel` / `Notebook.Doc`** — the cell, the stateful kernel
  (expression-first detection of bindings), and the document with its editing / running ops.
  `Notebook.Deps` derives cell-to-cell dependencies for reactive execution.
- **`Notebook.Suggest` / `Notebook.Templates` / `Notebook.Reference`** — guided **lessons**,
  context-aware **next-step suggestions**, starter-notebook **templates**, and a searchable
  **function reference**. `Notebook.Complete` powers in-cell code completion; `Notebook.Hint`
  turns interpreter errors into "did you mean …?" help.
- **`Notebook.Profile` / `Notebook.Correlation` / `Notebook.Pivot` / `Notebook.GroupBy` /
  `Notebook.Filter`** — data-tool passes over a table: per-column profiling, a correlation
  matrix, pivots, group-and-aggregate and filtering.
- **`Notebook.Chart` / `Notebook.Heatmap` / `Notebook.Sparkline`** — chartable-result detection
  (drawn via elm-svg), column heat-map shading, and inline sparklines.
- **`Notebook.View` / `Notebook.Outline` / `Notebook.Overview` / `Notebook.Slides` /
  `Notebook.Math`** — highlighted editors and recursive table rendering, sidebar outline /
  overview navigation, a presentation (slide-deck) mode, and inline `$…$` math in Markdown.
- **`Notebook.Csv` / `Notebook.Import` / `Notebook.Export` / `Notebook.Serialize` /
  `Notebook.Share`** — CSV/TSV and JSON import, export of any step to the workspace `Table`,
  notebook (de)serialisation and share-by-link.
- **`Notebook.Workspace` / `Notebook.I18n`** — the elm-workspace adapter (this notebook as a
  workspace document) and typed UI translations for the editor chrome.
- **`Main`** — the `Browser.element` site.

## Develop

With this repo checked out next to a built [`elm-lang`](https://github.com/tunguski/elm-lang)
(so `../../elm.sh` exists):

```sh
ELM=../../elm.sh ./test.sh     # run the headless test suite (the kernel is pure)
ELM=../../elm.sh ./build.sh    # compile the site → build/elm-notebook.html (self-contained)
```

`.github/workflows/pages.yml` runs the same steps in CI — build the compiler, run the tests
(rendered to a report), compile the site — and deploys to GitHub Pages, gated on the tests
passing.

Part of the [elm-lang](https://github.com/tunguski/elm-lang) ecosystem.
