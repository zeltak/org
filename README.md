# org

A personal [Org mode](https://orgmode.org) notes directory, used with Emacs as an agenda,
knowledge base and research notebook. It is a collection of `.org` files plus the R, SAS,
MATLAB and Python scripts kept alongside the research-project notes. It is not software and has
no build step. Last updated in 2016; kept as an archive.

## Layout

| Path | Contents |
| --- | --- |
| `agenda/` | Agenda files: TODO lists, research and grant tasks, university, meetings, home, travel, food/recipes, downloads. |
| `archive/` | `*.org_archive` files that Org's archive command moved finished entries into. |
| `refile.org`, `links.org` | Capture inbox and temporary links, refiled into other files later. |
| `PIM/` | Contacts and calendar-sync stubs used by Org capture/agenda. |
| `Tech/` | Technical notes: Emacs, Linux, Android, hardware, graphics, Kodi/XBMC. |
| `help/` | Keybinding cheat sheets (Emacs/Org, git, i3, sxhkd, tmux, zsh, ArcGIS) and workflow notes. |
| `web/` | Web bookmarks in Org format. |
| `export/` | A copy of the Org manual (8.3) in Org format. |
| `Uni/Guides/` | Reference notes on research methods and tools: R, SAS, SPSS, MATLAB, Python, ArcGIS, QGIS, spatial statistics, epidemiology, satellite data, academic writing, journals. |
| `Uni/Courses/` | Course notes and lecture material (statistics in R, QGIS, regression, epidemiology and others). |
| `Uni/Projects/` | One Org file per research project (air-pollution and temperature exposure modelling from satellite data, health-outcome studies), recording data sources and code run order. |
| `Uni/Projects/code/` | The analysis code for those projects (`P0xx.*` folders, mostly R and SAS, some MATLAB/Python), plus snippet folders (`$Rsnips`, `C00*`). |
| `Uni/papers/` | Bibliography files (BibTeX/BibLaTeX), paper metadata, reading notes and templates. |
| `Uni/mypapers.org/` | One note file per published paper. |
| `Uni/CV/`, `Uni/letters/` | CV source and letter templates. |

`.gitignore` excludes generated/export files (HTML, PDF, LaTeX, Office documents, images, logs).

## Usage

The matching Emacs configuration (`zeltak/.emacs.d`) expects this repository at `~/org/files/`:

```sh
git clone https://github.com/zeltak/org ~/org/files
```

That configuration sets `org-directory` to `~/org/files/`, uses `agenda/` as the agenda
directory, and archives into `archive/%s_archive`. With a different Emacs setup, point
`org-directory` and `org-agenda-files` at wherever you cloned it. The scripts under
`Uni/Projects/code/` reference the original data locations and are not runnable as-is.
