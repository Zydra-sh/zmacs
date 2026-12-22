# zmacs

Your notes, your week and your inbox as Emacs views that look like the rest of your desktop. Agent jobs that live in plain Org files. And the same look for the Emacs you already use, if you want it.

zmacs is the Emacs side of ZPKM, [Zydra](https://zydra.sh)'s notes and planning layer. Zydra opens Notes, Calendar and Inbox as windows of their own. They all run on one Emacs daemon, with the desktop's colours and a header row that shows each view's keys. Outside Zydra the same views run in any truecolor terminal.

![Notes and Calendar side by side on a Zydra desktop, dark theme](docs/views-in-zydra-dark.png)

## What's in it

- **The views** (`zpkm-emacs`). Notes, Calendar, Inbox and Brain over a folder of [Denote](https://protesilaos.com/emacs/denote) notes in `~/notes`. Each view is a terminal frame of one daemon, so a note you edit in one window is already saved when another window reads it.
- **Agent jobs.** An Org heading tagged `:agent:` is a job. Its body is the prompt, and its `SCHEDULED:` time (repeaters included) says when it runs. Zydra's agent host reads the jobs and runs them, after you approve each one.
- **The look for your own Emacs** (`zydra-layer`). The theme, the header row, a week grid for your agenda and a note list with a reading pane, in your own config. Off until you turn it on, in four parts you can pick from, and off again gives back the themes and header rows it found.

## Before and after

These shots come from an everyday Emacs 31 config with doom-one, org-modern, valign, meow and breadcrumb, run in a sandbox with sample notes. In each picture the before window is at the top left and the after window sits over it at the bottom right.

Your agenda as a week grid (`M-x zydra-layer-week`, or `z` in the agenda dispatcher). Chips are as tall as the event, repeats show on every day they fall on, and today's column has a line at the current time.

![Before: org-agenda as a list. After: the same week as a grid with time rows, a line at the current time and the view's keys in a header row (GUI)](docs/look-week-gui.png)

Your Denote folder as a note list (`M-x zydra-layer-notes`). Titles instead of file names, tags in the accent colour, newest first. From 120 columns wide a reading pane shows the note at point, along with the notes that link to it.

![Before: the notes folder in Dired, file names only. After: the note list with titles, tags, dates and a reading pane (GUI)](docs/look-notes-gui.png)

The same in a terminal (`emacs -nw`):

![Before: org-agenda in a terminal. After: the week grid in a terminal](docs/look-week-terminal.png)

A note through the daemon in a terminal. Before, the frame had 256 colours. The layer starts the daemon with `COLORTERM=truecolor`, so the frame gets the theme's exact colours:

![A note in emacsclient -t. Before: 256 colours, a dark blue background. After: truecolor, the theme's own colours and a header row with the keys](docs/look-note-terminal.png)

Light, from your own palette (`M-x zydra-layer-toggle-variant`):

![The week grid and, over it, the note list with its reading pane, both in Light](docs/look-light-gui.png)

Zydra's own palette instead of yours, Dark and Light (`M-x zydra-layer-toggle-palette`):

![The week grid in Zydra's palette, Dark at the top left and Light over it at the bottom right](docs/look-zydra-palette-gui.png)

## Install

zmacs is a Nix flake. Its nixpkgs is pinned to the one Zydra builds its desktop image with.

```nix
# flake.nix
inputs.zmacs.url = "github:Zydra-sh/zmacs";
```

Outputs:

| Output | What it is |
| --- | --- |
| `packages.<system>.zpkm-emacs` (also `default`) | The views: `zydra-emacs-view`, `zydra-emacs-daemon`, `zydra-jobs-export` and the byte-compiled elisp |
| `packages.<system>.emacs` | The Emacs the views run on: emacs-nox 30 with Denote, without native compilation |
| `packages.<system>.zydra-layer` | The look, as an Emacs package |
| `homeManagerModules.default` | `programs.zmacs` and `programs.zmacs.look` |
| `nixosModules.default` | `programs.zmacs` for every user |
| `overlays.default` | `pkgs.zpkm-emacs`, and `zydra-layer` in every Emacs package set |
| `checks.<system>.zpkm-emacs` | ERT for the views, jobs, notes and context, then a PTY smoke of the daemon and each view |
| `checks.<system>.zydra-layer` | The layer byte-compiled with warnings as errors, then its ERT |
| `lib.zmacs` | `import ./nix/zmacs.nix`, for building with your own `pkgs` |

### home-manager

```nix
{
  imports = [ inputs.zmacs.homeManagerModules.default ];

  # The views on PATH.
  programs.zmacs.enable = true;

  # The look in your own Emacs (needs programs.emacs.enable).
  programs.zmacs.look.enable = true;
}
```

The look's options, with their defaults:

```nix
programs.zmacs.look = {
  parts = [ "theme" "header" "agenda" "notes" ];  # any of the four
  palette = "own";             # "own" or "zydra"
  ownPalette = { };            # { bg = "#282c34"; fg = "#bbc2cf"; accent = "#a9a1e1"; ... }; Doom One's where missing
  variant = "dark";            # or "light"
  truecolorTerminal = true;    # services.emacs starts with COLORTERM=truecolor
};
```

### NixOS

```nix
{
  imports = [ inputs.zmacs.nixosModules.default ];
  programs.zmacs.enable = true;
}
```

This installs the views for every user. The look is per user, so set it in home-manager.

### Your own Emacs package set

If you build Emacs yourself, for example with `emacsWithPackagesFromUsePackage`, add the overlay and take the package from the set:

```nix
nixpkgs.overlays = [ inputs.zmacs.overlays.default ];
# then, in your package list:
epkgs: [ epkgs.zydra-layer ]
```

```elisp
(use-package zydra-layer
  :demand t
  :config (zydra-layer-mode 1))
```

### Without Nix

The look is plain Emacs Lisp. It needs Emacs 29 or newer, Org, and Denote for the notes part:

```elisp
(add-to-list 'load-path "~/src/zmacs/layer")
(require 'zydra-layer)
(zydra-layer-mode 1)
```

The views need a few paths filled in at build time (Graphviz for Brain, the daemon's Emacs). `nix/zmacs.nix` lists every step, so you can follow it by hand if you don't use Nix.

## The views

Run one in a terminal: `zydra-emacs-view notes`, `zydra-emacs-view calendar` or `zydra-emacs-view inbox`. `zydra-emacs-view note 20261221T101500` opens one note by its Denote identifier. If no daemon answers, the command starts one (server name `zydra`) and waits for it.

| View | What it shows | Keys |
| --- | --- | --- |
| Notes | The notes in `~/notes`, newest first, by title, with a reading pane from 120 columns | `Enter` open, `↑`/`↓` or `n`/`p` move, `g` refresh |
| Calendar | This week of the notes folder's Org files, days in columns, in half-hour rows | `j` new agent job, `Enter` open, `d` day, `w` week, `.` today, `f`/`b` forward and back, `Tab` next entry, `g` refresh |
| Inbox | `~/notes/inbox.org`, one card per entry | `Enter` open the entry or the link under the cursor, `Tab`/`Shift+Tab` next and previous, `g` refresh |
| Brain | The notes and their `denote:` links as a picture, drawn with Graphviz in the theme's colours | Zydra shows it in an image window |

![Brain: notes and the links between them](docs/brain-dark.png)

Everywhere in the views, the keys are the ones a normal editor has. Nothing uses Meta, because Zydra owns the Alt chords:

| Key | Does |
| --- | --- |
| `Ctrl+C` `Ctrl+X` `Ctrl+V` | Copy, cut, paste (on a selection) |
| `Ctrl+Z` `Ctrl+Y` | Undo, redo |
| `Ctrl+S` | Save. Files also save themselves after a second |
| `Ctrl+F` | Find, and again for the next match |
| `Ctrl+N` `Ctrl+O` | New note, open a note |
| `Ctrl+K` | Commands, searched by name |
| `Ctrl+W` | Close this window |
| `Esc` | Back out of a prompt, a selection or a note |

### Your config

The daemon loads the views, then zmacs's config, then `~/.config/zydra/emacs/init.el`. If you create `~/.config/zydra/emacs/own-config`, the daemon loads that file instead of both, so `(load "~/.emacs.d/init.el")` in it brings your usual setup. The views still work either way.

If your file signals an error, the daemon starts again without it. The error shows up as an entry in your Inbox.

## Agent jobs and Zydra

A job is an Org heading tagged `:agent:` in an `.org` file directly in `~/notes`:

```org
* TODO Morning mail digest                                :agent:email:
  SCHEDULED: <2026-12-22 Tue 08:00 +1d>
  :PROPERTIES:
  :AGENT:    claude
  :END:
  Read yesterday's mail and put a short digest in my inbox.
```

In Calendar, `j` writes one for you. The job shows up on every day it runs, with a mark on the days it already ran.

On a Zydra desktop, the parts connect like this:

- **Reading jobs.** Zydra's agent host runs `zydra-jobs-export ~/notes FROM TO`. That is `emacs --batch -Q` with only zmacs's elisp, so Org itself decides what a repeater means. It prints the jobs as JSON. Files are read into buffers that visit nothing, so no file-local variables, no Babel and no diary sexps run.
- **Writing notes.** While the daemon runs, it is the only writer of `~/notes`. Agents add notes and entries through `zydra-note-create`, `zydra-note-append`, `zydra-org-add-entry` and `zydra-org-reschedule`. Each takes one JSON string and answers one, so an open buffer never fights a write from outside.
- **Context.** When you press Enter in Zydra's prompt box over a view, the desktop asks `zydra-context` what that frame shows: the file, the mode, the line and the selected text. The agent gets that with your question.
- **Windows.** On the cloud desktop the daemon runs in a terminal's sandbox and the views open from the launcher. Enter on a note opens it in a window of its own. The local desktop (the `zydra` client) lists Notes, Calendar and Inbox in its launcher when `zydra-emacs-view` is on PATH.

You don't need Zydra to use zmacs. Without it, the views run in your terminal, the jobs are plain Org headings, and the look is an Emacs minor mode.

## Layout

```
lisp/      the views, notes, jobs, context, look and daemon (zydra-*.el)
layer/     the look for your own Emacs (zydra-layer*.el)
scripts/   zydra-emacs-daemon, zydra-emacs-view, zydra-jobs-export
tests/     ERT for both, and the PTY smoke (zydra-smoke.py)
nix/       zmacs.nix, layer.nix, the modules and the overlay
docs/      the screenshots
```

Run the tests with `nix flake check`. The smoke starts the daemon, opens each view in `emacsclient -t` on a pty, presses keys and reads the screen back with pyte.

## Names

- **zmacs** is the distribution, meaning this repository.
- **zpkm-emacs** is the package with the views. Zydra's desktop image and its tests already use that name.
- **zydra-layer** is the package with the look for your own Emacs. It isn't called `zydra-look` because that name belongs to the views' colour code (`lisp/zydra-look.el`).

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
