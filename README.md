# chRistmas-tRee

Generates a fancy rotating Christmas tree animation (GIF) with twinkling lights using R.

## Requirements

- R (tested with R 4.4.x)
- Packages: `ggplot2`, `dplyr`, `tibble`, `scales`, `gganimate`, `gifski`

The script will auto-install missing packages by default (disable with `--no-install`).

## Usage

Render a GIF with defaults:

```bash
Rscript fancy_christmas_tree.R
```

Customize output + quality:

```bash
Rscript fancy_christmas_tree.R --out=christmas_tree.gif --frames=180 --fps=30 --width=900 --height=900 --dpi=150
```

## Useful Options

- `--out=FILE` output GIF path (default: `christmas_tree.gif`)
- `--frames=N` number of frames (default: `140`)
- `--fps=N` frames per second (default: `30`)
- `--width=N`, `--height=N`, `--dpi=N` render size/quality
- `--seed=N` random seed
- `--no-install` don’t install packages automatically
- `--tree-height=NUM` taller/shorter tree (default: `1.85`)
- `--tree-radius=NUM` wider/narrower tree (default: `1.08`)
- `--trunk-height=NUM` trunk height (default: `0.34`)
- `--star-offset=NUM` star height above tree (default: `0.11`)
