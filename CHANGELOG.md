# Changelog

## 0.1.3.0

- Render programs can write one file per page into the new `RENDER_PAGES` directory. Each page goes
  out as its own `OutputFile`, in page order, diffed against the same page of the last render when
  the page count is unchanged. The one-shot `render` command writes `out-1.svg`, `out-2.svg`, ….

## 0.1.2.0

- A forward locate answers with every box the source position covers, one line each. Outputs carry
  them as `positions` (replacing `position`, and left out when there are none), and
  `codedown.render.locate` returns a list.

## 0.1.1.0

- `--locate EXE` names an optional program that maps source positions to places in the output and
  back. Each output that answers an edit carries where the edit landed (`position`), and
  `codedown.render.locate` / `codedown.render.sourceAt` answer the same queries on request.

## 0.1.0.0

- First release. A language server that renders a document from the buffers the client sends and
  streams the result back as xdelta3 diffs: `codedown.render.start/stop/rebuild/setPaused/resync`
  with `codedown/render/status`, `output` and `log` notifications.
- `--render EXE`, and optionally `--settle EXE`, name the programs that render. They run in the
  document's directory with the task's layout and options in `RENDER_*` variables, write
  `RENDER_OUTPUT`, and may list what they read in `RENDER_DEPS`.
- An edit gets a quick render once edits pause for the debounce period, and the settle pass follows
  once they stay quiet for longer. An output identical to the last one is not sent, and renders
  stamp a fixed per-task `SOURCE_DATE_EPOCH` so unchanged input gives unchanged bytes.
- A rebuild request renders only when some on-disk dependency's content changed.
