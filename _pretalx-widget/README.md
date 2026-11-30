# WOMBAT pretalx schedule widget

A fork of the public schedule widget from
[pretalx](https://github.com/pretalx/pretalx) (`src/pretalx/frontend/schedule`
and `src/pretalx/frontend/shared`, upstream commit `d06a64cd`, Apache-2.0 – see
`LICENSE`). It is built into the `pretalx-schedule` Quarto extension in
`../_extensions/pretalx-schedule/`, which is what the site actually uses.

## Changes from upstream

- **Single column for sequential sessions** (`src/layout.js`,
  `GridScheduleWrapper.vue`, `GridSchedule.vue`): stretches of time where
  sessions run in parallel keep the one-column-per-room grid; stretches where
  only one session runs at a time are shown in one column, split into
  run-length chunks of consecutive sessions in the same room with the room
  shown above each chunk.
- **Slide link buttons** (`SessionLinks.vue`, `Session.vue`,
  `SessionModal.vue`, `App.vue`): optional PDF / HTML slide buttons at the end
  of each session card and directly under the title in the session pop-up,
  driven by a `slides` JSON attribute that the Quarto shortcode fills from
  page metadata.
- Built only as the embeddable web component (`onHomeServer` is always false).

## Rebuilding

The site doesn't need Node to render, because the built
`pretalx-schedule.min.js` is committed. After changing anything here, run:

```sh
cd _pretalx-widget
npm install
npm run build   # writes ../_extensions/pretalx-schedule/pretalx-schedule.min.js
```

The directory name starts with `_` so Quarto ignores it when rendering.
