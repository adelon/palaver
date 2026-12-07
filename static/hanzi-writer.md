# Hanzi Writer

Writing practice uses [Hanzi Writer](https://github.com/chanind/hanzi-writer)
3.7.3 with a small local patch, and stroke data from
[hanzi-writer-data](https://github.com/chanind/hanzi-writer-data).

- [hanzi-writer.js](hanzi-writer.js) is `dist/hanzi-writer.js` from the
  [v3.7.3 release](https://github.com/chanind/hanzi-writer/tree/v3.7.3), with
  the patch described below. License: [MIT](licenses/hanzi-writer-MIT.txt).
- [hanzi-phrasebook.json](hanzi-phrasebook.json) holds the stroke data for the
  12 characters 你好再见谢不客气请问对起. They are copied unchanged from `data/`
  in hanzi-writer-data at commit
  [`68d10a4`](https://github.com/chanind/hanzi-writer-data/tree/68d10a4b21150cae5e1ebbd223eed289cf32d90c)
  and combined into one object keyed by character. License:
  [Arphic Public License](licenses/hanzi-writer-data-ARPHIC.txt).

## Local patch

Upstream Hanzi Writer can't be torn down. It leaves `mouseup` and `touchend`
listeners on `document`, and a pending character load still calls its
callbacks after the writer's element is gone. The patch adds `HanziWriter.destroy()`
to clean up a discarded writer.

- It removes all of the writer's mouse and touch listeners, including those on
  `document`.
- It cancels the quiz and running animations and removes the renderer.
- It stops a pending character load. Its success and error callbacks don't run,
  and its promise resolves to `undefined`.

After the first call, calling `destroy()` again does nothing, and neither do
`setCharacter`, `updateDimensions` or queued operations. Stroke matching,
tolerances and input handling are unchanged.
