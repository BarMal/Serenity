# Notice strip mock-ups (#2570)

Screenshots only, rendered through the real Skia renderer (GUI, 120x34 cells at 2x) by `NoticeStripPrototypeSpec` on the prototype branch `proto/notice-strip-2570`. Nothing here is merged. The text area shows two open buffers; the tab bar and status line are not on in this scenario, so what a strip covers there is described in the #2570 comment, not shown.

File names are `strip-<top|bottom>-<dark|light>-<scenario>.png`.

| Scenario | Shows |
|---|---|
| `a-info` | A plain info notice, one row of text |
| `b-warning` | A warning notice |
| `b-error` | An error notice with its hint line |
| `c-question` | A question with three choices, not focused: choices inline, hint `F6 to answer` |
| `d-question-focused` | The same question focused: first choice highlighted in brackets and accent, hint `left/right choose, enter confirm, esc dismiss` |
| `e-two-notices` | A warning and an error at once: separate full-width strips stacked inward from the edge, newest nearest the edge |
| `f-long-message` | A long warning wrapping onto three rows (wrap width is counted in cells, so lines end a little short in the proportional font) |
| `corner-dark-question.png` | Today's corner rectangle with the same question, for comparison |

The F6 hint and the focused look come from #2828, which is not in this prototype's base; the strip draws them itself so the focused state can be seen. Light theme versions of every frame are included.
