# Raster-window carets: Java2D fill (before) and Skia tile (after)

Images for #2862 (#2660, Java2D removal, PR 1). Each caret is drawn over a `#1e1e2e` frame in `#f5e0dc`, in a
24 x 34 logical-pixel cell, at scales 1 and 2. `before` is master's Java2D fill (`fillRect`, or an anti-aliased `Path2D`
for a styled caret); `after` is the PR: Skia's caret ink, the same the GPU layer draws, in a tile laid over the frame.

- `contact-sheet-scale1.png`, `contact-sheet-scale2.png`: one row per style (plain, italic, bold, underline,
  strikethrough, shadow, italic + shadow), before on the left, after on the right, enlarged 8x without smoothing.
- `caret-<style>-scale<n>-<before|after>.png`: the same cells at their real size.

Pixel differences, before against after:

| Style | Scale 1 | Scale 2 |
|---|---|---|
| plain, bold, underline, strikethrough, shadow | none | none |
| italic | 40 of 816 pixels, at most 5/255 per channel | 80 of 3264, at most 5/255 |
| italic + shadow | 57 of 816, at most 5/255 | 114 of 3264, at most 5/255 |

The differing pixels are all on the slanted edges, where the two rasterisers' anti-aliasing coverage differs.
