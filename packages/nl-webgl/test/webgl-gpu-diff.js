// How a picture drawn by a GPU may differ from the browser's.  A channel may
// differ by at most 3, except next to an edge: there the GPU's pixel is
// explained when the browser's 3x3 neighbourhood is not uniform within 3 and
// every channel lies within 8 of the range that neighbourhood spans (a pixel
// of the other side of the edge, or a mix of both sides).  Every other
// differing pixel is unexplained and fails.
'use strict';
exports.gpuPixels = (want, got, width, height) => {
  let edge = 0;
  let unexplained = 0;
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const p = y * width + x;
      if (![0, 1, 2, 3].some((c) => Math.abs(want[4 * p + c] - got[4 * p + c]) > 3)) continue;
      let flat = true;
      let within = true;
      for (let c = 0; c < 4; c++) {
        let low = 255;
        let high = 0;
        for (let v = Math.max(0, y - 1); v <= Math.min(height - 1, y + 1); v++) {
          for (let u = Math.max(0, x - 1); u <= Math.min(width - 1, x + 1); u++) {
            low = Math.min(low, want[4 * (v * width + u) + c]);
            high = Math.max(high, want[4 * (v * width + u) + c]);
          }
        }
        if (high - low > 3) flat = false;
        if (got[4 * p + c] < low - 8 || got[4 * p + c] > high + 8) within = false;
      }
      if (!flat && within) edge++; else unexplained++;
    }
  }
  return { unexplained, edge };
};
