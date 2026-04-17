// Integration tests for the raw JS FFI impls in src/Chartjs/FFI.js, run
// against a real Chart.js instance inside JSDOM with a mocked 2D context.
// Covers the bindings that the PureScript smoke test can't verify: it
// catches typos like `chart.renderr()` or wrong arg orders — anything that
// would only surface at runtime in a browser.
//
// Run: bunx spago build && bun test test/integration/
//
// Must be run after spago has compiled the library at least once, since
// FFI.js imports chart.js/auto via ESM (and this test imports it directly).

import { test, expect, beforeAll, beforeEach, afterEach } from "bun:test";
import "./setup.js";
import { makeCanvas, minimalBarConfig } from "./setup.js";
import * as FFI from "../../src/Chartjs/FFI.js";

let chart;
let canvas;

beforeEach(() => {
  canvas = makeCanvas();
  chart = FFI.createChartImpl(canvas, minimalBarConfig());
});

afterEach(() => {
  if (chart) {
    FFI.destroyChartImpl(chart);
    chart = null;
  }
  if (canvas && canvas.parentNode) {
    canvas.parentNode.removeChild(canvas);
  }
});

// ============================================================================
// Phase 1 FFI bindings (commit ee7a83b) — covered here too so a future
// typo is caught regardless of which commit introduced it.
// ============================================================================

test("createChartImpl returns a Chart instance", () => {
  expect(chart).toBeDefined();
  expect(typeof chart.update).toBe("function");
  expect(typeof chart.destroy).toBe("function");
});

test("updateChartImpl mutates chart.data and calls update", () => {
  const newConfig = minimalBarConfig();
  newConfig.data.datasets[0].data = [10, 20];
  FFI.updateChartImpl(chart, newConfig, null);
  expect(chart.data.datasets[0].data).toEqual([10, 20]);
});

test("updateChartImpl with mode null passes undefined to chart.update", () => {
  let capturedMode = "uncalled";
  const origUpdate = chart.update.bind(chart);
  chart.update = (m) => {
    capturedMode = m;
    return origUpdate(m);
  };
  FFI.updateChartImpl(chart, minimalBarConfig(), null);
  expect(capturedMode).toBeUndefined();
});

test("updateChartImpl with mode \"none\" passes that string through", () => {
  let capturedMode = "uncalled";
  chart.update = (m) => {
    capturedMode = m;
  };
  FFI.updateChartImpl(chart, minimalBarConfig(), "none");
  expect(capturedMode).toBe("none");
});

test("stopChartImpl returns the same chart instance (chainable)", () => {
  const result = FFI.stopChartImpl(chart);
  expect(result).toBe(chart);
});

test("toBase64ImageImpl returns a data URL string", () => {
  const result = FFI.toBase64ImageImpl(chart, null, null);
  expect(typeof result).toBe("string");
  expect(result.startsWith("data:image/")).toBe(true);
});

test("toBase64ImageImpl passes type and quality through when non-null", () => {
  let capturedType, capturedQuality;
  chart.toBase64Image = (t, q) => {
    capturedType = t;
    capturedQuality = q;
    return "data:image/jpeg;base64,";
  };
  FFI.toBase64ImageImpl(chart, "image/jpeg", 0.8);
  expect(capturedType).toBe("image/jpeg");
  expect(capturedQuality).toBe(0.8);
});

test("toBase64ImageImpl converts null args to undefined", () => {
  let capturedType = "unset";
  let capturedQuality = "unset";
  chart.toBase64Image = (t, q) => {
    capturedType = t;
    capturedQuality = q;
    return "";
  };
  FFI.toBase64ImageImpl(chart, null, null);
  expect(capturedType).toBeUndefined();
  expect(capturedQuality).toBeUndefined();
});

test("setDatasetVisibilityImpl + isDatasetVisibleImpl round-trip", () => {
  expect(FFI.isDatasetVisibleImpl(chart, 0)).toBe(true);
  FFI.setDatasetVisibilityImpl(chart, 0, false);
  // Note: using chart.update directly, not updateChartImpl — the FFI's
  // updateChartImpl replaces chart.data wholesale, which rebuilds internal
  // ChartMeta and loses the visibility flag set via setDatasetVisibility.
  // That behavior is intentional (config is the source of truth) but
  // confounds this specific test. Consumers who need visibility to persist
  // across config swaps must set `hidden` in the dataset config itself.
  chart.update("none");
  expect(FFI.isDatasetVisibleImpl(chart, 0)).toBe(false);
});

test("hideImpl with dataIndex null hides the whole dataset", () => {
  let captured = "uncalled";
  chart.hide = (idx, dIdx) => {
    captured = [idx, dIdx];
  };
  FFI.hideImpl(chart, 0, null);
  expect(captured).toEqual([0, undefined]);
});

test("hideImpl with dataIndex passes the index through", () => {
  let captured = "uncalled";
  chart.hide = (idx, dIdx) => {
    captured = [idx, dIdx];
  };
  FFI.hideImpl(chart, 0, 1);
  expect(captured).toEqual([0, 1]);
});

test("showImpl with dataIndex null shows the whole dataset", () => {
  let captured = "uncalled";
  chart.show = (idx, dIdx) => {
    captured = [idx, dIdx];
  };
  FFI.showImpl(chart, 0, null);
  expect(captured).toEqual([0, undefined]);
});

// ============================================================================
// Phase 3 #15 FFI bindings (commit 7f48237) — the real reason this test
// suite exists.
// ============================================================================

test("renderChartImpl calls chart.render", () => {
  let called = false;
  chart.render = () => {
    called = true;
  };
  FFI.renderChartImpl(chart);
  expect(called).toBe(true);
});

test("resetChartImpl calls chart.reset", () => {
  let called = false;
  chart.reset = () => {
    called = true;
  };
  FFI.resetChartImpl(chart);
  expect(called).toBe(true);
});

test("resizeChartImpl with both args null calls resize with undefined/undefined", () => {
  let captured = "uncalled";
  chart.resize = (w, h) => {
    captured = [w, h];
  };
  FFI.resizeChartImpl(chart, null, null);
  expect(captured).toEqual([undefined, undefined]);
});

test("resizeChartImpl with numeric args passes them through", () => {
  let captured = "uncalled";
  chart.resize = (w, h) => {
    captured = [w, h];
  };
  FFI.resizeChartImpl(chart, 800, 600);
  expect(captured).toEqual([800, 600]);
});

test("resizeChartImpl with only width converts missing height to undefined", () => {
  let captured = "uncalled";
  chart.resize = (w, h) => {
    captured = [w, h];
  };
  FFI.resizeChartImpl(chart, 500, null);
  expect(captured).toEqual([500, undefined]);
});

test("clearChartImpl returns the chart instance (chainable)", () => {
  const result = FFI.clearChartImpl(chart);
  expect(result).toBe(chart);
});

test("clearChartImpl calls chart.clear", () => {
  let called = false;
  chart.clear = () => {
    called = true;
    return chart;
  };
  const result = FFI.clearChartImpl(chart);
  expect(called).toBe(true);
  expect(result).toBe(chart);
});

test("getDatasetMetaImpl returns the Chart.js ChartMeta object", () => {
  const meta = FFI.getDatasetMetaImpl(chart, 0);
  expect(meta).toBeDefined();
  // ChartMeta has documented public fields we can touch-check
  expect(meta.type).toBe("bar");
  expect(Array.isArray(meta.data)).toBe(true);
});

test("getDatasetMetaImpl passes the datasetIndex through", () => {
  let captured = "uncalled";
  chart.getDatasetMeta = (i) => {
    captured = i;
    return {};
  };
  FFI.getDatasetMetaImpl(chart, 3);
  expect(captured).toBe(3);
});

test("getElementsAtEventForModeImpl forwards all 4 trailing args to chart.getElementsAtEventForMode", () => {
  let captured = "uncalled";
  chart.getElementsAtEventForMode = (e, mode, options, useFinal) => {
    captured = { mode, options, useFinal, hasEvent: !!e };
    return [];
  };
  const fakeEvent = new window.MouseEvent("click", { clientX: 10, clientY: 20 });
  const opts = { axis: "x", intersect: true, includeInvisible: false };
  const result = FFI.getElementsAtEventForModeImpl(chart, fakeEvent, "nearest", opts, true);
  expect(Array.isArray(result)).toBe(true);
  expect(captured.hasEvent).toBe(true);
  expect(captured.mode).toBe("nearest");
  expect(captured.options).toEqual(opts);
  expect(captured.useFinal).toBe(true);
});

test("getElementsAtEventForModeImpl returns an array (empty for miss events)", () => {
  const fakeEvent = new window.MouseEvent("click", { clientX: -9999, clientY: -9999 });
  const result = FFI.getElementsAtEventForModeImpl(
    chart,
    fakeEvent,
    "point",
    { intersect: true },
    false,
  );
  expect(Array.isArray(result)).toBe(true);
});

// ============================================================================
// Overlay/callbacks path (createChartWithCallbacksImpl +
// updateChartWithCallbacksImpl). Not strictly part of #15, but since the
// harness is set up we might as well exercise the overlay merging with a
// real chart.
// ============================================================================

test("createChartWithCallbacksImpl patches onClick onto options", () => {
  const canvas2 = makeCanvas();
  let onClickFired = false;
  const overlays = {
    onClick: () => {
      onClickFired = true;
    },
  };
  const chart2 = FFI.createChartWithCallbacksImpl(
    canvas2,
    minimalBarConfig(),
    overlays,
  );
  expect(typeof chart2.options.onClick).toBe("function");
  chart2.options.onClick();
  expect(onClickFired).toBe(true);
  FFI.destroyChartImpl(chart2);
});

test("updateChartWithCallbacksImpl merges overlays into the new config", () => {
  let hoverFired = false;
  const overlays = {
    onHover: () => {
      hoverFired = true;
    },
  };
  FFI.updateChartWithCallbacksImpl(chart, minimalBarConfig(), overlays, "none");
  expect(typeof chart.options.onHover).toBe("function");
  chart.options.onHover();
  expect(hoverFired).toBe(true);
});

// ============================================================================
// Phase 4 #17 — image point style overlay path. A `PSImage` dataset field
// serializes to `null` in the JSON config and the overlay merge substitutes
// the live DOM reference back in. Exercised end-to-end here against a real
// JSDOM HTMLImageElement.
// ============================================================================

test("datasetOverlays with pointStyle patches the live image reference into chart.data.datasets[0]", () => {
  const canvas3 = makeCanvas();
  // JSDOM provides Image() (HTMLImageElement). Give it non-zero dimensions
  // so Chart.js doesn't treat it as zero-sized at draw time.
  const img = new window.Image();
  img.width = 32;
  img.height = 32;
  // Tag the object so we can identify it by reference.
  img._testTag = "pointStyle-image-ref";

  // Simulate what Chartjs.Config.pointStyleToJson + mergeOverlays would
  // produce: the JSON config has pointStyle: null for the image slot, and
  // the overlay patches the live reference on top.
  const cfg = minimalBarConfig();
  cfg.data.datasets[0].pointStyle = null; // JSON path (single PSImage)
  const overlays = {
    datasetOverlays: [{ pointStyle: img }],
  };
  const chart3 = FFI.createChartWithCallbacksImpl(canvas3, cfg, overlays);

  // Overlay merge must have replaced the null with the live reference.
  expect(chart3.data.datasets[0].pointStyle).toBe(img);
  expect(chart3.data.datasets[0].pointStyle._testTag).toBe("pointStyle-image-ref");

  FFI.destroyChartImpl(chart3);
});

test("datasetOverlays with mixed pointStyle array preserves per-point references", () => {
  const canvas4 = makeCanvas();
  const img = new window.Image();
  img.width = 16;
  img.height = 16;
  img._testTag = "mixed-image";

  // 3-element dataset with a PSImage at index 1
  const cfg = minimalBarConfig();
  cfg.data.labels = ["A", "B", "C"];
  cfg.data.datasets[0].data = [1, 2, 3];
  // JSON serialization leaves a null at the image slot
  cfg.data.datasets[0].pointStyle = ["circle", null, "star"];
  const overlays = {
    datasetOverlays: [{ pointStyle: ["circle", img, "star"] }],
  };
  const chart4 = FFI.createChartWithCallbacksImpl(canvas4, cfg, overlays);

  // The overlay's full array overwrites the JSON one wholesale.
  const patched = chart4.data.datasets[0].pointStyle;
  expect(Array.isArray(patched)).toBe(true);
  expect(patched.length).toBe(3);
  expect(patched[0]).toBe("circle");
  expect(patched[1]).toBe(img);
  expect(patched[1]._testTag).toBe("mixed-image");
  expect(patched[2]).toBe("star");

  FFI.destroyChartImpl(chart4);
});

test("datasetOverlays with pointStyle coexists with color overlays on the same dataset", () => {
  // Verify the merge is additive — a dataset with BOTH a gradient color
  // overlay AND an image point style overlay should end up with both
  // fields populated on the live dataset.
  const canvas5 = makeCanvas();
  const img = new window.Image();
  img.width = 24;
  img.height = 24;
  // Fake gradient — Object.assign will take it verbatim.
  const fakeGradient = { __type: "fake-gradient" };

  const cfg = minimalBarConfig();
  cfg.data.datasets[0].backgroundColor = null;
  cfg.data.datasets[0].pointStyle = null;

  const overlays = {
    datasetOverlays: [
      { backgroundColor: fakeGradient, pointStyle: img },
    ],
  };
  const chart5 = FFI.createChartWithCallbacksImpl(canvas5, cfg, overlays);
  expect(chart5.data.datasets[0].backgroundColor).toBe(fakeGradient);
  expect(chart5.data.datasets[0].pointStyle).toBe(img);

  FFI.destroyChartImpl(chart5);
});

test("updateChartWithCallbacksImpl swaps one PSImage reference for another", () => {
  // The update path reuses mergeOverlays so an image swap between
  // renders should land the new reference on the live dataset. This is
  // a real user workflow (animating or toggling icons between frames)
  // that isn't exercised by the create-path tests above.
  const canvas6 = makeCanvas();

  const imgA = new window.Image();
  imgA.width = 32;
  imgA.height = 32;
  imgA._testTag = "image-A";

  const imgB = new window.Image();
  imgB.width = 32;
  imgB.height = 32;
  imgB._testTag = "image-B";

  // Initial create with imgA.
  const cfg = minimalBarConfig();
  cfg.data.datasets[0].pointStyle = null;
  const chart6 = FFI.createChartWithCallbacksImpl(canvas6, cfg, {
    datasetOverlays: [{ pointStyle: imgA }],
  });
  expect(chart6.data.datasets[0].pointStyle).toBe(imgA);
  expect(chart6.data.datasets[0].pointStyle._testTag).toBe("image-A");

  // Now update: same config shape, different overlay. The update path
  // should replace the old image reference with the new one.
  const cfg2 = minimalBarConfig();
  cfg2.data.datasets[0].pointStyle = null;
  FFI.updateChartWithCallbacksImpl(
    chart6,
    cfg2,
    { datasetOverlays: [{ pointStyle: imgB }] },
    "none",
  );
  expect(chart6.data.datasets[0].pointStyle).toBe(imgB);
  expect(chart6.data.datasets[0].pointStyle._testTag).toBe("image-B");
  // Old reference is no longer on the dataset.
  expect(chart6.data.datasets[0].pointStyle).not.toBe(imgA);

  FFI.destroyChartImpl(chart6);
});

test("updateChartWithCallbacksImpl swaps a per-item mixed pointStyle array", () => {
  // Per-item form under update: starts with one image, ends with a
  // different image at a different index.
  const canvas7 = makeCanvas();

  const imgA = new window.Image();
  imgA.width = 16;
  imgA.height = 16;
  imgA._testTag = "mixed-A";

  const imgB = new window.Image();
  imgB.width = 16;
  imgB.height = 16;
  imgB._testTag = "mixed-B";

  const cfg = minimalBarConfig();
  cfg.data.labels = ["a", "b", "c"];
  cfg.data.datasets[0].data = [1, 2, 3];
  cfg.data.datasets[0].pointStyle = ["circle", null, "star"];

  const chart7 = FFI.createChartWithCallbacksImpl(canvas7, cfg, {
    datasetOverlays: [{ pointStyle: ["circle", imgA, "star"] }],
  });
  expect(chart7.data.datasets[0].pointStyle[1]).toBe(imgA);

  // Update: shift the image from index 1 to index 0.
  const cfg2 = minimalBarConfig();
  cfg2.data.labels = ["a", "b", "c"];
  cfg2.data.datasets[0].data = [1, 2, 3];
  cfg2.data.datasets[0].pointStyle = [null, "circle", "star"];
  FFI.updateChartWithCallbacksImpl(
    chart7,
    cfg2,
    { datasetOverlays: [{ pointStyle: [imgB, "circle", "star"] }] },
    "none",
  );
  expect(chart7.data.datasets[0].pointStyle[0]).toBe(imgB);
  expect(chart7.data.datasets[0].pointStyle[0]._testTag).toBe("mixed-B");
  expect(chart7.data.datasets[0].pointStyle[1]).toBe("circle");
  expect(chart7.data.datasets[0].pointStyle[2]).toBe("star");

  FFI.destroyChartImpl(chart7);
});

test("updateChartWithCallbacksImpl transitions a dataset from string pointStyle to image", () => {
  // Start with a plain string pointStyle (no overlay), then update to
  // an image pointStyle (overlay required). The update path must
  // apply the overlay even though the original config didn't use one.
  const canvas8 = makeCanvas();

  const cfg = minimalBarConfig();
  cfg.data.datasets[0].pointStyle = "circle";
  // Note: createChartImpl (plain) for the initial state — no overlay.
  const chart8 = FFI.createChartImpl(canvas8, cfg);
  expect(chart8.data.datasets[0].pointStyle).toBe("circle");

  // Update transitions to an image via the overlay path.
  const img = new window.Image();
  img.width = 48;
  img.height = 48;
  img._testTag = "transition-image";
  const cfg2 = minimalBarConfig();
  cfg2.data.datasets[0].pointStyle = null;
  FFI.updateChartWithCallbacksImpl(
    chart8,
    cfg2,
    { datasetOverlays: [{ pointStyle: img }] },
    "none",
  );
  expect(chart8.data.datasets[0].pointStyle).toBe(img);
  expect(chart8.data.datasets[0].pointStyle._testTag).toBe("transition-image");

  FFI.destroyChartImpl(chart8);
});

// ============================================================================
// High-level createChartAuto / updateChartAuto helpers from Chartjs.purs.
// These wrap the raw FFI variants with auto-routing based on hasOverlays.
// The dispatch logic is a trivial if/else on a Boolean and both branches
// land at already-tested FFI wrappers — the PS-side testAutoChartHelpers
// pins the routing decision via hasOverlays. Here we just verify the
// compiled output exports the helpers under the expected names and they
// are callable values.
//
// This import targets the compiled PureScript output, so it requires
// `bunx spago build` to have run first (same precondition as the rest
// of this test file, which imports src/Chartjs/FFI.js).
// ============================================================================

import * as ChartjsPS from "../../output/Chartjs/index.js";

test("createChartAuto and updateChartAuto are exported from the compiled Chartjs facade", () => {
  expect(typeof ChartjsPS.createChartAuto).toBe("function");
  expect(typeof ChartjsPS.updateChartAuto).toBe("function");
});

// ============================================================================
// Smoke: destroyChartImpl actually releases the chart (subsequent calls to
// chart methods should no-op or error predictably).
// ============================================================================

test("destroyChartImpl marks the chart as destroyed", () => {
  // Chart.js sets various internal state on destroy. Rather than testing
  // internals, verify that destroying twice doesn't crash the second call
  // (idempotency is a reasonable contract).
  FFI.destroyChartImpl(chart);
  // Second destroy should be a no-op or safely ignored.
  expect(() => FFI.destroyChartImpl(chart)).not.toThrow();
  chart = null; // Prevent afterEach from double-destroying
});
