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
// Phase 5 #29 FFI bindings — secondary instance methods. Same trivial
// binding pattern as #15; tests verify the JS impls call the right
// chart.js method with the right arguments.
// ============================================================================

test("toggleDataVisibilityImpl flips the visibility flag", () => {
  // Initially visible (no overrides). After toggle, getDataVisibility
  // should return false; toggling again should restore true.
  expect(FFI.getDataVisibilityImpl(chart, 0)).toBe(true);
  FFI.toggleDataVisibilityImpl(chart, 0);
  expect(FFI.getDataVisibilityImpl(chart, 0)).toBe(false);
  FFI.toggleDataVisibilityImpl(chart, 0);
  expect(FFI.getDataVisibilityImpl(chart, 0)).toBe(true);
});

test("toggleDataVisibilityImpl passes the index through", () => {
  let captured = "uncalled";
  chart.toggleDataVisibility = (i) => {
    captured = i;
  };
  FFI.toggleDataVisibilityImpl(chart, 5);
  expect(captured).toBe(5);
});

test("getDataVisibilityImpl returns a Boolean", () => {
  const v = FFI.getDataVisibilityImpl(chart, 0);
  expect(typeof v).toBe("boolean");
});

test("getActiveElementsImpl returns an array (empty by default)", () => {
  const result = FFI.getActiveElementsImpl(chart);
  expect(Array.isArray(result)).toBe(true);
  // No interaction has happened yet, so the array should be empty.
  expect(result.length).toBe(0);
});

test("setActiveElementsImpl + getActiveElementsImpl round-trip", () => {
  // Programmatically set one active element and read it back.
  FFI.setActiveElementsImpl(chart, [{ datasetIndex: 0, index: 1 }]);
  const result = FFI.getActiveElementsImpl(chart);
  expect(Array.isArray(result)).toBe(true);
  expect(result.length).toBe(1);
  // The returned ActiveElement extends ActiveDataPoint so it has
  // datasetIndex and index plus an `element` reference.
  expect(result[0].datasetIndex).toBe(0);
  expect(result[0].index).toBe(1);
});

test("setActiveElementsImpl forwards the array verbatim", () => {
  let captured = "uncalled";
  chart.setActiveElements = (arr) => {
    captured = arr;
  };
  const targets = [
    { datasetIndex: 0, index: 0 },
    { datasetIndex: 0, index: 2 },
  ];
  FFI.setActiveElementsImpl(chart, targets);
  expect(Array.isArray(captured)).toBe(true);
  expect(captured.length).toBe(2);
  expect(captured[0]).toEqual({ datasetIndex: 0, index: 0 });
  expect(captured[1]).toEqual({ datasetIndex: 0, index: 2 });
});

test("isPluginEnabledImpl returns true for built-in plugins enabled by default", () => {
  // Chart.js's built-in tooltip plugin id is "tooltip"; legend is "legend".
  // Both are enabled by default — the minimal config doesn't disable them,
  // so isPluginEnabled must return literal true (not just a boolean-typed
  // result, which would silently accept a regression that started returning
  // false). The unknown plugin id case verifies the negative path.
  expect(FFI.isPluginEnabledImpl(chart, "tooltip")).toBe(true);
  expect(FFI.isPluginEnabledImpl(chart, "legend")).toBe(true);
  expect(FFI.isPluginEnabledImpl(chart, "definitely-not-a-real-plugin-zzz")).toBe(false);
});

// ============================================================================
// Phase 5 #24 inline plugins — top-level config.plugins array. Plugin
// objects contain function fields (lifecycle hooks) so they ride through
// the overlay path. The PS-side ChartConfig.plugins :: Maybe (Array Foreign)
// is detected by hasOverlays / buildOverlays and carried as a "plugins"
// entry in the overlay object, which mergeOverlays assigns onto config
// before the chart constructor runs.
// ============================================================================

test("createChartWithCallbacksImpl applies an inline plugin via the plugins overlay", () => {
  // Build a real Chart.js plugin: an object with an `id` and a
  // `beforeDraw` lifecycle hook. The hook fires once on chart creation,
  // and we capture the call to verify the plugin actually ran.
  const canvasP = makeCanvas();
  let beforeDrawCalled = false;
  const myPlugin = {
    id: "test-inline-plugin",
    beforeDraw(chart, _args, _options) {
      beforeDrawCalled = true;
    },
  };

  const cfg = minimalBarConfig();
  // The plugin array goes through the overlay merge, not the JSON config.
  // mergeOverlays assigns config.plugins = [myPlugin] before the chart
  // constructor runs.
  const chartP = FFI.createChartWithCallbacksImpl(canvasP, cfg, {
    plugins: [myPlugin],
  });

  // Plugin should be referenced on the live chart instance.
  expect(chartP.config.plugins).toBeDefined();
  expect(Array.isArray(chartP.config.plugins)).toBe(true);
  expect(chartP.config.plugins.length).toBe(1);
  expect(chartP.config.plugins[0]).toBe(myPlugin);
  // beforeDraw fires during the first render, which happens during
  // chart construction.
  expect(beforeDrawCalled).toBe(true);

  FFI.destroyChartImpl(chartP);
});

// ============================================================================
// Phase 5 #23 — per-segment line styling. Dataset.segment is a Foreign
// blob that routes through the existing dataset overlay path alongside
// colors / pointStyle. The library doesn't introspect the segment object;
// consumers build it themselves with whatever combination of static
// values and (ctx) => value functions Chart.js's segment styling API
// accepts.
// ============================================================================

test("datasetOverlays with a segment field passes the live reference through to the dataset", () => {
  // Build a real segment styling object. Chart.js's segment field
  // accepts borderColor as either a static string or a (ctx) => string
  // function that picks a color based on segment context. We use the
  // function form because that's the use case the overlay path exists
  // for (a static color would JSON-serialize fine without overlays).
  const canvasS = makeCanvas();
  const mySegment = {
    borderColor(ctx) {
      // Return alternating colors based on segment index parity.
      return ctx && ctx.p1DataIndex % 2 === 0 ? "#ff0000" : "#0000ff";
    },
    borderDash: [6, 4],
  };

  const cfg = minimalBarConfig();
  // Use a line dataset so segment styling actually applies (Chart.js
  // ignores segment on bar datasets).
  cfg.type = "line";
  cfg.data.labels = ["a", "b", "c", "d"];
  cfg.data.datasets = [
    { label: "segmented", data: [1, 2, 3, 4] },
  ];
  // The JSON path doesn't carry the segment object — it would be
  // dropped because the function field can't serialize. The overlay
  // path is the only way to install it.
  const chartS = FFI.createChartWithCallbacksImpl(canvasS, cfg, {
    datasetOverlays: [{ segment: mySegment }],
  });

  // Live dataset has the segment object as a reference, not a clone.
  expect(chartS.data.datasets[0].segment).toBe(mySegment);
  expect(typeof chartS.data.datasets[0].segment.borderColor).toBe("function");
  // borderDash array is preserved verbatim
  expect(chartS.data.datasets[0].segment.borderDash).toEqual([6, 4]);

  // The borderColor function may or may not have been called during
  // the chart's first render — depends on whether Chart.js's segment
  // resolver fires for line segments during construction. We can call
  // it manually to verify the function reference is callable from the
  // live dataset position.
  const result = chartS.data.datasets[0].segment.borderColor({ p1DataIndex: 0 });
  expect(result).toBe("#ff0000");
  expect(chartS.data.datasets[0].segment.borderColor({ p1DataIndex: 1 })).toBe("#0000ff");

  FFI.destroyChartImpl(chartS);
});

test("segment field coexists with color overlays and image point styles in one dataset", () => {
  // All three overlay categories on a single line dataset:
  // - segment with a function-typed borderColor
  // - backgroundColor as a fake gradient (color overlay path)
  // - pointStyle as an image (image point style overlay path)
  const canvasT = makeCanvas();
  const fakeGradient = { __type: "fake-segment-gradient" };
  const img = new window.Image();
  img.width = 12;
  img.height = 12;
  const mySegment = {
    borderColor() {
      return "#444";
    },
  };

  const cfg = minimalBarConfig();
  cfg.type = "line";
  cfg.data.datasets[0].backgroundColor = null;
  cfg.data.datasets[0].pointStyle = null;
  cfg.data.datasets[0].segment = null;

  const chartT = FFI.createChartWithCallbacksImpl(canvasT, cfg, {
    datasetOverlays: [
      {
        backgroundColor: fakeGradient,
        pointStyle: img,
        segment: mySegment,
      },
    ],
  });

  // All three land via Object.assign in the merge step.
  expect(chartT.data.datasets[0].backgroundColor).toBe(fakeGradient);
  expect(chartT.data.datasets[0].pointStyle).toBe(img);
  expect(chartT.data.datasets[0].segment).toBe(mySegment);
  expect(typeof chartT.data.datasets[0].segment.borderColor).toBe("function");

  FFI.destroyChartImpl(chartT);
});

test("createChartWithCallbacksImpl installs multiple inline plugins from a single array", () => {
  // The overlay merge assigns `config.plugins = overlays.plugins` as a
  // whole — testing with a multi-element array pins that the entire
  // array is handled as a unit. A hypothetical regression where a
  // future refactor accidentally grabbed overlays.plugins[0] instead
  // of the full array would pass the single-plugin tests above but
  // silently break multi-plugin configs.
  const canvasM = makeCanvas();
  let pluginACalls = 0;
  let pluginBCalls = 0;
  const pluginA = {
    id: "multi-plugin-A",
    beforeDraw() {
      pluginACalls += 1;
    },
  };
  const pluginB = {
    id: "multi-plugin-B",
    beforeDraw() {
      pluginBCalls += 1;
    },
  };

  const chartM = FFI.createChartWithCallbacksImpl(canvasM, minimalBarConfig(), {
    plugins: [pluginA, pluginB],
  });

  // Both plugins land on the live chart's config.plugins array in
  // the correct order, by reference.
  expect(chartM.config.plugins).toBeDefined();
  expect(chartM.config.plugins.length).toBe(2);
  expect(chartM.config.plugins[0]).toBe(pluginA);
  expect(chartM.config.plugins[1]).toBe(pluginB);
  // Both lifecycle hooks fire during the initial draw — confirms
  // Chart.js installs and dispatches to each plugin independently.
  expect(pluginACalls).toBeGreaterThan(0);
  expect(pluginBCalls).toBeGreaterThan(0);

  FFI.destroyChartImpl(chartM);
});

test("inline plugins coexist with other overlay categories (callbacks + dataset overlays)", () => {
  // Verify the merge is additive across all three overlay categories:
  // a config with a callback, a gradient color overlay on a dataset,
  // AND an inline plugin should land all three on the live chart.
  const canvasQ = makeCanvas();
  let onClickFired = false;
  let pluginInstallFired = false;
  const fakeGradient = { __type: "fake-gradient-q" };
  const myPlugin = {
    id: "coexist-plugin",
    install(_chart) {
      pluginInstallFired = true;
    },
  };

  const cfg = minimalBarConfig();
  cfg.data.datasets[0].backgroundColor = null;

  const chartQ = FFI.createChartWithCallbacksImpl(canvasQ, cfg, {
    onClick: () => {
      onClickFired = true;
    },
    datasetOverlays: [{ backgroundColor: fakeGradient }],
    plugins: [myPlugin],
  });

  // All three lands:
  // - Callback as options.onClick
  expect(typeof chartQ.options.onClick).toBe("function");
  chartQ.options.onClick();
  expect(onClickFired).toBe(true);
  // - Dataset overlay backgroundColor
  expect(chartQ.data.datasets[0].backgroundColor).toBe(fakeGradient);
  // - Inline plugin in config.plugins, install hook fired
  expect(chartQ.config.plugins[0]).toBe(myPlugin);
  expect(pluginInstallFired).toBe(true);

  FFI.destroyChartImpl(chartQ);
});

test("isPluginEnabledImpl reads live config (returns false when plugin is explicitly disabled)", () => {
  // Symmetry test: distinguish "always returns true for built-in ids" from
  // "actually reads the live chart's plugin configuration." Build a chart
  // with `options.plugins.tooltip = false` and assert isPluginEnabled
  // correctly reports the tooltip plugin as disabled — while legend, which
  // we didn't disable, stays enabled.
  const canvasD = makeCanvas();
  const cfg = minimalBarConfig();
  cfg.options.plugins = { tooltip: false };
  const chartD = FFI.createChartImpl(canvasD, cfg);
  expect(FFI.isPluginEnabledImpl(chartD, "tooltip")).toBe(false);
  expect(FFI.isPluginEnabledImpl(chartD, "legend")).toBe(true);
  FFI.destroyChartImpl(chartD);
});

test("isPluginEnabledImpl passes the plugin id through", () => {
  let captured = "uncalled";
  chart.isPluginEnabled = (id) => {
    captured = id;
    return true;
  };
  FFI.isPluginEnabledImpl(chart, "my-custom-plugin");
  expect(captured).toBe("my-custom-plugin");
});

test("getSortedVisibleDatasetMetasImpl returns an array", () => {
  const metas = FFI.getSortedVisibleDatasetMetasImpl(chart);
  expect(Array.isArray(metas)).toBe(true);
  // The minimal config has one dataset; the array should contain its meta.
  expect(metas.length).toBe(1);
  // Each entry is a ChartMeta with documented public fields.
  expect(metas[0].type).toBe("bar");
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
// Phase 5 #25 — Chart.js static registration / lookup APIs.
// chartRegister / chartUnregister mutate Chart's global registry.
// getChartByElement / getChartByCanvasId look up running chart instances
// by their canvas. chartRegistry returns the Registry object as Foreign.
// ============================================================================

test("getChartByElementImpl returns the chart bound to a canvas, or null otherwise", () => {
  // The shared `chart` fixture from beforeEach is bound to `canvas`.
  const found = FFI.getChartByElementImpl(canvas);
  expect(found).toBe(chart);

  // A bare canvas with no chart bound yields null (which the PS wrapper
  // converts to Nothing).
  const detachedCanvas = makeCanvas();
  expect(FFI.getChartByElementImpl(detachedCanvas)).toBe(null);
});

test("getChartByCanvasIdImpl looks up a chart by canvas id string", () => {
  // Give a canvas an id, attach a chart, then look it up by id.
  const namedCanvas = makeCanvas();
  namedCanvas.id = "test-canvas-by-id";
  const namedChart = FFI.createChartImpl(namedCanvas, minimalBarConfig());

  const found = FFI.getChartByCanvasIdImpl("test-canvas-by-id");
  expect(found).toBe(namedChart);

  // Unknown id → null
  expect(FFI.getChartByCanvasIdImpl("definitely-not-a-canvas-id-zzz")).toBe(null);

  FFI.destroyChartImpl(namedChart);
});

test("chartRegistryImpl returns Chart.registry with the documented sub-registries", () => {
  const reg = FFI.chartRegistryImpl();
  expect(reg).toBeDefined();
  // Documented Registry fields per the Chart.js TS:
  //   readonly controllers, elements, plugins, scales
  //   add / remove methods
  expect(reg.controllers).toBeDefined();
  expect(reg.elements).toBeDefined();
  expect(reg.plugins).toBeDefined();
  expect(reg.scales).toBeDefined();
  expect(typeof reg.add).toBe("function");
  expect(typeof reg.remove).toBe("function");
});

test("chartRegisterImpl + chartUnregisterImpl round-trip a custom plugin", () => {
  // Build a minimal Chart.js plugin (an object with `id` and a hook)
  // and register it globally. After registration, isPluginEnabled
  // (called against any chart) reports it as enabled by default.
  // Unregistering removes it from the registry.
  const myPlugin = {
    id: "registration-test-plugin",
    beforeDraw() {
      // no-op
    },
  };

  // Register and verify the plugin shows up via chart.isPluginEnabled
  // when a fresh chart is created.
  FFI.chartRegisterImpl([myPlugin]);
  const chartR = FFI.createChartImpl(makeCanvas(), minimalBarConfig());
  expect(FFI.isPluginEnabledImpl(chartR, "registration-test-plugin")).toBe(true);
  FFI.destroyChartImpl(chartR);

  // Unregister and verify a NEW chart no longer sees the plugin as
  // enabled (plugin must be created after unregister to avoid stale
  // references).
  FFI.chartUnregisterImpl([myPlugin]);
  const chartR2 = FFI.createChartImpl(makeCanvas(), minimalBarConfig());
  expect(FFI.isPluginEnabledImpl(chartR2, "registration-test-plugin")).toBe(false);
  FFI.destroyChartImpl(chartR2);
});

test("chartRegisterImpl supports the variadic spread (multiple components in one call)", () => {
  // Chart.register accepts ...items. The PS wrapper takes Array Foreign
  // and the JS impl spreads it via .apply. Verify that registering two
  // plugins in a single call lands both.
  const pluginA = { id: "variadic-plugin-A", beforeDraw() {} };
  const pluginB = { id: "variadic-plugin-B", beforeDraw() {} };

  FFI.chartRegisterImpl([pluginA, pluginB]);
  const chartV = FFI.createChartImpl(makeCanvas(), minimalBarConfig());
  expect(FFI.isPluginEnabledImpl(chartV, "variadic-plugin-A")).toBe(true);
  expect(FFI.isPluginEnabledImpl(chartV, "variadic-plugin-B")).toBe(true);
  FFI.destroyChartImpl(chartV);

  // Cleanup
  FFI.chartUnregisterImpl([pluginA, pluginB]);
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
import * as DataMaybe from "../../output/Data.Maybe/index.js";

test("createChartAuto and updateChartAuto are exported from the compiled Chartjs facade", () => {
  expect(typeof ChartjsPS.createChartAuto).toBe("function");
  expect(typeof ChartjsPS.updateChartAuto).toBe("function");
});

// ============================================================================
// Phase 5 #21 — Scriptable dataset colors. The PS side encodes SIFn as a
// JSON `null` on the dataset color field, and the overlay merge replaces
// it with a JS closure `(ctx) => encodedColor` before Chart.js reads the
// config. Here we exercise the JS impl of that path directly, using a
// hand-built overlay that mirrors what Chartjs.Colors.extractDatasetOverlay
// would produce for a `SIFn` value on `backgroundColor`.
// ============================================================================

test("datasetOverlays with scriptable backgroundColor routes a function onto the live dataset", () => {
  const canvasSC = makeCanvas();

  // Build the JS closure that extractDatasetOverlay would emit for a
  // `SIFn (\ctx -> if ctx.dataIndex == 0 then css "red" else css "blue")`.
  // After passing through `scriptableIndexableToForeign colorToForeign`,
  // the callable has the shape `(ctx) => string`.
  const scriptedBg = (ctx) =>
    ctx && ctx.dataIndex === 0 ? "red" : "blue";

  const cfg = minimalBarConfig();
  cfg.data.datasets = [
    {
      label: "scripted",
      data: [1, 2, 3],
      // JSON path emits null for SIFn; the overlay merge overwrites it.
      backgroundColor: null,
    },
  ];

  const chartSC = FFI.createChartWithCallbacksImpl(canvasSC, cfg, {
    datasetOverlays: [{ backgroundColor: scriptedBg }],
  });

  // Live dataset has the function as the backgroundColor reference
  // (not the null from the JSON).
  expect(typeof chartSC.data.datasets[0].backgroundColor).toBe("function");
  expect(chartSC.data.datasets[0].backgroundColor).toBe(scriptedBg);

  // Invoking the function with a real ScriptableContext returns the
  // expected color strings — this is what Chart.js does per-element
  // at draw time.
  expect(
    chartSC.data.datasets[0].backgroundColor({ dataIndex: 0 }),
  ).toBe("red");
  expect(
    chartSC.data.datasets[0].backgroundColor({ dataIndex: 1 }),
  ).toBe("blue");

  FFI.destroyChartImpl(chartSC);
});

test("datasetsDefaultsOverlay installs a scriptable color on options.datasets.line", () => {
  // Regression pin for a pre-existing bug that #21 widened: if a
  // consumer writes a gradient / SIFn / image point style on
  // DatasetDefaults (`options.datasets.line.backgroundColor` et al)
  // rather than on a dataset instance, the JSON encoder emits null
  // and without this merge step the value would be silently lost.
  const canvasD = makeCanvas();

  const scriptedBg = (ctx) =>
    ctx && ctx.datasetIndex === 0 ? "red" : "blue";

  const cfg = minimalBarConfig();
  cfg.type = "line";
  // Consumer set `options.datasets.line.backgroundColor = Just (SIFn fn)`;
  // the PureScript JSON encoder emits null for the SIFn, which mirrors
  // what we set here.
  cfg.options = cfg.options || {};
  cfg.options.datasets = { line: { backgroundColor: null } };

  const chartD = FFI.createChartWithCallbacksImpl(canvasD, cfg, {
    datasetsDefaultsOverlay: {
      line: { backgroundColor: scriptedBg },
    },
  });

  // After the merge, `config.options.datasets.line.backgroundColor` is
  // the live JS function. Chart.js will call it at option-resolution
  // time for line datasets that don't override `backgroundColor`.
  expect(typeof chartD.config.options.datasets.line.backgroundColor).toBe(
    "function",
  );
  expect(chartD.config.options.datasets.line.backgroundColor).toBe(scriptedBg);
  expect(
    chartD.config.options.datasets.line.backgroundColor({ datasetIndex: 0 }),
  ).toBe("red");

  FFI.destroyChartImpl(chartD);
});

test("datasetsDefaultsOverlay walks every chart-type slot independently", () => {
  // Multiple chart-type slots at once. Verifies the merge loops over
  // Object.keys rather than hardcoding one type.
  const canvasM = makeCanvas();
  const lineBg = () => "#line";
  const barBg = () => "#bar";
  const scatterBg = () => "#scatter";

  const cfg = minimalBarConfig();
  cfg.options = cfg.options || {};
  cfg.options.datasets = {
    line: { backgroundColor: null },
    bar: { backgroundColor: null },
    scatter: { backgroundColor: null },
  };

  const chartM = FFI.createChartWithCallbacksImpl(canvasM, cfg, {
    datasetsDefaultsOverlay: {
      line: { backgroundColor: lineBg },
      bar: { backgroundColor: barBg },
      scatter: { backgroundColor: scatterBg },
    },
  });

  expect(chartM.config.options.datasets.line.backgroundColor).toBe(lineBg);
  expect(chartM.config.options.datasets.bar.backgroundColor).toBe(barBg);
  expect(chartM.config.options.datasets.scatter.backgroundColor).toBe(
    scatterBg,
  );

  FFI.destroyChartImpl(chartM);
});

test("datasetsDefaultsOverlay creates config.options.datasets if missing", () => {
  // Edge case: consumer only set `options.datasets.line.backgroundColor`
  // on the PS side via SIFn, and nothing else in the `line` slot. The
  // JSON encoder may not emit `options.datasets` at all if no serializable
  // fields are present on it. The merge must create the structure.
  const canvasE = makeCanvas();
  const scriptedBg = () => "green";

  const cfg = minimalBarConfig();
  // Deliberately do NOT set cfg.options.datasets — simulate the "empty
  // JSON but scriptable default" case.
  const chartE = FFI.createChartWithCallbacksImpl(canvasE, cfg, {
    datasetsDefaultsOverlay: {
      bar: { backgroundColor: scriptedBg },
    },
  });

  expect(chartE.config.options.datasets).toBeDefined();
  expect(chartE.config.options.datasets.bar).toBeDefined();
  expect(chartE.config.options.datasets.bar.backgroundColor).toBe(scriptedBg);

  FFI.destroyChartImpl(chartE);
});

test("datasetsDefaultsOverlay preserves unrelated JSON fields on the same slot", () => {
  // Critical regression pin: if mergeOverlays used `config.options.datasets
  // [type] = overlay[type]` (assignment) instead of Object.assign, any
  // JSON-serialisable fields the PS encoder had emitted for that slot
  // would be wiped. Here `line` has a JSON-valid `borderWidth: 2`
  // alongside the null-slot for `backgroundColor`; after merge, BOTH
  // must be present.
  const canvasP = makeCanvas();
  const scriptedBg = () => "purple";

  const cfg = minimalBarConfig();
  cfg.options = cfg.options || {};
  cfg.options.datasets = {
    line: {
      backgroundColor: null, // SIFn placeholder on the PS side
      borderWidth: 2, // plain JSON, encoded normally
      tension: 0.4, // plain JSON
    },
  };

  const chartP = FFI.createChartWithCallbacksImpl(canvasP, cfg, {
    datasetsDefaultsOverlay: {
      line: { backgroundColor: scriptedBg },
    },
  });

  // Overlay wins for backgroundColor
  expect(chartP.config.options.datasets.line.backgroundColor).toBe(scriptedBg);
  // JSON-encoded siblings survive
  expect(chartP.config.options.datasets.line.borderWidth).toBe(2);
  expect(chartP.config.options.datasets.line.tension).toBe(0.4);

  FFI.destroyChartImpl(chartP);
});

test("datasetOverlays and datasetsDefaultsOverlay coexist in one merge call", () => {
  // Both overlay categories in the same buildOverlays output must land.
  // A dataset instance with a scriptable borderColor, and DatasetDefaults
  // with a scriptable backgroundColor under options.datasets.line.
  const canvasC = makeCanvas();
  const instanceBorder = () => "instance-border";
  const defaultsBg = () => "defaults-bg";

  const cfg = minimalBarConfig();
  cfg.type = "line";
  cfg.data.datasets = [
    {
      label: "scripted-dataset",
      data: [1, 2, 3],
      borderColor: null, // SIFn placeholder (dataset instance)
    },
  ];
  cfg.options = cfg.options || {};
  cfg.options.datasets = { line: { backgroundColor: null } };

  const chartC = FFI.createChartWithCallbacksImpl(canvasC, cfg, {
    datasetOverlays: [{ borderColor: instanceBorder }],
    datasetsDefaultsOverlay: {
      line: { backgroundColor: defaultsBg },
    },
  });

  // Dataset-instance overlay landed
  expect(chartC.data.datasets[0].borderColor).toBe(instanceBorder);
  // Defaults overlay landed
  expect(chartC.config.options.datasets.line.backgroundColor).toBe(defaultsBg);

  FFI.destroyChartImpl(chartC);
});

test("#22 scriptable borderWidth routes onto a live bar dataset", () => {
  // Exercises the #22 non-color ScriptableIndexable path. The JSON
  // encoder emits null for SIFn, and the overlay merge replaces it
  // with the live JS closure. Chart.js then invokes the closure per
  // element at draw time.
  const canvasBw = makeCanvas();
  const scriptedBorder = (ctx) =>
    ctx && ctx.dataIndex === 0 ? 1 : 5;

  const cfg = minimalBarConfig();
  cfg.data.datasets = [
    {
      label: "scripted-bw",
      data: [1, 2, 3],
      borderWidth: null, // SIFn placeholder on the PS side
    },
  ];

  const chartBw = FFI.createChartWithCallbacksImpl(canvasBw, cfg, {
    datasetOverlays: [{ borderWidth: scriptedBorder }],
  });

  expect(typeof chartBw.data.datasets[0].borderWidth).toBe("function");
  expect(chartBw.data.datasets[0].borderWidth).toBe(scriptedBorder);
  expect(chartBw.data.datasets[0].borderWidth({ dataIndex: 0 })).toBe(1);
  expect(chartBw.data.datasets[0].borderWidth({ dataIndex: 2 })).toBe(5);

  FFI.destroyChartImpl(chartBw);
});

test("#22 Scriptable Fill (non-indexable) routes onto a live line dataset", () => {
  // The Scriptable (non-indexable) path used only by the `fill` field.
  // Same overlay mechanics as ScriptableIndexable but via the
  // Scriptable.SFn constructor and Chartjs.Scriptable.scriptableToForeign.
  const canvasFill = makeCanvas();
  const scriptedFill = (ctx) => (ctx && ctx.datasetIndex === 0 ? "origin" : false);

  const cfg = minimalBarConfig();
  cfg.type = "line";
  cfg.data.datasets = [
    {
      label: "scripted-fill",
      data: [1, 2, 3],
      fill: null,
    },
  ];

  const chartFill = FFI.createChartWithCallbacksImpl(canvasFill, cfg, {
    datasetOverlays: [{ fill: scriptedFill }],
  });

  expect(typeof chartFill.data.datasets[0].fill).toBe("function");
  expect(chartFill.data.datasets[0].fill).toBe(scriptedFill);
  expect(chartFill.data.datasets[0].fill({ datasetIndex: 0 })).toBe("origin");
  expect(chartFill.data.datasets[0].fill({ datasetIndex: 1 })).toBe(false);

  FFI.destroyChartImpl(chartFill);
});

test("end-to-end PS pipeline: SIFn on DatasetDefaults reaches the live chart", () => {
  // Highest-fidelity test: build a PureScript ChartConfig that sets
  // `Just (SIFn fn)` on options.datasets.line.backgroundColor, then run
  // it through the full `toChartJsConfig` + `buildOverlays` +
  // `createChartWithCallbacksImpl` chain. Verifies that every layer
  // of the routing (JSON encoder emits null, overlay extractor picks
  // it up under "line", mergeOverlays installs it onto
  // `config.options.datasets.line`) actually cooperates.
  const canvasEnd = makeCanvas();
  const PS = ChartjsPS;

  // Build a ScriptableContext -> Color PS function. PS curried functions
  // are plain 1-arg JS functions at runtime, and the inner call
  // `PS.css("red")` returns the `CSSColor "red"` ADT value that PS
  // `colorToForeign` knows how to encode.
  const scriptedBg = (ctx) =>
    ctx && ctx.datasetIndex === 0 ? PS.css("red") : PS.css("blue");

  // siFn is the Maybe-wrapping smart constructor:
  //   siFn :: (ctx -> a) -> Maybe (ScriptableIndexable a)
  // so the result is `Just (SIFn scriptedBg)`, ready for direct
  // assignment to a `Maybe (ScriptableIndexable Color)` field.
  const sifnMaybe = PS.siFn(scriptedBg);

  // Build the record chain. We need `Just` from Data.Maybe to wrap
  // defaults / options in the Maybe layer since Chartjs.purs doesn't
  // re-export the Maybe constructors.
  const Just = DataMaybe.Just;

  const defaultsLine = Object.assign({}, PS.defaultDatasetDefaults, {
    backgroundColor: sifnMaybe,
  });
  const dds = Object.assign({}, PS.defaultDatasetsDefaults, {
    line: Just.create(defaultsLine),
  });
  // responsive: Just false so Chart.js skips the MutationObserver/
  // ResizeObserver setup that JSDOM doesn't fully support.
  const opts = Object.assign({}, PS.defaultOptions, {
    datasets: Just.create(dds),
    responsive: Just.create(false),
  });
  const psCfg = Object.assign({}, PS.defaultConfig, {
    chartType: PS.Line.value, // nullary ADT ctor singleton
    options: opts,
  });

  const jsonConfig = PS.toChartJsConfig(psCfg);
  const overlays = PS.buildOverlays(PS.defaultCallbacks)(psCfg);

  // Sanity: the JSON path put null at the defaults slot.
  expect(jsonConfig.options.datasets.line.backgroundColor).toBeNull();
  // Sanity: buildOverlays emitted the new key.
  expect(overlays.datasetsDefaultsOverlay).toBeDefined();
  expect(overlays.datasetsDefaultsOverlay.line).toBeDefined();
  expect(
    typeof overlays.datasetsDefaultsOverlay.line.backgroundColor,
  ).toBe("function");

  const chartEnd = FFI.createChartWithCallbacksImpl(
    canvasEnd,
    jsonConfig,
    overlays,
  );

  // After merge, the live chart has the wrapped closure on the
  // defaults slot. Invoking it with a dummy ScriptableContext runs
  // the PS function, and `scriptableIndexableColorToForeign` has
  // applied `colorToForeign` to its return value — so what comes
  // out is the encoded color string, not a PS `CSSColor "red"` ADT.
  const liveFn = chartEnd.config.options.datasets.line.backgroundColor;
  expect(typeof liveFn).toBe("function");
  expect(liveFn({ datasetIndex: 0 })).toBe("red");
  expect(liveFn({ datasetIndex: 1 })).toBe("blue");

  FFI.destroyChartImpl(chartEnd);
});

test("datasetOverlays routes scriptable colors onto every migrated color field", () => {
  // Guards against a bug where extractDatasetOverlay wires only a
  // subset of the 8 migrated fields. We install a distinct marker
  // string per field via the overlay and verify each one landed.
  const canvasAll = makeCanvas();
  const markers = {
    backgroundColor: () => "#1",
    borderColor: () => "#2",
    hoverBackgroundColor: () => "#3",
    hoverBorderColor: () => "#4",
    pointBackgroundColor: () => "#5",
    pointBorderColor: () => "#6",
    pointHoverBackgroundColor: () => "#7",
    pointHoverBorderColor: () => "#8",
  };

  const cfg = minimalBarConfig();
  cfg.type = "line";
  cfg.data.datasets = [
    {
      label: "all-scripted",
      data: [1, 2, 3],
      backgroundColor: null,
      borderColor: null,
      hoverBackgroundColor: null,
      hoverBorderColor: null,
      pointBackgroundColor: null,
      pointBorderColor: null,
      pointHoverBackgroundColor: null,
      pointHoverBorderColor: null,
    },
  ];

  const chartAll = FFI.createChartWithCallbacksImpl(canvasAll, cfg, {
    datasetOverlays: [markers],
  });

  const live = chartAll.data.datasets[0];
  for (const [key, fn] of Object.entries(markers)) {
    expect(typeof live[key]).toBe("function");
    expect(live[key]).toBe(fn);
  }

  FFI.destroyChartImpl(chartAll);
});

// ============================================================================
// Smoke: destroyChartImpl actually releases the chart (subsequent calls to
// chart methods should no-op or error predictably).
// ============================================================================

// ============================================================================
// #28 chartjs-plugin-datalabels — Foreign-typed field on PluginsConfig +
// DatasetCommonRow. No overlay path needed: function properties survive
// because the config object goes directly to new Chart().
// ============================================================================

test("#28 datalabels config lands on live chart at both plugin and dataset level", () => {
  const canvasDl = makeCanvas();
  const myFormatter = (v) => String(v);

  const cfg = minimalBarConfig();
  cfg.options.plugins = cfg.options.plugins || {};
  cfg.options.plugins.datalabels = {
    color: "red",
    display: true,
    formatter: myFormatter,
  };
  cfg.data.datasets[0].datalabels = { color: "blue" };

  const chartDl = FFI.createChartImpl(canvasDl, cfg);

  // Chart-level plugin config
  expect(chartDl.config.options.plugins.datalabels).toBeDefined();
  expect(chartDl.config.options.plugins.datalabels.color).toBe("red");
  expect(chartDl.config.options.plugins.datalabels.display).toBe(true);
  expect(typeof chartDl.config.options.plugins.datalabels.formatter).toBe(
    "function",
  );
  expect(chartDl.config.options.plugins.datalabels.formatter(42)).toBe("42");

  // Per-dataset override
  expect(chartDl.data.datasets[0].datalabels).toBeDefined();
  expect(chartDl.data.datasets[0].datalabels.color).toBe("blue");

  FFI.destroyChartImpl(chartDl);
});

test("#28 datalabels coexists with overlay-merged fields on the same dataset", () => {
  // datalabels goes through the JSON path; a scriptable backgroundColor
  // goes through the overlay path. Both must survive on the live dataset.
  const canvasCo = makeCanvas();
  const scriptedBg = (ctx) => (ctx && ctx.dataIndex === 0 ? "red" : "blue");

  const cfg = minimalBarConfig();
  cfg.data.datasets = [
    {
      label: "coexist",
      data: [1, 2, 3],
      backgroundColor: null, // SIFn placeholder
      datalabels: { color: "white", display: "auto" },
    },
  ];

  const chartCo = FFI.createChartWithCallbacksImpl(canvasCo, cfg, {
    datasetOverlays: [{ backgroundColor: scriptedBg }],
  });

  // Overlay merged the scriptable bg
  expect(typeof chartCo.data.datasets[0].backgroundColor).toBe("function");
  expect(chartCo.data.datasets[0].backgroundColor({ dataIndex: 0 })).toBe(
    "red",
  );

  // datalabels survived the Object.assign (not clobbered by overlay)
  expect(chartCo.data.datasets[0].datalabels).toBeDefined();
  expect(chartCo.data.datasets[0].datalabels.color).toBe("white");
  expect(chartCo.data.datasets[0].datalabels.display).toBe("auto");

  FFI.destroyChartImpl(chartCo);
});

// ============================================================================
// #30 Mixed charts — per-dataset type override
// ============================================================================

test("#30 mixed chart: bar dataset with type override inside a line chart", () => {
  const canvasMix = makeCanvas();
  const cfg = {
    type: "line",
    data: {
      labels: ["A", "B", "C"],
      datasets: [
        { label: "line-ds", data: [1, 2, 3] },
        { label: "bar-ds", data: [4, 5, 6], type: "bar" },
      ],
    },
    options: { responsive: false, animation: false, events: [] },
  };

  const chartMix = FFI.createChartImpl(canvasMix, cfg);

  // Line dataset inherits top-level type
  expect(chartMix.data.datasets[0].type).toBeUndefined();
  // Bar dataset has its own type
  expect(chartMix.data.datasets[1].type).toBe("bar");
  // Chart rendered without error — both controllers loaded
  expect(chartMix.data.datasets.length).toBe(2);

  FFI.destroyChartImpl(chartMix);
});

// ============================================================================
// #32 segment on JSON path + #33 getVisibleDatasetCount
// ============================================================================

test("#32 segment field survives on the JSON path (no overlay needed)", () => {
  // Previously segment went through the overlay path exclusively.
  // After #32 it goes through the JSON path via unsafeCoerce, same
  // as datalabels. Function properties survive because no JSON.stringify.
  const canvasSeg = makeCanvas();
  const mySegment = {
    borderColor(ctx) {
      return ctx && ctx.p1DataIndex % 2 === 0 ? "#ff0000" : "#0000ff";
    },
    borderDash: [6, 4],
  };

  const cfg = {
    type: "line",
    data: {
      labels: ["a", "b", "c", "d"],
      datasets: [{ label: "seg", data: [1, 2, 3, 4], segment: mySegment }],
    },
    options: { responsive: false, animation: false, events: [] },
  };

  // Use plain createChartImpl (NOT createChartWithCallbacksImpl) to
  // prove no overlay path is needed.
  const chartSeg = FFI.createChartImpl(canvasSeg, cfg);

  expect(chartSeg.data.datasets[0].segment).toBe(mySegment);
  expect(typeof chartSeg.data.datasets[0].segment.borderColor).toBe(
    "function",
  );
  expect(chartSeg.data.datasets[0].segment.borderDash).toEqual([6, 4]);
  expect(
    chartSeg.data.datasets[0].segment.borderColor({ p1DataIndex: 0 }),
  ).toBe("#ff0000");

  FFI.destroyChartImpl(chartSeg);
});

test("#33 getVisibleDatasetCountImpl returns the visible dataset count", () => {
  const canvasVis = makeCanvas();
  const cfg = {
    type: "bar",
    data: {
      labels: ["A", "B"],
      datasets: [
        { label: "ds1", data: [1, 2] },
        { label: "ds2", data: [3, 4] },
        { label: "ds3", data: [5, 6] },
      ],
    },
    options: { responsive: false, animation: false, events: [] },
  };

  const chartVis = FFI.createChartImpl(canvasVis, cfg);

  // All three datasets visible initially
  expect(FFI.getVisibleDatasetCountImpl(chartVis)).toBe(3);

  // Hide one dataset
  FFI.setDatasetVisibilityImpl(chartVis, 1, false);
  chartVis.update();
  expect(FFI.getVisibleDatasetCountImpl(chartVis)).toBe(2);

  // Restore it
  FFI.setDatasetVisibilityImpl(chartVis, 1, true);
  chartVis.update();
  expect(FFI.getVisibleDatasetCountImpl(chartVis)).toBe(3);

  FFI.destroyChartImpl(chartVis);
});

test("destroyChartImpl marks the chart as destroyed", () => {
  // Chart.js sets various internal state on destroy. Rather than testing
  // internals, verify that destroying twice doesn't crash the second call
  // (idempotency is a reasonable contract).
  FFI.destroyChartImpl(chart);
  // Second destroy should be a no-op or safely ignored.
  expect(() => FFI.destroyChartImpl(chart)).not.toThrow();
  chart = null; // Prevent afterEach from double-destroying
});
