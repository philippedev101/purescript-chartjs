import Chart from "chart.js/auto";

export const createChartImpl = function (canvasElement, configJson) {
  return new Chart(canvasElement, configJson);
};

export const updateChartImpl = function (chart, configJson) {
  chart.data = configJson.data;
  if (configJson.options) {
    chart.options = configJson.options;
  }
  chart.update();
};

export const destroyChartImpl = function (chart) {
  chart.destroy();
};

// Merge callbacks/overlays into a config object.
// Mutates config in place.
function mergeOverlays(config, overlays) {
  if (!config.options) config.options = {};

  // Chart-level callbacks
  if (overlays.onClick) config.options.onClick = overlays.onClick;
  if (overlays.onHover) config.options.onHover = overlays.onHover;
  if (overlays.onResize) config.options.onResize = overlays.onResize;

  // Tooltip callbacks
  if (overlays.tooltipCallbacks) {
    if (!config.options.plugins) config.options.plugins = {};
    if (!config.options.plugins.tooltip) config.options.plugins.tooltip = {};
    if (!config.options.plugins.tooltip.callbacks)
      config.options.plugins.tooltip.callbacks = {};
    var tc = overlays.tooltipCallbacks;
    if (tc.label)
      config.options.plugins.tooltip.callbacks.label = tc.label;
    if (tc.title)
      config.options.plugins.tooltip.callbacks.title = tc.title;
    if (tc.footer)
      config.options.plugins.tooltip.callbacks.footer = tc.footer;
  }

  // Legend callbacks
  if (
    overlays.legendOnClick ||
    overlays.legendOnHover ||
    overlays.legendOnLeave
  ) {
    if (!config.options.plugins) config.options.plugins = {};
    if (!config.options.plugins.legend) config.options.plugins.legend = {};
    if (overlays.legendOnClick)
      config.options.plugins.legend.onClick = overlays.legendOnClick;
    if (overlays.legendOnHover)
      config.options.plugins.legend.onHover = overlays.legendOnHover;
    if (overlays.legendOnLeave)
      config.options.plugins.legend.onLeave = overlays.legendOnLeave;
  }

  // Tick callbacks (keyed by scale ID)
  if (overlays.tickCallbacks) {
    if (!config.options.scales) config.options.scales = {};
    var scaleIds = Object.keys(overlays.tickCallbacks);
    for (var i = 0; i < scaleIds.length; i++) {
      var scaleId = scaleIds[i];
      if (!config.options.scales[scaleId])
        config.options.scales[scaleId] = {};
      if (!config.options.scales[scaleId].ticks)
        config.options.scales[scaleId].ticks = {};
      config.options.scales[scaleId].ticks.callback =
        overlays.tickCallbacks[scaleId];
    }
  }

  // Dataset overlays (for non-JSON values like gradients/patterns)
  if (overlays.datasetOverlays && config.data && config.data.datasets) {
    for (var j = 0; j < overlays.datasetOverlays.length; j++) {
      if (j < config.data.datasets.length) {
        Object.assign(config.data.datasets[j], overlays.datasetOverlays[j]);
      }
    }
  }
}

export const createChartWithCallbacksImpl = function (
  canvasElement,
  configJson,
  overlays,
) {
  // Deep clone the JSON config so we can mutate it safely
  var config = JSON.parse(JSON.stringify(configJson));
  mergeOverlays(config, overlays);
  return new Chart(canvasElement, config);
};

export const updateChartWithCallbacksImpl = function (
  chart,
  configJson,
  overlays,
) {
  var config = JSON.parse(JSON.stringify(configJson));
  mergeOverlays(config, overlays);
  chart.data = config.data;
  if (config.options) {
    chart.options = config.options;
  }
  chart.update();
};
