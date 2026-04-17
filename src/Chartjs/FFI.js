import Chart from "chart.js/auto";

export const createChartImpl = function (canvasElement, configJson) {
  return new Chart(canvasElement, configJson);
};

export const updateChartImpl = function (chart, configJson, mode) {
  chart.data = configJson.data;
  if (configJson.options) {
    chart.options = configJson.options;
  }
  chart.update(mode === null ? undefined : mode);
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

  // Animation callbacks
  if (overlays.animationOnProgress || overlays.animationOnComplete) {
    if (!config.options.animation) config.options.animation = {};
    if (overlays.animationOnProgress)
      config.options.animation.onProgress = overlays.animationOnProgress;
    if (overlays.animationOnComplete)
      config.options.animation.onComplete = overlays.animationOnComplete;
  }

  // Tooltip callbacks
  if (overlays.tooltipCallbacks) {
    if (!config.options.plugins) config.options.plugins = {};
    if (!config.options.plugins.tooltip) config.options.plugins.tooltip = {};
    if (!config.options.plugins.tooltip.callbacks)
      config.options.plugins.tooltip.callbacks = {};
    var tc = overlays.tooltipCallbacks;
    var tcKeys = [
      "label", "title", "footer",
      "beforeTitle", "afterTitle",
      "beforeBody", "afterBody",
      "beforeLabel", "afterLabel",
      "beforeFooter", "afterFooter",
      "labelColor", "labelTextColor", "labelPointStyle",
    ];
    for (var k = 0; k < tcKeys.length; k++) {
      if (tc[tcKeys[k]])
        config.options.plugins.tooltip.callbacks[tcKeys[k]] = tc[tcKeys[k]];
    }
  }

  // Tooltip-level functions (external, filter, itemSort)
  if (overlays.tooltipExternal || overlays.tooltipFilter || overlays.tooltipItemSort) {
    if (!config.options.plugins) config.options.plugins = {};
    if (!config.options.plugins.tooltip) config.options.plugins.tooltip = {};
    if (overlays.tooltipExternal)
      config.options.plugins.tooltip.external = overlays.tooltipExternal;
    if (overlays.tooltipFilter)
      config.options.plugins.tooltip.filter = overlays.tooltipFilter;
    if (overlays.tooltipItemSort)
      config.options.plugins.tooltip.itemSort = overlays.tooltipItemSort;
  }

  // Legend callbacks
  if (
    overlays.legendOnClick ||
    overlays.legendOnHover ||
    overlays.legendOnLeave ||
    overlays.legendLabelsFilter ||
    overlays.legendLabelsSort ||
    overlays.legendGenerateLabels
  ) {
    if (!config.options.plugins) config.options.plugins = {};
    if (!config.options.plugins.legend) config.options.plugins.legend = {};
    if (overlays.legendOnClick)
      config.options.plugins.legend.onClick = overlays.legendOnClick;
    if (overlays.legendOnHover)
      config.options.plugins.legend.onHover = overlays.legendOnHover;
    if (overlays.legendOnLeave)
      config.options.plugins.legend.onLeave = overlays.legendOnLeave;
    // Legend label callbacks
    if (overlays.legendLabelsFilter || overlays.legendLabelsSort || overlays.legendGenerateLabels) {
      if (!config.options.plugins.legend.labels)
        config.options.plugins.legend.labels = {};
      if (overlays.legendLabelsFilter)
        config.options.plugins.legend.labels.filter = overlays.legendLabelsFilter;
      if (overlays.legendLabelsSort)
        config.options.plugins.legend.labels.sort = overlays.legendLabelsSort;
      if (overlays.legendGenerateLabels)
        config.options.plugins.legend.labels.generateLabels = overlays.legendGenerateLabels;
    }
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

  // Scale lifecycle callbacks (keyed by scale ID)
  if (overlays.scaleCallbacks) {
    if (!config.options.scales) config.options.scales = {};
    var scIds = Object.keys(overlays.scaleCallbacks);
    for (var si = 0; si < scIds.length; si++) {
      var sid = scIds[si];
      if (!config.options.scales[sid]) config.options.scales[sid] = {};
      var slc = overlays.scaleCallbacks[sid];
      var slcKeys = Object.keys(slc);
      for (var sk = 0; sk < slcKeys.length; sk++) {
        config.options.scales[sid][slcKeys[sk]] = slc[slcKeys[sk]];
      }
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

export const stopChartImpl = function (chart) {
  return chart.stop();
};

export const toBase64ImageImpl = function (chart, type, quality) {
  return chart.toBase64Image(
    type === null ? undefined : type,
    quality === null ? undefined : quality,
  );
};

export const setDatasetVisibilityImpl = function (chart, index, visible) {
  chart.setDatasetVisibility(index, visible);
};

export const isDatasetVisibleImpl = function (chart, index) {
  return chart.isDatasetVisible(index);
};

export const hideImpl = function (chart, datasetIndex, dataIndex) {
  chart.hide(datasetIndex, dataIndex === null ? undefined : dataIndex);
};

export const showImpl = function (chart, datasetIndex, dataIndex) {
  chart.show(datasetIndex, dataIndex === null ? undefined : dataIndex);
};

export const renderChartImpl = function (chart) {
  chart.render();
};

export const resetChartImpl = function (chart) {
  chart.reset();
};

export const resizeChartImpl = function (chart, width, height) {
  chart.resize(
    width === null ? undefined : width,
    height === null ? undefined : height,
  );
};

export const clearChartImpl = function (chart) {
  return chart.clear();
};

export const getDatasetMetaImpl = function (chart, datasetIndex) {
  return chart.getDatasetMeta(datasetIndex);
};

export const getElementsAtEventForModeImpl = function (
  chart,
  event,
  mode,
  options,
  useFinalPosition,
) {
  return chart.getElementsAtEventForMode(event, mode, options, useFinalPosition);
};

export const updateChartWithCallbacksImpl = function (
  chart,
  configJson,
  overlays,
  mode,
) {
  var config = JSON.parse(JSON.stringify(configJson));
  mergeOverlays(config, overlays);
  chart.data = config.data;
  if (config.options) {
    chart.options = config.options;
  }
  chart.update(mode === null ? undefined : mode);
};
