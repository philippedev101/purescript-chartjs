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
