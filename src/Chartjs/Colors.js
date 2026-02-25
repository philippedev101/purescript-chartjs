export const createLinearGradientImpl = function (canvas, bounds, stops) {
  var ctx = canvas.getContext("2d");
  var gradient = ctx.createLinearGradient(
    bounds.x0,
    bounds.y0,
    bounds.x1,
    bounds.y1,
  );
  for (var i = 0; i < stops.length; i++) {
    gradient.addColorStop(stops[i].offset, stops[i].color);
  }
  return gradient;
};

export const createRadialGradientImpl = function (canvas, params, stops) {
  var ctx = canvas.getContext("2d");
  var gradient = ctx.createRadialGradient(
    params.x0,
    params.y0,
    params.r0,
    params.x1,
    params.y1,
    params.r1,
  );
  for (var i = 0; i < stops.length; i++) {
    gradient.addColorStop(stops[i].offset, stops[i].color);
  }
  return gradient;
};

export const createPatternImpl = function (canvas, image, repetition) {
  var ctx = canvas.getContext("2d");
  return ctx.createPattern(image, repetition);
};
