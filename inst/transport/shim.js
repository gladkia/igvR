// igvR transport shim (internal, not part of igvR's exported API).
// Gives igvShiny.js the two Shiny calls it uses, over one WebSocket to the
// igvR httpuv server. No Shiny.outputBindings, so htmlwidgets stays in
// static (non-Shiny) mode and renders the widget from its JSON spec.
// The page URL carries the per-session token (path segment, or ?token=);
// the WebSocket URL is the page URL with the scheme swapped to ws(s).
(function() {
  var handlers = {};
  var outbox = [];
  var href = window.location.href.split("#")[0];
  var query = "";
  var qpos = href.indexOf("?");
  if (qpos !== -1) { query = href.slice(qpos); href = href.slice(0, qpos); }
  var url = href.replace(/^http/, "ws") + query;
  var ws = new WebSocket(url);
  function post(frame) {
    var text = JSON.stringify(frame);
    if (ws.readyState === 1) ws.send(text); else outbox.push(text);
  }
  ws.onopen = function() {
    outbox.forEach(function(text) { ws.send(text); });
    outbox = [];
  };
  ws.onmessage = function(event) {
    var frame = JSON.parse(event.data);
    var handler = handlers[frame.type];
    if (handler) handler(frame.message);
    else console.warn("igvR shim: no handler for " + frame.type);
  };
  window.Shiny = {
    addCustomMessageHandler: function(type, handler) { handlers[type] = handler; },
    setInputValue: function(name, value, opts) { post({name: name, value: value}); }
  };
})();
