// igvR transport shim (internal, not part of igvR's exported API).
// Gives igvShiny.js the two Shiny calls it uses, over one WebSocket to the
// igvR httpuv server. No Shiny.outputBindings, so htmlwidgets stays in
// static (non-Shiny) mode and renders the widget from its JSON spec.
// The page URL carries the per-session token (path segment, or ?token=);
// the WebSocket URL is the page URL with the scheme swapped to ws(s).
(function() {
  var handlers = {};
  var pending = {};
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
    if (handler) {
      handler(frame.message);
    } else {
      // igvShiny.js registers handlers after this script runs; frames
      // that arrive first are queued per type, delivered on registration
      if (!pending[frame.type]) pending[frame.type] = [];
      pending[frame.type].push(frame.message);
    }
  };
  window.Shiny = {
    addCustomMessageHandler: function(type, handler) {
      handlers[type] = handler;
      var queued = pending[type];
      if (queued) {
        delete pending[type];
        queued.forEach(function(message) { handler(message); });
      }
    },
    setInputValue: function(name, value, opts) { post({name: name, value: value}); }
  };
  // BrowserViz-protocol requests the widget transport answers here, in
  // the page (M2 stage 2): ping and setWindowTitle. Registered through
  // the same queue as igvShiny.js's handlers; frames arriving first are
  // delivered on registration.
  window.Shiny.addCustomMessageHandler("igvR", function(message) {
    var reply = function(payload) {
      post({name: "browserResponse." + message.id, value: payload});
    };
    if (message.cmd === "ping") {
      var delay = Number(message.payload) || 0;
      if (delay > 0) setTimeout(function() { reply("pong"); }, delay);
      else reply("pong");
    } else if (message.cmd === "setWindowTitle") {
      document.title = message.payload.title;
      reply("");
    } else {
      reply("unsupported igvR command on the widget transport: " + message.cmd);
    }
  });
})();
