// igvR transport shim (internal, not part of igvR's exported API).
// Gives igvShiny.js the two Shiny calls it uses, over one WebSocket to the
// igvR httpuv server. No Shiny.outputBindings, so htmlwidgets stays in
// static (non-Shiny) mode and renders the widget from its JSON spec.
// The page URL carries the per-session token (path segment, or ?token=);
// the WebSocket URL is the page URL with the scheme swapped to ws(s).
(function() {
  var handlers = Object.create(null);
  // frames are delivered strictly in arrival order: a frame waits while
  // any earlier frame still has no handler (load(A), remove(A),
  // getTrackNames must not run as remove, getTrackNames, load)
  var pending = [];
  var loaded = false;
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
  // deliver from the head of the queue while the head has a handler.
  // Once the page has loaded (every script, igvShiny.js included, has
  // registered its handlers) a frame nobody handles is dropped instead
  // of holding back the frames behind it.
  var draining = false;
  function drain() {
    // run-to-completion: a handler that registers a handler does not
    // start the next frame before it returns; the outer loop picks it up
    if (draining) return;
    draining = true;
    try {
      while (pending.length > 0) {
        var frame = pending[0];
        var handler = handlers[frame.type];
        if (!handler && !loaded) return;
        pending.shift();
        if (!handler) {
          console.warn("igvR shim: no handler for message type " + frame.type);
          continue;
        }
        try {
          handler(frame.message);
        } catch (e) {
          // a failing handler must not stall the frames behind it
          console.error("igvR shim: handler for " + frame.type + " failed", e);
        }
      }
    } finally {
      draining = false;
    }
  }
  ws.onmessage = function(event) {
    pending.push(JSON.parse(event.data));
    drain();
  };
  if (typeof window.addEventListener === "function") {
    window.addEventListener("load", function() { loaded = true; drain(); });
  }
  window.Shiny = {
    addCustomMessageHandler: function(type, handler) {
      handlers[type] = handler;
      drain();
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
  // IGVS-57: move THIS tab to another transport's URL (setGenome
  // re-render, or rollback to the previous session). replace(), not
  // assign(): the dead page must not stay in the tab's history.
  window.Shiny.addCustomMessageHandler("navigate", function(message) {
    window.location.replace(message.url);
  });
})();
