// Node harness for inst/transport/shim.js (review finding 9).
// Loads the shim with a fake WebSocket + window, feeds frames BEFORE
// handlers are registered, then registers handlers and checks delivery.
// Usage: node test-shim-node.js /path/to/shim.js
// Prints "SHIM TEST PASS" and exits 0 on success; FAIL + exit 1 otherwise.
"use strict";
const fs = require("fs");
const vm = require("vm");

const shimPath = process.argv[2];
if (!shimPath) { console.error("usage: node test-shim-node.js <shim.js>"); process.exit(1); }

function fail(msg) { console.log("SHIM TEST FAIL: " + msg); process.exit(1); }

let socket = null;
const warnings = [];
function FakeWebSocket(url) {
  socket = this;
  this.url = url;
  this.readyState = 1;
  this.sent = [];
}
FakeWebSocket.prototype.send = function(text) { this.sent.push(text); };

const sandbox = {
  WebSocket: FakeWebSocket,
  window: { location: { href: "http://127.0.0.1:9999/tok123/",
                        replaced: [],
                        replace: function(u) { this.replaced.push(u); } },
            listeners: {},
            addEventListener: function(type, fn) { this.listeners[type] = fn; } },
  document: { title: "orig" },
  setTimeout: function(fn, ms) { setTimeout(fn, ms); },
  console: { warn: function() { warnings.push([].slice.call(arguments).join(" ")); },
             log: function() {}, error: function() {} },
  JSON: JSON
};
vm.createContext(sandbox);
vm.runInContext(fs.readFileSync(shimPath, "utf8"), sandbox, { filename: shimPath });

if (!socket) fail("shim did not open a WebSocket");
if (socket.url !== "ws://127.0.0.1:9999/tok123/") fail("bad ws URL: " + socket.url);
if (typeof socket.onmessage !== "function") fail("onmessage not attached on load");
if (!sandbox.window.Shiny) fail("window.Shiny not defined");

const delivered = { early: [], late: [], other: [] };

// 1. frames arrive BEFORE any handler is registered (two types interleaved)
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 1 } }) });
socket.onmessage({ data: JSON.stringify({ type: "other", message: { n: 9 } }) });
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 2 } }) });
if (delivered.early.length !== 0) fail("handler ran before registration");

// 2. registering "early" delivers only up to the first frame without a
// handler: early 2 arrived after other 9 and must wait for it
sandbox.window.Shiny.addCustomMessageHandler("early", function(m) { delivered.early.push(m.n); });
if (JSON.stringify(delivered.early) !== "[1]")
  fail("frame delivered ahead of an earlier one: " + JSON.stringify(delivered.early));

// 3. a frame arriving while the queue is blocked waits behind it too
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 3 } }) });
if (JSON.stringify(delivered.early) !== "[1]")
  fail("new frame overtook the queue: " + JSON.stringify(delivered.early));

// 4. registering "other" releases the rest, in arrival order
const order = [];
sandbox.window.Shiny.addCustomMessageHandler("other", function(m) {
  delivered.other.push(m.n);
  order.push("other" + m.n + "@early" + delivered.early.length);
});
if (JSON.stringify(delivered.other) !== "[9]") fail("second type queue broken");
if (JSON.stringify(order) !== '["other9@early1"]') fail("other ran out of order: " + order);
if (JSON.stringify(delivered.early) !== "[1,2,3]")
  fail("queued frames not delivered in order: " + JSON.stringify(delivered.early));

// 5. re-registering a handler must not replay already-delivered frames
sandbox.window.Shiny.addCustomMessageHandler("early", function(m) { delivered.late.push(m.n); });
if (delivered.late.length !== 0) fail("frames replayed on re-registration");
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 4 } }) });
if (JSON.stringify(delivered.late) !== "[4]") fail("replacement handler not used");

// 5a. run-to-completion: a handler that registers the next frame's handler
// returns before that frame runs
const trace = [];
socket.onmessage({ data: JSON.stringify({ type: "ra", message: {} }) });
socket.onmessage({ data: JSON.stringify({ type: "rb", message: {} }) });
sandbox.window.Shiny.addCustomMessageHandler("ra", function() {
  trace.push("ra-start");
  sandbox.window.Shiny.addCustomMessageHandler("rb", function() { trace.push("rb"); });
  trace.push("ra-end");
});
if (JSON.stringify(trace) !== '["ra-start","ra-end","rb"]')
  fail("handler re-entered: " + JSON.stringify(trace));

// 5a'. a throwing handler does not stall the frames behind it
socket.onmessage({ data: JSON.stringify({ type: "boom", message: {} }) });
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 40 } }) });
sandbox.window.Shiny.addCustomMessageHandler("boom", function() { throw new Error("x"); });
if (JSON.stringify(delivered.late) !== "[4,40]") fail("throwing handler stalled the queue");

// 5b. a type nobody registers blocks only until the page has loaded;
// then it is dropped and the frames behind it are delivered
// (an Object.prototype name such as toString is not a handler either)
socket.onmessage({ data: JSON.stringify({ type: "nobody", message: {} }) });
socket.onmessage({ data: JSON.stringify({ type: "toString", message: {} }) });
socket.onmessage({ data: JSON.stringify({ type: "early", message: { n: 5 } }) });
if (JSON.stringify(delivered.late) !== "[4,40]") fail("frame overtook an unhandled one");
if (typeof sandbox.window.listeners.load !== "function") fail("no load listener");
sandbox.window.listeners.load();
if (JSON.stringify(delivered.late) !== "[4,40,5]") fail("load did not release the queue");
if (warnings.length !== 2 || !/toString/.test(warnings[1]))
  fail("unhandled frames not dropped with a warning: " + JSON.stringify(warnings));

// 6. setInputValue posts a frame over the socket
sandbox.window.Shiny.setInputValue("ready", true);
if (socket.sent.length !== 1) fail("setInputValue did not send");
const frame = JSON.parse(socket.sent[0]);
if (frame.name !== "ready" || frame.value !== true) fail("bad input frame");

// 7. the igvR handler answers ping with a browserResponse input frame
socket.onmessage({ data: JSON.stringify({ type: "igvR",
  message: { cmd: "ping", id: "p1", payload: 0 } }) });
if (socket.sent.length !== 2) fail("ping did not reply");
const pong = JSON.parse(socket.sent[1]);
if (pong.name !== "browserResponse.p1" || pong.value !== "pong")
  fail("bad ping reply: " + socket.sent[1]);

// 8. setWindowTitle sets document.title and replies
socket.onmessage({ data: JSON.stringify({ type: "igvR",
  message: { cmd: "setWindowTitle", id: "t1", payload: { title: "new title" } } }) });
if (sandbox.document.title !== "new title") fail("document.title not set");
const titleReply = JSON.parse(socket.sent[2]);
if (titleReply.name !== "browserResponse.t1") fail("bad title reply");

// 9. an unknown command gets an explicit error reply, not silence
socket.onmessage({ data: JSON.stringify({ type: "igvR",
  message: { cmd: "bogus", id: "b1", payload: "" } }) });
const bogusReply = JSON.parse(socket.sent[3]);
if (bogusReply.name !== "browserResponse.b1" ||
    !/unsupported igvR command/.test(bogusReply.value))
  fail("unknown command not answered");

// 9b. IGVS-57: a navigate frame moves THIS tab to the given URL via
// window.location.replace (no new tab, no reply frame expected)
const sentBeforeNavigate = socket.sent.length;
socket.onmessage({ data: JSON.stringify({ type: "navigate",
  message: { url: "http://127.0.0.1:8888/newtok/" } }) });
if (JSON.stringify(sandbox.window.location.replaced) !==
    '["http://127.0.0.1:8888/newtok/"]')
  fail("navigate did not call window.location.replace with the url: " +
       JSON.stringify(sandbox.window.location.replaced));
if (socket.sent.length !== sentBeforeNavigate)
  fail("navigate sent an unexpected reply frame");

// 10. a delayed ping replies only after the delay (async)
socket.onmessage({ data: JSON.stringify({ type: "igvR",
  message: { cmd: "ping", id: "p2", payload: 30 } }) });
if (socket.sent.length !== 4) fail("delayed ping replied immediately");
setTimeout(function() {
  if (socket.sent.length !== 5) fail("delayed ping never replied");
  const late = JSON.parse(socket.sent[4]);
  if (late.name !== "browserResponse.p2" || late.value !== "pong")
    fail("bad delayed ping reply");
  console.log("SHIM TEST PASS");
}, 80);