// In a real VS Code: holds Ctrl over each character of some names and looks at what
// turns into a link, then double-clicks and looks at how much is selected.
//   xvfb-run -a node links.js CODE EXTENSIONS_DIR SHSC
const fs = require("fs");
const os = require("os");
const path = require("path");
const { spawn } = require("child_process");

const TEXT = `module Main where

import qualified Data.Map as M
import Data.List (foldl')

infixl 6 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a + b

my_name' :: Int -> Int
my_name' x = x

élan :: Int
élan = 1

main :: IO ()
main = do
  print (my_name' 3 <+> élan)
  print (M.toList (M.fromList [(foldl' (+) 0 [1], 'c')]))
`;
// Line, column where a name starts, and the whole of the link.
const NAMES = [
  [18, "my_name'", "my_name'"],
  [18, "<+>", "<+>"],
  [18, "élan", "élan"],
  [19, "M.toList", "M.toList"],
  [19, "foldl'", "foldl'"],
];
const sleep = (t) => new Promise((r) => setTimeout(r, t));

async function main() {
  const [code, extensions, shsc] = process.argv.slice(2);
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "shsc-links-"));
  const file = path.join(dir, "Main.hs");
  fs.writeFileSync(file, TEXT);
  fs.mkdirSync(path.join(dir, "data/User"), { recursive: true });
  const settings = {
    "shsc.path": path.resolve(shsc),
    "editor.multiCursorModifier": "alt", "workbench.startupEditor": "none", "editor.inlayHints.enabled": "off",
    "editor.codeLens": false, "editor.minimap.enabled": false, "editor.stickyScroll.enabled": false,
  };
  fs.writeFileSync(path.join(dir, "data/User/settings.json"), JSON.stringify(settings));
  const port = 9300 + (process.pid % 500);
  const args = ["--no-sandbox", "--disable-gpu", "--disable-workspace-trust", "--skip-welcome", "--skip-release-notes",
    `--user-data-dir=${dir}/data`, `--extensions-dir=${path.resolve(extensions)}`, `--remote-debugging-port=${port}`, dir, file];
  const app = spawn(code, args, { stdio: "ignore", detached: true });
  let bad = 0;
  try {
    let page;
    for (let i = 0; i < 100 && !page; i++) {
      await sleep(200);
      const l = await fetch(`http://127.0.0.1:${port}/json`).then((r) => r.json()).catch(() => []);
      page = l.find((p) => p.type === "page" && p.url.includes("workbench"));
    }
    const ws = new WebSocket(page.webSocketDebuggerUrl);
    await new Promise((r) => (ws.onopen = r));
    let id = 0;
    const waiting = new Map();
    ws.onmessage = (m) => {
      const j = JSON.parse(m.data);
      waiting.get(j.id)?.(j.result);
    };
    const call = (method, params) => new Promise((r) => (waiting.set(++id, r), ws.send(JSON.stringify({ id, method, params }))));
    const js = async (e) => (await call("Runtime.evaluate", { expression: e, returnByValue: true })).result.value;
    // Where a character is on the screen.
    const place = (line, col) => js(`(() => {
      const l = [...document.querySelectorAll(".editor-instance .view-lines .view-line")].sort((a, b) => a.offsetTop - b.offsetTop)[${line - 1}];
      if (!l) return null;
      let n = ${col};
      const w = document.createTreeWalker(l, NodeFilter.SHOW_TEXT);
      for (let t; (t = w.nextNode()); n -= t.length) if (n < t.length) {
        const r = document.createRange(); r.setStart(t, n); r.setEnd(t, n + 1);
        const b = r.getBoundingClientRect(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 };
      }
      return null;
    })()`);
    const links = `[...document.querySelectorAll(".goto-definition-link")].map((e) => e.textContent).join("").replaceAll("\\u00a0", " ")`;
    for (let i = 0; i < 100 && !(await place(19, 5)); i++) await sleep(200);
    await sleep(3000);
    // The first click only gives the editor the focus.
    const corner = await place(1, 0);
    for (const type of ["mousePressed", "mouseReleased"])
      await call("Input.dispatchMouseEvent", { type, ...corner, button: "left", clickCount: 1 });
    await sleep(500);
    for (const [line, name, want] of NAMES) {
      const start = TEXT.split("\n")[line - 1].indexOf(name);
      for (let k = 0; k < name.length; k++) {
        const p = await place(line, start + k);
        const mouse = (x, y, modifiers) => call("Input.dispatchMouseEvent", { type: "mouseMoved", x, y, modifiers });
        await call("Input.dispatchKeyEvent", { type: "keyUp", key: "Control", code: "ControlLeft", windowsVirtualKeyCode: 17 });
        await mouse(p.x, p.y + 120, 0);
        await mouse(p.x, p.y, 0);
        await call("Input.dispatchKeyEvent", { type: "keyDown", key: "Control", code: "ControlLeft", windowsVirtualKeyCode: 17, modifiers: 2 });
        await mouse(p.x, p.y, 2);
        let got = "";
        for (let i = 0; i < 12 && !got; i++) {
          await sleep(50);
          got = await js(links);
        }
        if (got !== want) bad++;
        console.log(`${got === want ? "ok " : "BAD"} ${name} at ${name[k]}: ${JSON.stringify(got)}`);
        // A double click selects the word, which has no qualifier.
        const word = name.startsWith("M.") ? (k < 1 ? "M" : k < 2 ? "." : name.slice(2)) : name;
        await call("Input.dispatchKeyEvent", { type: "keyUp", key: "Control", code: "ControlLeft", windowsVirtualKeyCode: 17 });
        let n;
        // The very first double click sometimes does nothing, whatever the word.
        for (let t = 0; t < 2 && !n; t++) {
          for (const clickCount of [1, 2])
            for (const type of ["mousePressed", "mouseReleased"])
              await call("Input.dispatchMouseEvent", { type, x: p.x, y: p.y, button: "left", clickCount });
          for (let i = 0; i < 12 && n !== word.length; i++) {
            await sleep(50);
            n = await js(`+(document.querySelector(".statusbar").textContent.match(/\\((\\d+) selected/) || [])[1]`);
          }
        }
        if (n !== word.length) bad++, console.log(`BAD ${name} at ${name[k]}: ${n} characters selected`);
        await sleep(500);
      }
    }
    ws.close();
  } finally {
    process.kill(-app.pid);
    await sleep(500);
    fs.rmSync(dir, { recursive: true, force: true });
  }
  process.exit(bad ? 1 : 0);
}
main();
