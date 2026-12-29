// Starts `shsc lsp` and connects it to the editor.
const fs = require("fs");
const os = require("os");
const path = require("path");
const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

function program() {
  const set = vscode.workspace.getConfiguration("shsc").get("path");
  if (set) return set.replace(/^~(?=\/)/, os.homedir());
  // The PATH of a remote window often lacks ~/.local/bin.
  const dirs = (process.env.PATH || "").split(path.delimiter);
  dirs.push(path.join(os.homedir(), ".local/bin"));
  return dirs.map((d) => path.join(d, "shsc")).find((f) => fs.existsSync(f)) || "shsc";
}

async function start() {
  const command = program();
  const files = vscode.workspace.createFileSystemWatcher("**/*.{hs,lhs,cabal}");
  client = new LanguageClient(
    "shsc",
    "shsc",
    { command, args: ["lsp"] },
    {
      documentSelector: [{ scheme: "file", language: "haskell" }],
      synchronize: { fileEvents: files },
      initializationOptions: { sourceDirs: vscode.workspace.getConfiguration("shsc").get("sourceDirs") },
    }
  );
  try {
    await client.start();
  } catch (e) {
    vscode.window.showErrorMessage(`shsc could not start (${command}). Set "shsc.path" to the program. ${e.message}`);
  }
}

exports.activate = async (context) => {
  context.subscriptions.push(
    vscode.commands.registerCommand("shsc.restart", async () => {
      await client?.stop().catch(() => {});
      await start();
    }),
    vscode.workspace.onDidChangeConfiguration((e) => {
      if (e.affectsConfiguration("shsc")) vscode.commands.executeCommand("shsc.restart");
    })
  );
  await start();
};
exports.deactivate = () => client?.stop();
