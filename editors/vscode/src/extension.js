// Starts `shsc lsp` and connects it to the editor.
const fs = require("fs");
const os = require("os");
const path = require("path");
const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

const INSTALL = "brew install gloomweaver/tap/shsc";

// The program to start, or nothing when there is none.
function program() {
  const set = vscode.workspace.getConfiguration("shsc").get("path");
  if (set) return set.replace(/^~(?=\/)/, os.homedir());
  // The PATH of a remote window often lacks ~/.local/bin, and that of an editor
  // started from the Dock lacks the folders of Homebrew.
  const dirs = (process.env.PATH || "").split(path.delimiter).filter(Boolean);
  dirs.push(path.join(os.homedir(), ".local/bin"), "/opt/homebrew/bin", "/usr/local/bin", "/home/linuxbrew/.linuxbrew/bin");
  return dirs.map((d) => path.join(d, "shsc")).find((f) => fs.existsSync(f));
}

// Does not wait for an answer: the message may stay for hours.
async function missing(set) {
  const text = set ? `There is no shsc at ${set}, where the setting "shsc.path" looks for it.` : "shsc is not installed.";
  const choice = await vscode.window.showErrorMessage(`${text} Install it with "${INSTALL}", then run "shsc: Restart Language Server".`, "Copy Command", "Open Settings");
  if (choice === "Copy Command") await vscode.env.clipboard.writeText(INSTALL);
  if (choice === "Open Settings") await vscode.commands.executeCommand("workbench.action.openSettings", "shsc.path");
}

async function start() {
  client = undefined;
  const command = program();
  if (!command || (path.isAbsolute(command) && !fs.existsSync(command))) {
    missing(command);
    return;
  }
  const files = vscode.workspace.createFileSystemWatcher("**/*.{hs,lhs,cabal}");
  client = new LanguageClient(
    "shsc",
    "shsc",
    { command, args: ["lsp"] },
    {
      documentSelector: ["haskell", "literate haskell"].map((language) => ({ scheme: "file", language })),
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
