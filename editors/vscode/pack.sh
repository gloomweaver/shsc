#!/bin/bash
# Builds shsc.vsix in this folder, with the version of shsc. Needs Node, pnpm and
# Python 3.11; a .vsix is a zip file with a manifest.
set -euo pipefail
cd "$(dirname "$0")"
pnpm install --frozen-lockfile --silent
pnpm run --silent test > /dev/null || { pnpm run test; exit 1; }
pnpm run --silent build
python3 - <<'P'
import json, tomllib, zipfile
p = json.load(open("package.json"))
p["version"] = tomllib.load(open("../../Cargo.toml", "rb"))["workspace"]["package"]["version"]
manifest = f'''<?xml version="1.0" encoding="utf-8"?>
<PackageManifest Version="2.0.0" xmlns="http://schemas.microsoft.com/developer/vsx-schema/2011">
  <Metadata>
    <Identity Language="en-US" Id="{p["name"]}" Version="{p["version"]}" Publisher="{p["publisher"]}"/>
    <DisplayName>{p["displayName"]}</DisplayName>
    <Description xml:space="preserve">{p["description"]}</Description>
    <Categories>Programming Languages</Categories>
    <Properties>
      <Property Id="Microsoft.VisualStudio.Code.Engine" Value="{p["engines"]["vscode"]}"/>
      <Property Id="Microsoft.VisualStudio.Code.ExtensionKind" Value="workspace"/>
    </Properties>
  </Metadata>
  <Installation><InstallationTarget Id="Microsoft.VisualStudio.Code"/></Installation>
  <Dependencies/>
  <Assets><Asset Type="Microsoft.VisualStudio.Code.Manifest" Path="extension/package.json" Addressable="true"/></Assets>
</PackageManifest>'''
types = '''<?xml version="1.0" encoding="utf-8"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="json" ContentType="application/json"/><Default Extension="js" ContentType="application/javascript"/><Default Extension="vsixmanifest" ContentType="text/xml"/></Types>'''
with zipfile.ZipFile("shsc.vsix", "w", zipfile.ZIP_DEFLATED) as z:
    z.writestr("extension.vsixmanifest", manifest)
    z.writestr("[Content_Types].xml", types)
    z.writestr("extension/package.json", json.dumps(p, indent=2))
    for f in ["language.json", "haskell.tmLanguage.json", "dist/extension.js"]:
        z.write(f, "extension/" + f)
P
echo "$PWD/shsc.vsix"
