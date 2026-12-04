// electron-builder afterPack hook: on Linux, the packaged executable becomes a
// launcher script that starts the real binary with --no-sandbox when Chromium's
// sandbox cannot run.
//
// Chromium's sandbox needs either unprivileged user namespaces or a setuid-root
// chrome-sandbox helper. An AppImage is mounted nosuid, so the helper can never be
// setuid, and distributions that restrict unprivileged user namespaces through
// AppArmor (Ubuntu 24.04 and later, its flavours such as Lubuntu) leave no sandbox
// at all: Logseq then exits at start unless launched with --no-sandbox by hand.
// The launcher keeps the sandbox wherever a user namespace can be created.
const fs = require('fs')
const path = require('path')

const launcher = (binName) => `#!/bin/sh
here=$(dirname "$(readlink -f "$0")")
if command -v unshare >/dev/null 2>&1 && unshare --user --map-root-user true 2>/dev/null; then
  exec "$here/${binName}" "$@"
fi
exec "$here/${binName}" --no-sandbox "$@"
`

async function wrapLinuxExecutable (appOutDir, executableName) {
  const exe = path.join(appOutDir, executableName)
  const binName = `${executableName}.bin`
  const bin = path.join(appOutDir, binName)
  if (fs.existsSync(bin)) return
  fs.renameSync(exe, bin)
  fs.writeFileSync(exe, launcher(binName), { mode: 0o755 })
}

module.exports = async function afterPack (context) {
  if (context.electronPlatformName !== 'linux') return
  await wrapLinuxExecutable(context.appOutDir, context.packager.executableName)
}

module.exports.wrapLinuxExecutable = wrapLinuxExecutable
module.exports.launcher = launcher
