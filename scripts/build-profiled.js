const {execFileSync} = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

module.exports = function buildProfiled(target) {
  const host = execFileSync('rustc', ['-vV'], {encoding: 'utf8'}).match(/^host: (.+)$/m)[1];

  if (host !== target) {
    throw new Error(`Training requires a native build (host ${host}, target ${target})`);
  }

  const sysroot = execFileSync('rustc', ['--print', 'sysroot'], {encoding: 'utf8'}).trim();
  const windows = process.platform === 'win32';
  const tools = path.join(sysroot, 'lib', 'rustlib', host, 'bin');
  const profdata = path.join(tools, windows ? 'llvm-profdata.exe' : 'llvm-profdata');

  if (!fs.existsSync(profdata)) {
    throw new Error('Install the matching LLVM tools with rustup component add llvm-tools-preview');
  }

  const bindings = {
    'aarch64-apple-darwin': ['liblightningcss_node.dylib', 'lightningcss.darwin-arm64.node'],
    'x86_64-pc-windows-msvc': ['lightningcss_node.dll', 'lightningcss.win32-x64-msvc.node'],
    'x86_64-unknown-linux-gnu': ['liblightningcss_node.so', 'lightningcss.linux-x64-gnu.node'],
  };

  if (!bindings[target]) {
    throw new Error(`Unsupported training target: ${target}`);
  }

  const [library, binding] = bindings[target];
  const cli = windows ? 'lightningcss.exe' : 'lightningcss';
  const products = [
    {args: ['-p', 'lightningcss_node'], artifact: library, name: binding, cold: 999990, benefit: 120},
    {args: ['--features', 'cli'], artifact: cli, name: cli, cold: 999000, benefit: 40},
  ];

  // jemalloc's configure script splits profile paths when the checkout contains spaces
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'lightningcss-pgo-'));
  const trainer = path.join(__dirname, 'train.js');

  function build({args, artifact}, flags) {
    // Append to Cargo's target flags so we keep static CRT linkage and GNU nodelete
    const config = `target.${target}.rustflags=${JSON.stringify(flags)}`;
    execFileSync('cargo', [
      'build', '--locked', '--release', '--target', target, '--target-dir', dir,
      '--config', 'profile.release.opt-level="s"', '--config', config, ...args,
    ], {stdio: 'inherit'});

    return path.join(dir, target, 'release', artifact);
  }

  try {
    for (const product of products) {
      const {name} = product;
      const raw = path.join(dir, name + '.raw');
      const instrumented = path.join(dir, name);
      fs.mkdirSync(raw);
      fs.copyFileSync(build(product, [`-Cprofile-generate=${dir}`]), instrumented);
      execFileSync(process.execPath, [trainer, instrumented], {
        env: {...process.env, LLVM_PROFILE_FILE: path.join(raw, '%m-%p.profraw')},
        stdio: 'inherit',
      });
      execFileSync(profdata, [
        'merge', '--failure-mode=any', '-o', path.join(dir, name + '.profdata'), raw,
      ], {stdio: 'inherit'});
    }

    for (const product of products) {
      const {name, cold, benefit} = product;
      const profile = path.join(dir, name + '.profdata');

      // Default PGO inlines large CSS handlers into their callers, growing both binaries
      const flags = [
        `-Cprofile-use=${profile}`,
        '-Cllvm-args=-pgso-lwss-only=false',
        '-Cllvm-args=-inline-threshold=25',
        `-Cllvm-args=-profile-summary-cutoff-cold=${cold}`,
        '-Cllvm-args=-hot-callsite-threshold=100',
        '-Cllvm-args=-locally-hot-callsite-threshold=100',
      ];

      if (target === 'aarch64-apple-darwin') {
        // Less aggressive outlining keeps CSS Modules and declaration visitors fast
        flags.push(
          '-Cllvm-args=-enable-machine-outliner=conservative-pgo',
          `-Cllvm-args=-outliner-benefit-threshold=${benefit}`,
        );
      }

      fs.copyFileSync(build(product, flags), name);
      execFileSync(process.execPath, [trainer, name], {stdio: 'inherit'});
    }
  } finally {
    fs.rmSync(dir, {recursive: true, force: true});
  }
};
