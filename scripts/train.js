const {execFileSync} = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const binary = path.resolve(process.argv[2]);
const docs = path.resolve(__dirname, '../website/docs.css');
const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'lightningcss-'));

async function train() {
  let utilities = path.join(dir, 'utilities.css');
  let css = '';

  for (let i = 1; i <= 256; i++) {
    css += `
      .p-${i} { padding: ${i / 4}rem }
      .col-${i} { flex: 0 0 calc(100% / ${i}); order: ${i} }
      .card-${i} {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(${i}px, 1fr));
        margin-inline: var(--gap, 1rem);
        background: linear-gradient(45deg, #fff, hsl(${i} 80% 60%));
        transition: transform .2s ease-in-out;
        &:hover { transform: translateX(${i}px); user-select: none }
      }
      @media (width >= ${i * 4}px) { .row-${i} { display: flex; gap: .5rem } }
    `;
  }

  fs.writeFileSync(utilities, css);

  if (binary.endsWith('.node')) {
    let {transform, transformStyleAttribute, bundle, bundleAsync} = require(binary);
    let targets = {safari: 13 << 16, chrome: 80 << 16, firefox: 78 << 16};

    for (let filename of [docs, utilities]) {
      let code = fs.readFileSync(filename);
      transform({filename, code});
      transform({filename, code, targets, minify: true});
      transform({filename, code, minify: true, sourceMap: true});
      transform({filename, code, targets, cssModules: true, analyzeDependencies: true});
    }

    let code = fs.readFileSync(docs);
    transform({
      filename: docs,
      code,
      visitor: {
        Length(length) {
          if (length.unit === 'px') {
            return {unit: 'rem', value: length.value / 16};
          }
        },
        Declaration(decl) {
          return decl;
        },
      },
    });
    transformStyleAttribute({code: Buffer.from('color: red; margin: 0px 2px'), minify: true});
    bundle({filename: docs, targets, minify: true});
    await bundleAsync({filename: docs, sourceMap: true});
  } else {
    let output = path.join(dir, 'output.css');

    for (let filename of [docs, utilities]) {
      execFileSync(binary, [filename, '-o', output]);
      execFileSync(binary, [filename, '-o', output, '-m', '-t', 'safari 13']);
      execFileSync(binary, [filename, '-o', output, '-m', '--sourcemap']);
    }

    execFileSync(binary, [utilities, '-o', output, '--css-modules']);
    execFileSync(binary, [docs, '-o', output, '-m', '--bundle']);
  }
}

train().finally(() => fs.rmSync(dir, {recursive: true, force: true}));
