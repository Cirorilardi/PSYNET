import fs from 'node:fs';
import path from 'node:path';
import yaml from 'js-yaml';

const [source, compiled, output] = process.argv.slice(2).map(arg => path.resolve(arg));
const definitions = path.join(source, 'jamovi');
const manifest = yaml.load(fs.readFileSync(path.join(definitions, '0000.yaml'), 'utf8'));
const analysis = yaml.load(fs.readFileSync(path.join(definitions, 'psynet.a.yaml'), 'utf8'));
const entry = manifest.analyses.find(item => item.name === analysis.name);
const ui = path.join(compiled, 'psynet.js');

Object.assign(entry, {
    title: analysis.title,
    name: analysis.name,
    ns: manifest.name,
    options: analysis.options,
    uijs: fs.readFileSync(ui, 'utf8'),
    category: analysis.category || 'analyses',
    menuGroup: analysis.menuGroup || manifest.name,
    menuTitle: analysis.menuTitle || analysis.title,
    description: analysis.description.main.split('\n\n')[0]
});
manifest.rVersion = '4.5.0-x64';
manifest['build-time'] = new Date().toISOString();

const summary = structuredClone(manifest);
for (const item of summary.analyses) {
    delete item.options;
    delete item.uijs;
}

for (const subdir of ['ui', 'data'])
    fs.mkdirSync(path.join(output, subdir), { recursive: true });

for (const [file, contents] of [['jamovi-full.yaml', manifest], ['jamovi.yaml', summary]]) {
    const document = '---\n' + yaml.dump(contents) + '\n...\n';
    fs.writeFileSync(path.join(output, file), document);
}

fs.copyFileSync(path.join(definitions, '00refs.yaml'), path.join(output, 'refs.yaml'));
fs.copyFileSync(ui, path.join(output, 'ui', 'psynet.js'));
for (const { path: file } of manifest.datasets)
    fs.copyFileSync(path.join(source, 'data', file), path.join(output, 'data', file));
