import fs from 'node:fs';
import path from 'node:path';
import browserify from 'browserify';
import yaml from 'js-yaml';
import _ from 'underscore';
import compiler from './compiler.js';
import sourcify from './sourcify.js';
import uicompiler from './uicompiler.js';

const [source, output] = process.argv.slice(2).map(arg => path.resolve(arg));
const definitions = path.join(source, 'jamovi');
const templates = import.meta.dirname;
const analysis = path.join(definitions, 'psynet.a.yaml');
const results = path.join(definitions, 'psynet.r.yaml');
const ui = path.join(definitions, 'psynet.u.yaml');
const refs = yaml.load(fs.readFileSync(path.join(definitions, '00refs.yaml'), 'utf8')).refs;

fs.mkdirSync(output, { recursive: true });
compiler('PSYNET', analysis, results, path.join(templates, 'header.template'),
    path.join(output, 'psynet.h.R'), refs);
const packageTemplate = fs.readFileSync(path.join(templates, 'pkg.template'), 'utf8');
const packageHeader = _.template(packageTemplate)({ refs, imports: { sourcify } });
fs.writeFileSync(path.join(output, '00jmv.R'), packageHeader);

// Solid resolves event handlers relative to the generated UI source.
const uiSource = path.join(output, 'ui-source');
fs.mkdirSync(uiSource, { recursive: true });
const handlers = path.join(definitions, 'js', 'psynet.js');
fs.copyFileSync(handlers, path.join(uiSource, 'psynet.js'));
const entry = path.join(uiSource, 'psynet.src.js');
uicompiler(analysis, ui, handlers, 'psynet', path.join(templates, 'src.template'), entry);
const bundle = await new Promise((resolve, reject) => {
    browserify(entry, { standalone: 'module' }).bundle((error, buffer) => {
        if (error)
            reject(error);
        else
            resolve(buffer);
    });
});
fs.writeFileSync(path.join(output, 'psynet.js'), bundle);
