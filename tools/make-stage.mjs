import fs from 'node:fs';
import path from 'node:path';
import yaml from 'js-yaml';
const [source, compiled, out] = process.argv.slice(2).map(p=>path.resolve(p));
const dir = path.join(source,'jamovi');
const pkg = yaml.load(fs.readFileSync(path.join(dir,'0000.yaml'),'utf8'));
const a = yaml.load(fs.readFileSync(path.join(dir,'psynet.a.yaml'),'utf8'));
const item = pkg.analyses.find(a => a.name === 'psynet');
Object.assign(item,{title:a.title, name:a.name, ns:pkg.name,options:a.options,
  uijs:fs.readFileSync(path.join(compiled,'psynet.js'),'utf8'),category:a.category || 'analyses',
  menuGroup:a.menuGroup || pkg.name, menuTitle:a.menuTitle || a.title,
  description:a.description.main.split('\n\n')[0]});
pkg.rVersion = '4.5.0-x64';
pkg['build-time'] = new Date().toISOString();
const lite = JSON.parse(JSON.stringify(pkg));
for (const a of lite.analyses) {delete a.options;delete a.uijs;}
for (const sub of ['ui','data']) fs.mkdirSync(path.join(out,sub),{recursive:true});
for (const [name,data] of [['jamovi-full.yaml',pkg],['jamovi.yaml',lite]])
  fs.writeFileSync(path.join(out,name),'---\n'+yaml.dump(data)+'\n...\n');
fs.copyFileSync(path.join(dir,'00refs.yaml'),path.join(out,'refs.yaml'));
fs.copyFileSync(path.join(compiled,'psynet.js'),path.join(out,'ui','psynet.js'));
for (const {path:name} of pkg.datasets) fs.copyFileSync(path.join(source,'data',name),path.join(out,'data',name));
