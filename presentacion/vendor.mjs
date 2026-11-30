import { copyFile, mkdir, readFile, writeFile } from 'node:fs/promises';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = dirname(fileURLToPath(import.meta.url));
const source = join(root, 'node_modules', 'reveal.js');
const target = join(root, 'vendor', 'reveal');
const installed = JSON.parse(await readFile(join(source, 'package.json'), 'utf8'));
const project = JSON.parse(await readFile(join(root, 'package.json'), 'utf8'));
if (installed.version !== project.dependencies['reveal.js']) {
  throw new Error('La versión instalada de Reveal.js no coincide con package.json.');
}

await mkdir(join(target, 'plugin'), { recursive: true });
for (const file of ['reset.css', 'reveal.css', 'reveal.js', 'plugin/notes.js']) {
  await copyFile(join(source, 'dist', file), join(target, file));
}
await copyFile(join(source, 'LICENSE'), join(target, 'LICENSE'));
await writeFile(join(target, 'version.json'), JSON.stringify({ version: installed.version }) + '\n');
