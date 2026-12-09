// Plays games in JavaScript, and prints what came of them.
import { readFileSync } from 'node:fs';
import { pathToFileURL } from 'node:url';
import { resolve } from 'node:path';

const [module, rules = 'assets/text/game.json'] = process.argv.slice(2);
const { fingerprint } = await import(pathToFileURL(resolve(module)).href);
for (let seed = 1; seed <= 3; seed++) console.log(fingerprint(readFileSync(rules, 'utf8'), seed));
