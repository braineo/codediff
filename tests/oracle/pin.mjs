import { resolve } from 'node:path';

export const commit = 'b761d86e2cfb74b72d397567fe525000887c1e76';
export const root = resolve(import.meta.dirname, '.cache', 'vscode-' + commit);
