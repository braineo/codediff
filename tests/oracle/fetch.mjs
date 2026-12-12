// Fetch the source snapshot, never a floating branch or npm dist-tag.
import { execFileSync } from 'node:child_process';
import { mkdtempSync, mkdirSync, renameSync, rmSync, existsSync } from 'node:fs';
import { join } from 'node:path';
import { commit, root } from './pin.mjs';

if (!existsSync(root)) {
  mkdirSync('.cache', { recursive: true });
  const temp = mkdtempSync('.cache/fetch-');
  try {
    const archive = join(temp, 'vscode.tar.gz');
    execFileSync('curl', [
      '-fL', '--retry', '3', '-o', archive,
      'https://codeload.github.com/microsoft/vscode/tar.gz/' + commit,
    ], { stdio: 'inherit' });
    // Extract only sources, test inputs, and package metadata. No VS Code build required.
    const prefix = 'vscode-' + commit;
    execFileSync('tar', [
      '-xzf', archive, '-C', temp, prefix + '/src/vs', prefix + '/package.json',
      prefix + '/src/tsconfig.json', prefix + '/src/tsconfig.base.json',
    ], { stdio: 'inherit' });
    renameSync(join(temp, prefix), root);
  } finally {
    rmSync(temp, { recursive: true, force: true });
  }
}
console.log(root);
