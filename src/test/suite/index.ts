// Mocha 12+ is ESM-only at its main entry. Import the bundled CJS module
// directly so the test runner works under Node16 CJS resolution.
// eslint-disable-next-line @typescript-eslint/no-require-imports
const Mocha = require('mocha/lib/mocha.cjs');
import * as fs from 'fs';
import * as path from 'path';

export function run(): Promise<void> {
	// Create the mocha test
	const mocha = new Mocha({
		ui: 'tdd',
		color: true
	});

	const testsRoot = __dirname;

	for (const f of fs.readdirSync(testsRoot, { recursive: true, encoding: 'utf8' })) {
		if (f.endsWith('.test.js')) {
			mocha.addFile(path.resolve(testsRoot, f));
		}
	}

	return new Promise((c, e) => {
		mocha.run((failures: number) => {
			if (failures > 0) {
				e(new Error(`${failures} tests failed.`));
			} else {
				c();
			}
		});
	});
}
