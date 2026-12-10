import assert from 'assert';
import fs from 'fs';
import os from 'os';
import path from 'path';
import * as vscode from 'vscode';

async function waitFor<T>(
	description: string,
	probe: () => T | undefined | Promise<T | undefined>,
	timeoutMs = 60000
): Promise<T> {
	const deadline = Date.now() + timeoutMs;
	while (Date.now() < deadline) {
		const result = await probe();
		if (result) {
			return result;
		}
		await new Promise<void>((resolve) => setTimeout(resolve, 250));
	}
	throw new Error(`Timed out waiting for ${description}`);
}

async function waitForDefinition(
	document: vscode.TextDocument
): Promise<Array<vscode.Location | vscode.LocationLink>> {
	return waitFor('go-to-definition', async () => {
		const result = (await vscode.commands.executeCommand(
			'vscode.executeDefinitionProvider',
			document.uri,
			new vscode.Position(2, 4)
		)) as Array<vscode.Location | vscode.LocationLink> | undefined;
		return result && result.length > 0 ? result : undefined;
	});
}

suite('Extension Test Suite', () => {
	let tempDir = '';

	suiteSetup(async function (this: Mocha.Context) {
		tempDir = fs.mkdtempSync(path.join(os.tmpdir(), 'chialisp-'));
		fs.writeFileSync(
			path.join(tempDir, 'good.clsp'),
			'(mod (X)\n  (defun double (N) (* N 2))\n  (double X)\n  )\n'
		);
		fs.writeFileSync(
			path.join(tempDir, 'bad.clsp'),
			'(mod (X)\n  (undefined_fn X)\n  )\n'
		);
	});

	suiteTeardown(() => {
		fs.rmSync(tempDir, { recursive: true, force: true });
	});

	test('activates on a .clsp file and reports diagnostics', async function (this: Mocha.Context) {
		this.timeout(120000);
		const document = await vscode.workspace.openTextDocument(path.join(tempDir, 'bad.clsp'));
		await vscode.window.showTextDocument(document);
		assert.strictEqual(document.languageId, 'chialisp');

		const extension = vscode.extensions.getExtension('ChiaNetwork.chialisp');
		assert.ok(extension);
		await waitFor('extension activation', () => extension!.isActive);

		const diagnostics = await waitFor('diagnostics', () => {
			const current = vscode.languages.getDiagnostics(document.uri);
			return current.length > 0 ? current : undefined;
		});
		assert.ok(
			diagnostics.some((diagnostic) =>
				diagnostic.message.includes('No such function found: undefined_fn')
			)
		);
	});

	test('resolves go-to-definition', async function (this: Mocha.Context) {
		this.timeout(120000);
		const document = await vscode.workspace.openTextDocument(path.join(tempDir, 'good.clsp'));
		await vscode.window.showTextDocument(document);

		const locations = await waitForDefinition(document);

		const first = locations[0];
		const uri = 'targetUri' in first ? first.targetUri : first.uri;
		const range = 'targetRange' in first ? first.targetRange : first.range;
		assert.ok(uri.path.endsWith('good.clsp'));
		assert.strictEqual(range.start.line, 1);
	});

	test('reports no diagnostics for a valid file', async function (this: Mocha.Context) {
		this.timeout(120000);
		const document = await vscode.workspace.openTextDocument(path.join(tempDir, 'good.clsp'));
		await vscode.window.showTextDocument(document);
		await waitForDefinition(document);
		assert.strictEqual(vscode.languages.getDiagnostics(document.uri).length, 0);
	});
});
