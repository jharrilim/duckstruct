import * as assert from 'assert';
import * as fs from 'fs';
import * as vscode from 'vscode';
import { activate, doc, getDocPath, getDocUri, setTestContent } from './helper';

const MESSY = '// 🦆 ducks\nlet  a=1;\nf g() = { a }\nprint(g())\n';
const TIDY = '// 🦆 ducks\nlet a = 1\nf g() { a }\nprint(g())\n';

suite('Formatting', () => {
	const name = 'format.ds';

	setup(async function () {
		if (!process.env.DUCKSTRUCT_E2E_DS_PATH) {
			this.skip();
		}
		fs.writeFileSync(getDocPath(name), '');
		await activate(getDocUri(name));
	});

	teardown(async () => {
		await vscode.commands.executeCommand('workbench.action.closeActiveEditor');
		fs.rmSync(getDocPath(name), { force: true });
	});

	/** Applies the edits for "Format Document", which needn't have the window in focus. */
	async function formatDocument(): Promise<vscode.TextEdit[]> {
		const edits = await vscode.commands.executeCommand<vscode.TextEdit[]>(
			'vscode.executeFormatDocumentProvider',
			doc.uri,
			{ tabSize: 4, insertSpaces: false }
		);
		assert.ok(edits && edits.length > 0, 'no edits');
		const all = new vscode.WorkspaceEdit();
		all.set(doc.uri, edits);
		assert.ok(await vscode.workspace.applyEdit(all));
		return edits;
	}

	test('Format Document edits only the lines that change', async () => {
		await setTestContent(MESSY);
		const edits = await formatDocument();
		assert.strictEqual(doc.getText(), TIDY);
		for (const edit of edits) {
			assert.ok(edit.range.start.line >= 1 && edit.range.end.line <= 3, JSON.stringify(edits));
		}
	});

	test('blank lines at the start are removed', async () => {
		await setTestContent('\n\n' + MESSY + '\n\n');
		await formatDocument();
		assert.strictEqual(doc.getText(), TIDY);
	});

	test('saving formats the file', async () => {
		await setTestContent(MESSY);
		assert.ok(await doc.save());
		assert.strictEqual(fs.readFileSync(getDocPath(name), 'utf8'), TIDY);
	});

	test('a file with a syntax error is saved as it is', async () => {
		const broken = 'let  a = \n';
		await setTestContent(broken);
		assert.ok(await doc.save());
		assert.strictEqual(fs.readFileSync(getDocPath(name), 'utf8'), broken);
	});
});
