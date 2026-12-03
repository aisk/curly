// Starts curly-lsp for curly sources, and for Haskell files, of which the
// server looks only at those whose header selects curly as the preprocessor.

const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

let client;

exports.activate = function () {
  const config = vscode.workspace.getConfiguration('curly');
  const server = {
    command: config.get('server.path') || 'curly-lsp',
    args: config.get('server.arguments') || [],
  };
  client = new LanguageClient('curly', 'curly', server, {
    documentSelector: [
      { scheme: 'file', language: 'curly' },
      { scheme: 'file', language: 'haskell' },
    ],
    // the settings of the build and of haskell-language-server, at the start
    // and whenever they change
    initializationOptions: { curly: { build: config.get('build'), hls: config.get('hls') } },
    synchronize: { configurationSection: 'curly' },
  });
  return client.start();
};

exports.deactivate = function () {
  return client ? client.stop() : undefined;
};
