{
  Resource strings of the LSP client IDE integration.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.strings;

{$mode objfpc}{$H+}

interface

resourcestring
  SLSPOptionsTitle = 'Language servers';
  SLSPCommandCategory = 'Language server (LSP)';
  SLSPMessagesView = 'LSP diagnostics';
  SLSPReferencesView = 'LSP references';
  SLSPMenuCaption = 'Language server';
  SLSPCmdDefinition = 'Go to definition (LSP)';
  SLSPCmdDeclaration = 'Go to declaration (LSP)';
  SLSPCmdReferences = 'Find references (LSP)';
  SLSPCmdRename = 'Rename symbol (LSP) ...';
  SLSPCmdFormat = 'Format document (LSP)';
  SLSPCmdHover = 'Show symbol information (LSP)';
  SLSPCmdSignature = 'Show parameter hints (LSP)';
  SLSPCmdRestart = 'Restart language servers';
  SLSPRenameCaption = 'Rename symbol';
  SLSPRenamePrompt = 'New name:';
  SLSPNoServer = 'No language server is configured or running for %s';
  SLSPNoResult = 'The language server found nothing at this position';
  SLSPServerError = 'Language server %s: %s';
  SLSPServerStarted = 'Language server %s started for %s';
  SLSPServerStartFailed = 'Cannot start language server %s: %s';
  SLSPServerExited = 'Language server %s exited with code %d';
  SLSPInitFailed = 'Language server %s failed to initialize: %s';
  SLSPRequestFailed = 'Language server request failed: %s';
  SLSPEditsApplied = '%d edit(s) applied in %d file(s)';
  SLSPEditFileFailed = 'Cannot open %s to apply edits';
  SLSPFileOpsSkipped = '%d file operation(s) were not applied';
  SLSPReferencesFound = '%d reference(s)';
  SLSPServerName = 'Name';
  SLSPServerEnabled = 'Enabled';
  SLSPServerExtensions = 'File extensions (separated by ;)';
  SLSPServerLanguageID = 'Language ID';
  SLSPServerCommand = 'Command';
  SLSPServerArguments = 'Arguments (one per line, IDE macros allowed)';
  SLSPServerInitOptions = 'Initialization options (JSON)';
  SLSPSyncDelay = 'Send changes after (ms)';
  SLSPAddServer = 'Add';
  SLSPDeleteServer = 'Delete';
  SLSPNewServer = 'New server';
  SLSPInvalidJSON = 'Initialization options of %s are not valid JSON: %s';
  SLSPStateStarting = 'starting';
  SLSPStateReady = 'ready';
  SLSPStateFailed = 'not running';
  SLSPSyncIncremental = 'incremental';
  SLSPSyncFull = 'full text';
  SLSPSyncNone = 'none';
  SLSPServerInfo = 'Language server %s: %s'#10'Command: %s'#10'Workspace: %s'#10'Position encoding: %s'#10
                   +'Document sync: %s'#10'Document version: %d';
  SLSPOutlineCaption = 'LSP Outline';
  SLSPOutlineNoServer = '(no language server for this file)';
  SLSPOutlineNoSymbols = '(no symbols)';
  SLSPOutlineRefresh = 'Refresh';
  SLSPOutlineExpandAll = 'Expand all';
  SLSPOutlineCollapseAll = 'Collapse all';

implementation

end.
