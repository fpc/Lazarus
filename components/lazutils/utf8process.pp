{
 *****************************************************************************
  This file is part of LazUtils.

  See the file COPYING.modifiedLGPL.txt, included in this distribution,
  for details about the license.
 *****************************************************************************

 Initial Revision  : Tue Dec 06 09:00:00 CET 2005
}

unit UTF8Process;

{$mode objfpc}{$H+}

{$IFDEF UNIX}
  // TProcess.Execute of FPC 3.2.x and 3.3.1 converts strings in the child after
  // fpFork: ChDir(CurrentDirectory) (3.2.x), FileOpen('/dev/null') (3.2.x,
  // poNoConsole) and FpExecve/FpExecv(PName,...), whose RawByteString
  // overloads convert PName to DefaultFileSystemCodePage (e.g. LANG=en_US:
  // UTF-8 to ISO-8859-1). This allocates memory and uses iconv. If another
  // thread held such a lock during the fork, the child deadlocks, because
  // only the forking thread exists in the child.
  // Workaround: convert everything before the fork and do chdir and exec in
  // OnForkEvent with PAnsiChar only.
  // Proper fix in FPC: do the same in TProcess.Execute.
  {$DEFINE ForkWorkaround}
{$ENDIF}

interface

uses
  Classes, SysUtils, Process,
  {$IFDEF ForkWorkaround}
  BaseUnix,
  {$ENDIF}
  // LazUtils
  FileUtil, LazFileUtils, LazUtilsStrConsts;

{ TProcessUTF8 }

type
  TProcessUTF8 = class(TProcess)
  {$IFDEF ForkWorkaround}
  private
    FOrigForkEvent: TProcessForkEvent;
    FSysCurrentDir: RawByteString;
    FSysDevNull: boolean;
    FSysExec: boolean;
    FSysExe: RawByteString;
    FSysArgs: array of RawByteString;
    FSysArgv: array of PAnsiChar;
    FSysEnvs: array of RawByteString;
    FSysEnvp: array of PAnsiChar;
    procedure SysForkEvent(Sender: TObject);
    procedure SysPrepareExec;
    procedure SysClear;
  {$ENDIF}
  public
    {$IFDEF ForkWorkaround}
    procedure Execute; override;
    {$ENDIF}
    procedure ParseCmdLine(const CmdLine: string; ReadBackslash: boolean = false);
  end;

// poWaitOnExit prevents a zombie process but locks the calling program until the process
// terminates. When runnning a GUI application you may want to use [] as ProcessOpts.
procedure RunCmdFromPath(const ProgramFilename, CmdLineParameters: string;
  ProcessOpts: TProcessOptions = [poWaitOnExit]);

function FindFilenameOfCmd(ProgramFilename: string): string;

function GetSystemThreadCount: integer; // guess number of cores

procedure Register;

implementation

{$IF defined(windows)}
uses Windows;
{$ELSEIF defined(freebsd) or defined(darwin)}
uses ctypes, sysctl;
{$ELSEIF defined(linux)}
{$linklib c}
uses ctypes;
{$ENDIF}

{$IFDEF Linux}
const
  _SC_NPROCESSORS_CONF = 83;
  _SC_NPROCESSORS_ONLN = 84;
function sysconf(i: cint): clong; cdecl; external name 'sysconf';
{$ENDIF}

function GetSystemThreadCount: integer;
// returns a good default for the number of threads on this system
{$IF defined(windows)}
//returns total number of processors available to system including logical hyperthreaded processors
var
  SystemInfo: SYSTEM_INFO;
  {$IFnDEF WinCE}
  ProcessAffinityMask, SystemAffinityMask: DWORD_PTR;
  {$ENDIF}
begin
  {$IFnDEF WinCE}
  if GetProcessAffinityMask(GetCurrentProcess, ProcessAffinityMask{%H-}, SystemAffinityMask{%H-})
  then begin
    // the mask has 64 bits on Win64
    Result := PopCnt(ProcessAffinityMask);
    exit;
  end;
  {$ENDIF}
  //can't get the affinity mask so we just report the total number of processors
  GetSystemInfo(SystemInfo{%H-});
  Result := SystemInfo.dwNumberOfProcessors;
end;
{$ELSEIF defined(UNTESTEDsolaris)}
  begin
    t = sysconf(_SC_NPROC_ONLN);
  end;
{$ELSEIF defined(freebsd) or defined(darwin)}
type
  PSysCtl = {$IF FPC_FULLVERSION>=30200}pcint{$ELSE}pchar{$ENDIF};
var
  mib: array[0..1] of cint;
  len: csize_t; // size_t, not cint: see issue #36325
  t: cint;
begin
  mib[0] := CTL_HW;
  mib[1] := HW_NCPU;
  len := sizeof(t);
  fpsysctl(PSysCtl(@mib), 2, @t, @len, Nil, 0);
  Result:=t;
end;
{$ELSEIF defined(linux)}
  begin
    Result:=sysconf(_SC_NPROCESSORS_CONF);
  end;

{$ELSE}
  begin
    Result:=1;
  end;
{$ENDIF}

function FindFilenameOfCmd(ProgramFilename: string): string;
begin
  Result:=TrimFilename(ProgramFilename);
  if not FilenameIsAbsolute(Result) then begin
    if Pos(PathDelim,Result)>0 then begin
      // with sub directory => relative to current directory
      Result:=CleanAndExpandFilename(Result);
    end else begin
      // search in PATH
      Result:=FindDefaultExecutablePath(Result);
    end;
  end;
  if (Result<>'') and not FileExistsUTF8(Result) then
    Result:='';
end;

// Runs a short command which should point to an executable in the environment PATH
// For example: ProgramFilename='ls' CmdLineParameters='-l /home'
// Will locate and execute the file '/bin/ls'
// If the command isn't found, an exception will be raised
procedure RunCmdFromPath(const ProgramFilename, CmdLineParameters: string;
  ProcessOpts: TProcessOptions);
var
  NewProgramFilename: String;
  BrowserProcess: TProcessUTF8;
begin
  NewProgramFilename:=FindFilenameOfCmd(ProgramFilename);

  if NewProgramFilename='' then
    raise EFOpenError.Create(Format(lrsProgramFileNotFound, [ProgramFilename]));
  if not FileIsExecutable(NewProgramFilename) then
    raise EFOpenError.Create(Format(lrsCanNotExecute, [NewProgramFilename]));

  // run
  BrowserProcess := TProcessUTF8.Create(nil);
  try
    BrowserProcess.InheritHandles:=false;
    BrowserProcess.Options := ProcessOpts;
    // Encloses the executable with "" if its name has spaces
    if Pos(' ',NewProgramFilename)>0 then
      NewProgramFilename:='"'+NewProgramFilename+'"';

    {$Push}
    {$WARN SYMBOL_DEPRECATED OFF}
    BrowserProcess.CommandLine := NewProgramFilename;
    if CmdLineParameters<>'' then
      BrowserProcess.CommandLine := BrowserProcess.CommandLine + ' ' + CmdLineParameters;
    {$Pop}
    BrowserProcess.Execute;
  finally
    BrowserProcess.Free;
  end;
end;

procedure Register;
begin
  RegisterComponents('System',[TProcessUTF8]);
end;

{$IFDEF ForkWorkaround}
procedure TProcessUTF8.SysForkEvent(Sender: TObject);
const
  DevNull: PAnsiChar = '/dev/null';
var
  fd: LongInt;
begin
  // Note: this runs in the forked child, where only the forking thread exists.
  // Do not convert strings or allocate memory here, the locks may be held by
  // threads which do not exist in the child.
  if FSysDevNull then begin
    fd:=FpOpen(DevNull,O_RdWr);
    FpDup2(fd,0);
    FpDup2(fd,1);
    FpDup2(fd,2);
  end;
  if FSysCurrentDir<>'' then begin
    if FpChdir(PAnsiChar(FSysCurrentDir))<>0 then
      FpExit(127);
  end;
  if Assigned(FOrigForkEvent) then
    FOrigForkEvent(Sender);
  if not FSysExec then exit;
  if poRunSuspended in Options then
    FpKill(FpGetPid,SIGSTOP);
  FpExecve(PAnsiChar(FSysExe),@FSysArgv[0],@FSysEnvp[0]);
  FpExit(127);
end;

procedure TProcessUTF8.SysPrepareExec;
// prepare executable, arguments and environment like TProcess, but convert
// before the fork
var
  Exe: RawByteString;
  i: Integer;
begin
  FSysExec:=false;
  {$Push}
  {$WARN SYMBOL_DEPRECATED OFF}
  if (ApplicationName<>'') or (CommandLine<>'') then exit;
  {$Pop}
  if Executable='' then exit;
  if poNewConsole in Options then exit;
  if [suoUseSize,suoUsePosition]*StartupOptions<>[] then exit;

  Exe:=Executable;
  if not FileExists(Exe) then begin
    Exe:=ExeSearch(Exe,GetEnvironmentVariable('PATH'));
    if Exe='' then exit; // let TProcess raise the exception
  end;
  FSysExe:=ToSingleByteFileSystemEncodedFileName(Exe);

  // TProcess passes arguments and environment without conversion
  SetLength(FSysArgs,Parameters.Count+1);
  SetLength(FSysArgv,Parameters.Count+2);
  FSysArgs[0]:=Executable;
  for i:=0 to Parameters.Count-1 do
    FSysArgs[i+1]:=Parameters[i];
  for i:=0 to length(FSysArgs)-1 do
    FSysArgv[i]:=PAnsiChar(FSysArgs[i]);
  FSysArgv[length(FSysArgs)]:=nil;

  if Environment.Count>0 then begin
    SetLength(FSysEnvs,Environment.Count);
    for i:=0 to Environment.Count-1 do
      FSysEnvs[i]:=Environment[i];
  end else begin
    // inherit the current environment
    SetLength(FSysEnvs,GetEnvironmentVariableCount);
    for i:=0 to length(FSysEnvs)-1 do
      FSysEnvs[i]:=GetEnvironmentString(i+1);
  end;
  SetLength(FSysEnvp,length(FSysEnvs)+1);
  for i:=0 to length(FSysEnvs)-1 do
    FSysEnvp[i]:=PAnsiChar(FSysEnvs[i]);
  FSysEnvp[length(FSysEnvs)]:=nil;
  FSysExec:=true;
end;

procedure TProcessUTF8.SysClear;
begin
  FOrigForkEvent:=nil;
  FSysCurrentDir:='';
  FSysDevNull:=false;
  FSysExec:=false;
  FSysExe:='';
  FSysArgs:=nil;
  FSysArgv:=nil;
  FSysEnvs:=nil;
  FSysEnvp:=nil;
end;

procedure TProcessUTF8.Execute;
var
  OldCurrentDir: TProcessString;
  OldOptions: TProcessOptions;
begin
  SysClear;
  OldCurrentDir:=CurrentDirectory;
  OldOptions:=Options;
  FOrigForkEvent:=OnForkEvent;
  try
    SysPrepareExec;
    if OldCurrentDir<>'' then begin
      // change directory in the child via SysForkEvent
      FSysCurrentDir:=ToSingleByteFileSystemEncodedFileName(OldCurrentDir);
      CurrentDirectory:='';
    end;
    {$IF FPC_FULLVERSION<30301}
    if (poNoConsole in OldOptions) and not (poUsePipes in OldOptions) then begin
      // redirect to /dev/null in the child via SysForkEvent
      FSysDevNull:=true;
      Options:=OldOptions-[poNoConsole];
    end;
    {$ENDIF}
    OnForkEvent:=@SysForkEvent;
    inherited Execute;
  finally
    CurrentDirectory:=OldCurrentDir;
    // Note: only restore Options if changed. FPC 3.3.1+ raises an exception
    // when setting Options while the process is running.
    if FSysDevNull then
      Options:=OldOptions;
    OnForkEvent:=FOrigForkEvent;
    SysClear;
  end;
end;
{$ENDIF}

procedure TProcessUTF8.ParseCmdLine(const CmdLine: string; ReadBackslash: boolean);
var
  List: TStringList;
begin
  List:=TStringList.Create;
  try
    SplitCmdLineParams(CmdLine, List, ReadBackslash);
    if List.Count>0 then begin
      Executable:=List[0];
      List.Delete(0);
    end else begin
      Executable:='';
    end;
    Parameters.Assign(List);
  finally
    List.Free;
  end;
end;

end.
