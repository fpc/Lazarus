{
 ***************************************************************************
 *                                                                         *
 *   This source is free software; you can redistribute it and/or modify   *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 *   This code is distributed in the hope that it will be useful, but      *
 *   WITHOUT ANY WARRANTY; without even the implied warranty of            *
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU     *
 *   General Public License for more details.                              *
 *                                                                         *
 *   A copy of the GNU General Public License is available on the World    *
 *   Wide Web at <http://www.gnu.org/copyleft/gpl.html>. You can also      *
 *   obtain it by writing to the Free Software Foundation,                 *
 *   Inc., 51 Franklin Street - Fifth Floor, Boston, MA 02110-1335, USA.   *
 *                                                                         *
 ***************************************************************************

 Abstract:
   form for showing the diffs of editor files changed on disk
}
unit DiskDiffsDialog;

{$mode objfpc}{$H+}

interface

uses
  // RTL + FCL
  Classes, SysUtils, System.UITypes,
  // LCL
  Forms, Controls, StdCtrls, ExtCtrls, CheckLst, ButtonPanel, Buttons,
  // CodeTools
  CodeCache,
  // LazUtils
  LazFileUtils, LazFileCache, LazLoggerBase,
  // IdeIntf
  IDEImagesIntf,
  // IdeConfig
  EnvironmentOpts,
  // IdeUtils
  InputHistory,
  // IDE
  Project, PackageDefs, DiffPatch, LazarusIDEStrConsts, IDEDiffViewer;

type
  PDiffItem = ^TDiffItem;
  TDiffItem = record
    Valid: boolean;
    Code: TCodeBuffer;
    Owner: TObject;
    Filename: string;
    Message: string; // e.g. error or info
    Error: boolean;
    TxtInIDE: string;
    TxtOnDisk: string;
  end;

  { TDiskDiffsDlg }

  TDiskDiffsDlg = class(TForm)
    BtnPanel: TButtonPanel;
    CheckDiskChangesWithLoadingCheckBox: TCheckBox;
    FilesListBox: TCheckListBox;
    WarnImage: TPaintBox;
    WarnLabel: TLabel;
    Splitter: TSplitter;
    ShowWholeTextCheckBox: TCheckBox;
    PrevDiffButton: TBitBtn;
    NextDiffButton: TBitBtn;
    InfoLabel: TLabel;
    StatsLabel: TLabel;
    procedure FilesListBoxClick(Sender: TObject);
    procedure ShowWholeTextCheckBoxChange(Sender: TObject);
    procedure PrevDiffButtonClick(Sender: TObject);
    procedure NextDiffButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var {%H-}CloseAction: TCloseAction);
    procedure WarnImagePaint(Sender: TObject);
  private
    FIgnoreList: TFPList;
    FPackageList: TStringList;
    FCodeList: TFPList;
    FHasLocalModifications: Boolean;
    FHasChangedFiles: Boolean; // some listed files exist on disk
    FHasDeletedFiles: Boolean; // some listed files have vanished from disk
    FCachedDiffs: TFPList; // List of PDiffItem
    function ShortenFilename(const aFilename: string): string;
    procedure AddFile2Box(AInfo: TObject; AFileName: string; AModified: Boolean);
    procedure FillFilesListBox;
    procedure ApplyChecks;
    procedure ShowDiff;
    procedure SelectFirstTextFile;
    function GetDiffItemOfIndex(Index: integer): PDiffItem;
    function GetCachedDiff(FileOwner: TObject; AltFilename: string): PDiffItem;
    procedure ClearCache;
    procedure UpdateDiffButtons;
  public
    DiffViewer: TIDEDiffViewer;
    constructor Create(TheOwner: TComponent); override;
    destructor Destroy; override;
    property CodeList: TFPList read FCodeList write FCodeList; // list of TCodeBuffer
    property PackageList: TStringList read FPackageList write FPackageList; // list of alternative filename and TLazPackage
    property IgnoreList: TFPList read FIgnoreList write FIgnoreList; // list of TCodeBuffer or TLazPackage
  end;

function ShowDiskDiffsDialog(
  ACodeList: TFPList; // list of TCodeBuffer
  APackageList: TStringList; // list of TLazPackage
  AnIgnoreList: TFPList // ignore / mark modified
  ): TModalResult; // ok=reload, cancel=ignore all/mark all modified

implementation

{$R *.lfm}

var
  DiskDiffsDlg: TDiskDiffsDlg = nil;

function IsBinaryText(const s: string): boolean;
begin
  Result:=(s<>'') and (IndexByte(s[1],length(s),0)>=0);
end;

procedure CheckUnits(ACodeList: TFPList);

  function AddChangedBuffer(Code: TCodeBuffer): boolean;
  var
    fs: TFileStream;
    s, DiskEncoding, MemEncoding, aFilename: string;
  begin
    if (Code=nil) or Code.IsVirtual then
      exit(false);

    aFilename:=Code.Filename;
    if EnvironmentOptions.CheckDiskChangesWithLoading then
    begin
      // load and compare
      try
        fs := TFileStream.Create(aFilename, fmOpenRead or fmShareDenyNone);
        try
          SetLength(s{%H-}, fs.Size);
          if s <> '' then
            fs.Read(s[1], length(s));
          DiskEncoding := '';
          MemEncoding := '';
          Code.CodeCache.OnDecodeLoaded(Code,aFilename,
            s,DiskEncoding,MemEncoding);
          //debugln(['CheckUnitsWithLoading ',aFilename,
          //  ' ',length(s),'=',Code.SourceLength]);
          if (MemEncoding=Code.MemEncoding)
          and (DiskEncoding=Code.DiskEncoding)
          and (length(s)=Code.SourceLength)
          and (s=Code.Source) then begin
            // same content -> no need to bother user
            Code.MakeFileDateValid;
            exit(false);
          end;
        finally
          fs.Free;
        end;
      except
        // unable to load, e.g. no longer exists or permission denied
      end;
    end;

    // file has changed
    Result:=true;
  end;

var
  i: Integer;
begin
  for i:=ACodeList.Count-1 downto 0 do
  begin
    if not AddChangedBuffer(TCodeBuffer(ACodeList[i])) then
      ACodeList.Delete(i);
  end;
end;

procedure CheckPackages(APackageList: TStringList);
var
  i: Integer;
  CurPackage: TLazPackage;
  PackageOk: Boolean;
  fs: TFileStream;
  CurSource, DiskSource: string;
  AltFilename, LPKFilename: String;
begin
  for i:=APackageList.Count-1 downto 0 do
  begin
    AltFilename:=APackageList[i];
    CurPackage:=TLazPackage(APackageList.Objects[i]);
    LPKFilename:=CurPackage.Filename;
    PackageOk:=false;
    if CurPackage.LPKSource=nil then
      continue; // this package was not loaded/saved
    if CompareFilenames(LPKFilename,AltFilename)<>0 then
      continue; // lpk has vanished, an alternative lpk was found => show
    try
      CurPackage.SaveToString(CurSource);
      fs:=TFileStream.Create(LPKFilename,fmOpenRead);
      try
        if fs.Size=length(CurSource) then begin
          // size has not changed => load to see difference
          SetLength(DiskSource{%H-},fs.Size);
          fs.Read(DiskSource[1],length(DiskSource));
          if DiskSource=CurSource then
            PackageOk:=true;
        end;
      finally
        fs.Free;
      end;
    except
      // unable to load
      on E: Exception do
        DebugLn(['CheckPackagesWithLoading Filename=',CurPackage.Filename,' Error=',E.Message]);
    end;
    if PackageOk then
      APackageList.Delete(i);
  end;
end;

function ShowDiskDiffsDialog(ACodeList: TFPList; APackageList: TStringList;
  AnIgnoreList: TFPList): TModalResult;

  function ListsAreEmpty: boolean;
  var
    i: Integer;
  begin
    if ACodeList<>nil then
      for i:=0 to ACodeList.Count-1 do
        if AnIgnoreList.IndexOf(ACodeList[i])<0 then
          exit(false);
    if APackageList<>nil then
      for i:=0 to APackageList.Count-1 do
        if AnIgnoreList.IndexOf(APackageList.Objects[i])<0 then
          exit(false);
    Result:=true;
  end;

begin
  if (DiskDiffsDlg<>nil) or ListsAreEmpty then
    exit(mrIgnore);
  if Assigned(ACodeList) then
    CheckUnits(ACodeList);
  if Assigned(APackageList) then
    CheckPackages(APackageList);
  if ListsAreEmpty then
    exit(mrIgnore);
  DiskDiffsDlg:=TDiskDiffsDlg.Create(nil);
  try
    DiskDiffsDlg.CodeList:=ACodeList;
    DiskDiffsDlg.PackageList:=APackageList;
    DiskDiffsDlg.IgnoreList:=AnIgnoreList;
    DiskDiffsDlg.FillFilesListBox;
    Result:=DiskDiffsDlg.ShowModal;
    case Result of
      mrOK : DiskDiffsDlg.ApplyChecks;
      mrCancel : Result:=mrIgnore;
    end;
  finally
    DiskDiffsDlg.Free;
    DiskDiffsDlg:=nil;
  end;
  Assert(Result in [mrOK,mrIgnore], 'ShowDiskDiffsDialog: Invalid result '+IntToStr(Result));
end;

{ TDiskDiffsDlg }

procedure TDiskDiffsDlg.FilesListBoxClick(Sender: TObject);
begin
  ShowDiff;
end;

procedure TDiskDiffsDlg.ShowWholeTextCheckBoxChange(Sender: TObject);
begin
  DiffViewer.ShowWholeText:=ShowWholeTextCheckBox.Checked;
  UpdateDiffButtons;
end;

procedure TDiskDiffsDlg.PrevDiffButtonClick(Sender: TObject);
begin
  DiffViewer.GotoPrevDiff;
end;

procedure TDiskDiffsDlg.NextDiffButtonClick(Sender: TObject);
begin
  DiffViewer.GotoNextDiff;
end;

procedure TDiskDiffsDlg.UpdateDiffButtons;
var
  Enable: Boolean;
begin
  Enable:=DiffViewer.HasDiffs;
  PrevDiffButton.Enabled:=Enable;
  NextDiffButton.Enabled:=Enable;
  StatsLabel.Caption:=DiffViewer.GetStatsText;
end;

procedure TDiskDiffsDlg.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  EnvironmentOptions.CheckDiskChangesWithLoading:=CheckDiskChangesWithLoadingCheckBox.Checked;
  InputHistories.DiffShowWholeText:=ShowWholeTextCheckBox.Checked;
end;

procedure TDiskDiffsDlg.WarnImagePaint(Sender: TObject);
var
  ppi: Integer;
  imgIndex: Integer;
  paintbx: TPaintBox;
begin
  paintbx := Sender as TPaintbox;
  ppi := Font.PixelsPerInch;
  imgIndex := IDEImages.GetImageIndex('state_warning');
  IDEImages.Images_16.DrawForPPI(paintbx.Canvas, 0, 0, imgIndex, 16, ppi, GetCanvasScaleFactor);
end;

function TDiskDiffsDlg.ShortenFilename(const aFilename: string): string;
begin
  Result:=Project1.RemoveProjectPathFromFilename(aFilename);
end;

procedure TDiskDiffsDlg.AddFile2Box(AInfo: TObject; AFileName: string; AModified: Boolean);
var
  i: Integer;
begin
  if AModified then
    AFileName:='*'+AFileName;
  i:=FilesListBox.Items.AddObject(AFileName,AInfo);
  if AModified then
    FHasLocalModifications:=True
  else
    FilesListBox.Checked[i]:=True;
end;

procedure TDiskDiffsDlg.FillFilesListBox;
var
  i: integer;
  CurUnit: TUnitInfo;
  APackage: TLazPackage;
  aCode: TCodeBuffer;
  aFilename, AltFilename: String;
  CurModified: Boolean;
begin
  FHasLocalModifications:=False;
  FHasChangedFiles:=False;
  FHasDeletedFiles:=False;
  FilesListBox.Items.BeginUpdate;
  FilesListBox.Items.Clear;
  if CodeList<>nil then
  begin
    for i:=0 to CodeList.Count-1 do begin
      aCode:=TCodeBuffer(CodeList[i]);
      if IgnoreList.IndexOf(aCode)>=0 then continue;
      aFilename:=aCode.Filename;
      CurUnit:=Project1.UnitWithFilename(aFilename);
      if CurUnit=nil then
        CurUnit:=Project1.UnitWithLFMFilename(aFilename);
      CurModified:=(CurUnit<>nil) and CurUnit.Modified;
      AddFile2Box(aCode, ShortenFilename(aFilename), CurModified);
      if FileExistsCached(aFilename) then
        FHasChangedFiles:=true
      else
        FHasDeletedFiles:=true;
    end;
  end;
  if PackageList<>nil then
  begin
    for i:=0 to PackageList.Count-1 do begin
      APackage:=TLazPackage(PackageList.Objects[i]);
      if IgnoreList.IndexOf(APackage)>=0 then continue;
      AddFile2Box(APackage, APackage.Filename, APackage.Modified);
      AltFilename:=PackageList[i];
      if not FHasChangedFiles then
      begin
        if FileExistsCached(APackage.Filename)
            or ((CompareFilenames(AltFilename,APackage.Filename)<>0)
              and FileExistsCached(AltFilename)) then
          FHasChangedFiles:=true;
      end;
    end;
  end;
  FilesListBox.Items.EndUpdate;
  WarnImage.Visible:=FHasLocalModifications;
  WarnLabel.Visible:=FHasLocalModifications;
  BtnPanel.OkButton.Visible:=FHasChangedFiles or FHasDeletedFiles;
  if FHasDeletedFiles then
  begin
    if FHasChangedFiles then
      BtnPanel.OkButton.Caption:=lisDiskDiffReloadCloseCheckedFiles
    else
      BtnPanel.OkButton.Caption:=lisDiskDiffCloseCheckedFiles;
  end else
    BtnPanel.OkButton.Caption:=lisDiskDiffReloadCheckedFilesFromDisk;
  SelectFirstTextFile;
end;

procedure TDiskDiffsDlg.SelectFirstTextFile;
var
  i: Integer;
  DiffItem: PDiffItem;
begin
  for i:=0 to FilesListBox.Count-1 do
  begin
    DiffItem:=GetDiffItemOfIndex(i);
    if DiffItem=nil then
      continue;
    if DiffItem^.Error then
      continue;
    if IsBinaryText(DiffItem^.TxtInIDE) or IsBinaryText(DiffItem^.TxtOnDisk) then
      continue;
    FilesListBox.ItemIndex:=i;
    ShowDiff;
    exit;
  end;
end;

function TDiskDiffsDlg.GetDiffItemOfIndex(Index: integer): PDiffItem;
var
  i: Integer;
  AInfo: TObject;
begin
  Result:=nil;
  if (Index<0) or (Index>=FilesListBox.Count) then
    exit;
  AInfo:=FilesListBox.Items.Objects[Index];
  if AInfo is TCodeBuffer then
    Result:=GetCachedDiff(AInfo,'')
  else if AInfo is TLazPackage then
  begin
    for i:=0 to PackageList.Count-1 do
      if PackageList.Objects[i]=AInfo then
        exit(GetCachedDiff(AInfo,PackageList[i]));
  end;
end;

procedure TDiskDiffsDlg.ShowDiff;
var
  DiffItem: PDiffItem;
begin
  DiffItem:=GetDiffItemOfIndex(FilesListBox.ItemIndex);
  if DiffItem=nil then
    DiffViewer.Clear
  else if DiffItem^.Error then
    DiffViewer.SetMessage(DiffItem^.Message)
  else begin
    DiffViewer.SetHighlighterByFilename(DiffItem^.Filename);
    DiffViewer.SetTexts(DiffItem^.TxtInIDE,DiffItem^.TxtOnDisk,[]);
    DiffViewer.GotoFirstDiff;
  end;
  if (DiffItem<>nil) and not DiffItem^.Error then
    InfoLabel.Caption:=Trim(DiffItem^.Message)
  else
    InfoLabel.Caption:='';
  InfoLabel.Visible:=InfoLabel.Caption<>'';
  UpdateDiffButtons;
end;

function TDiskDiffsDlg.GetCachedDiff(FileOwner: TObject; AltFilename: string
  ): PDiffItem;
var
  i: integer;
  fs: TFileStream;
  Filename: String;
  APackage: TLazPackage;
  Source: String;
  Code: TCodeBuffer;
begin
  if FCachedDiffs=nil then
    FCachedDiffs:=TFPList.Create;
  for i:=0 to FCachedDiffs.Count-1 do begin
    Result:=PDiffItem(FCachedDiffs[i]);
    if (Result<>nil) and (Result^.Owner=FileOwner) then exit;
  end;
  New(Result);
  Result^.Owner:=FileOwner;
  Result^.Error:=false;
  try
    if FileOwner is TCodeBuffer then begin
      // compare disk and codetools
      Code:=TCodeBuffer(FileOwner);
      Filename:=Code.Filename;
      Source:=Code.Source;
    end else if FileOwner is TLazPackage then begin
      // compare disk and package
      APackage:=TLazPackage(FileOwner);
      if AltFilename<>'' then begin
        if CompareFilenames(AltFilename,APackage.Filename)<>0 then
          Result^.Message:=Format(lisLpkHasVanishedOnDiskUsingAsAlternative,
                               [LineEnding+AltFilename+LineEnding]);
        Filename:=AltFilename;
      end
      else if APackage.LPKSource<>nil then
        Filename:=APackage.LPKSource.Filename
      else
        Filename:=APackage.GetFullFilename(true);
      APackage.SaveToString(Source);
    end else begin
      Filename:='';
      Source:='';
    end;
    Result^.Filename:=Filename;
    Result^.TxtInIDE:=Source;
    fs:=TFileStream.Create(Filename,fmOpenRead);
    SetLength(Result^.TxtOnDisk,fs.Size);
    if Result^.TxtOnDisk<>'' then
      fs.Read(Result^.TxtOnDisk[1],length(Result^.TxtOnDisk));
    fs.Free;

  except
    On E: Exception do begin
      Result^.Error:=true;
      if Result^.Message<>'' then
        Result^.Message+=LineEnding;
      Result^.Message+=Format(lisDiskDiffErrorReadingFile, [E.Message]);
    end;
  end;
  FCachedDiffs.Add(Result);
end;

procedure TDiskDiffsDlg.ClearCache;
var
  i: integer;
  DiffItem: PDiffItem;
begin
  if FCachedDiffs=nil then exit;
  for i:=0 to FCachedDiffs.Count-1 do begin
    DiffItem:=PDiffItem(FCachedDiffs[i]);
    if DiffItem<>nil then begin
      DiffItem^.TxtOnDisk:='';
      DiffItem^.TxtInIDE:='';
      DiffItem^.Filename:='';
      DiffItem^.Message:='';
      Dispose(DiffItem);
    end;
  end;
  FCachedDiffs.Clear;
end;

constructor TDiskDiffsDlg.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);

  Caption:=lisDiskDiffSomeFilesHaveChangedOnDisk;
  DiffViewer:=TIDEDiffViewer.Create(Self);
  with DiffViewer do begin
    Name:='DiffViewer';
    AnchorSideLeft.Control:=Self;
    AnchorSideTop.Control:=StatsLabel;
    AnchorSideTop.Side:=asrBottom;
    AnchorSideRight.Control:=Self;
    AnchorSideRight.Side:=asrBottom;
    AnchorSideBottom.Control:=WarnImage;
    Anchors:=[akTop, akLeft, akRight, akBottom];
    BorderSpacing.Around:=6;
    TabOrder:=2;
    Parent:=Self;
  end;
  DiffViewer.SetMessage(lisDiskDiffClickOnOneOfTheAboveItemsToSeeTheDiff);

  ShowWholeTextCheckBox.Caption:=lisDiffDlgShowWholeText;
  ShowWholeTextCheckBox.Checked:=InputHistories.DiffShowWholeText;
  DiffViewer.ShowWholeText:=ShowWholeTextCheckBox.Checked;
  PrevDiffButton.Caption:=lisDiffDlgPreviousDifference;
  NextDiffButton.Caption:=lisDiffDlgNextDifference;
  IDEImages.AssignImage(PrevDiffButton, 'arrow_up');
  IDEImages.AssignImage(NextDiffButton, 'arrow_down');
  UpdateDiffButtons;

  BtnPanel.OkButton.Caption:=lisDiskDiffReloadCheckedFilesFromDisk;
  Assert(BtnPanel.OKButton.ModalResult=mrOK, 'OKButton.ModalResult<>mrOK');
  // Cancel button now means Ignore All Disk Changes
  BtnPanel.CancelButton.Caption:=lisDiskDiffIgnoreAllDiskChanges;

  WarnLabel.Caption:=lisDiskDiffSomeFilesHaveLocalChanges;
  WarnLabel.Visible:=False;
  WarnImage.Visible:=False;

  CheckDiskChangesWithLoadingCheckBox.Caption:=lisCheckForDiskFileChangesViaContent;
  CheckDiskChangesWithLoadingCheckBox.Checked:=EnvironmentOptions.CheckDiskChangesWithLoading;
end;

procedure TDiskDiffsDlg.ApplyChecks;
var
  i: Integer;
begin
  for i := 0 to FilesListBox.Count-1 do
    if not FilesListBox.Checked[i] then
      FIgnoreList.Add(FilesListBox.Items.Objects[i]);
end;

destructor TDiskDiffsDlg.Destroy;
begin
  ClearCache;
  FCachedDiffs.Free;
  inherited Destroy;
end;

end.

