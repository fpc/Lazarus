unit QuestionDialogPresets;
{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fgl, Contnrs, System.UITypes, Laz2_XMLCfg;

type

  { TEnvQuestionDlgPreset }

  TEnvQuestionDlgPreset = class
  private
    FId: string;
    FPresetChosenValue: TModalResult;
  public
    constructor Create(const AnId: string; AChosenValue: TModalResult);
    property Id: string read FId;
    property PresetChosenValue: TModalResult read FPresetChosenValue;
  end;

  { TEnvQuestionDlgPresets }

  TEnvQuestionDlgPresets = class
  private type
    TItemList = specialize TFPGObjectList<TEnvQuestionDlgPreset>;
  private
    FItems: TItemList;
    FChangeStamp: QWord;
    FLastSavedChangeStamp: QWord;
    function GetCount: integer;
    function GetItems(Index: integer): TEnvQuestionDlgPreset;
    function GetModified: boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
    procedure IncreaseChangeStamp;

    function IndexOf(const AnId: string): integer;
    function Find(const AnId: string): TEnvQuestionDlgPreset;
    // Returns False and AChosenValue=mrNone if AnId is unknown
    function FindChosenValue(const AnId: string; out AChosenValue: TModalResult): boolean;
    function Add(const AnId: string; AChosenValue: TModalResult): TEnvQuestionDlgPreset;
    procedure Delete(Index: integer);
    procedure Remove(AnId: string);

    procedure Load(AConfig: TRttiXMLConfig; APath: string);
    procedure Save(AConfig: TRttiXMLConfig; APath: string);

    property Count: integer read GetCount;
    property Items[Index: integer]: TEnvQuestionDlgPreset read GetItems; default;
    property ChangeStamp: QWord read FChangeStamp;
    property LastSavedChangeStamp: QWord read FLastSavedChangeStamp;
    property Modified: boolean read GetModified;
  end;

  {$Interfaces CORBA}
  IRegisteredQuestionDialogs = interface ['{B159A82E-BDC9-424B-9978-2E1040951297}']
    procedure SentOnChange(AnId: String; ChoiceIsPreset: Boolean; AValue: TModalResult);
  end;

  var
    RegisteredQuestionDialogs: IRegisteredQuestionDialogs;

implementation

{ TEnvQuestionDlgPreset }

constructor TEnvQuestionDlgPreset.Create(const AnId: string;
  AChosenValue: TModalResult);
begin
  inherited Create;
  FId := AnId;
  FPresetChosenValue := AChosenValue;
end;

{ TEnvQuestionDlgPresets }

constructor TEnvQuestionDlgPresets.Create;
begin
  inherited Create;
  FItems := TItemList.Create(True);
end;

destructor TEnvQuestionDlgPresets.Destroy;
begin
  FreeAndNil(FItems);
  inherited Destroy;
end;

function TEnvQuestionDlgPresets.GetCount: integer;
begin
  Result := FItems.Count;
end;

function TEnvQuestionDlgPresets.GetItems(Index: integer): TEnvQuestionDlgPreset;
begin
  Result := FItems[Index];
end;

function TEnvQuestionDlgPresets.GetModified: boolean;
begin
  Result := FChangeStamp <> FLastSavedChangeStamp;
end;

procedure TEnvQuestionDlgPresets.IncreaseChangeStamp;
begin
  if FChangeStamp < High(QWord) then
    inc(FChangeStamp)
  else
    FChangeStamp := Low(QWord);
end;

procedure TEnvQuestionDlgPresets.Clear;
begin
  if Count = 0 then exit;
  while Count > 0 do
    Delete(Count-1);
  FItems.Clear;
  IncreaseChangeStamp;
end;

function TEnvQuestionDlgPresets.IndexOf(const AnId: string): integer;
begin
  Result := Count - 1;
  while (Result >= 0) and (Items[Result].Id <> AnId) do
    dec(Result);
end;

function TEnvQuestionDlgPresets.Find(const AnId: string): TEnvQuestionDlgPreset;
var
  i: integer;
begin
  i := IndexOf(AnId);
  if i >= 0 then
    Result := Items[i]
  else
    Result := nil;
end;

function TEnvQuestionDlgPresets.FindChosenValue(const AnId: string; out
  AChosenValue: TModalResult): boolean;
var
  Item: TEnvQuestionDlgPreset;
begin
  Item := Find(AnId);
  Result := Item <> nil;
  if Result then
    AChosenValue := Item.PresetChosenValue
  else
    AChosenValue := mrNone;
end;

function TEnvQuestionDlgPresets.Add(const AnId: string;
  AChosenValue: TModalResult): TEnvQuestionDlgPreset;
begin
  if AnId = '' then
    raise Exception.Create('TEnvQuestionDlgPresets.Add: empty Id');
  Result := Find(AnId);
  if Result = nil then
  begin
    Result := TEnvQuestionDlgPreset.Create(AnId, AChosenValue);
    FItems.Add(Result);
  end
  else begin
    if Result.PresetChosenValue = AChosenValue then exit;
    Result.FPresetChosenValue := AChosenValue;
  end;
  IncreaseChangeStamp;

  if RegisteredQuestionDialogs <> nil then
    RegisteredQuestionDialogs.SentOnChange(AnId, True, AChosenValue);
end;

procedure TEnvQuestionDlgPresets.Delete(Index: integer);
var
  id: String;
begin
  id := Items[Index].Id;
  FItems.Delete(Index);
  IncreaseChangeStamp;

  if RegisteredQuestionDialogs <> nil then
    RegisteredQuestionDialogs.SentOnChange(Id, False, mrNone);
end;

procedure TEnvQuestionDlgPresets.Remove(AnId: string);
var
  i: Integer;
begin
  i := IndexOf(AnId);
  if i >= 0 then Delete(i);

  if RegisteredQuestionDialogs <> nil then
    RegisteredQuestionDialogs.SentOnChange(AnId, False, mrNone);
end;

procedure TEnvQuestionDlgPresets.Load(AConfig: TRttiXMLConfig; APath: string);
var
  i, Cnt: integer;
  SubPath, AnId: string;
begin
  Clear;
  APath := APath + 'Values/';
  Cnt := AConfig.GetListItemCount(APath, 'Item', False);
  for i := 1 to Cnt do
  begin
    SubPath := APath + 'Item[' + IntToStr(i) + ']/';
    AnId := AConfig.GetValue(SubPath + 'Id', '');
    if AnId = '' then continue;
    Add(AnId, AConfig.GetValue(SubPath + 'PresetChosenValue', mrNone));
  end;
  FLastSavedChangeStamp := FChangeStamp;
end;

procedure TEnvQuestionDlgPresets.Save(AConfig: TRttiXMLConfig; APath: string);
var
  i: integer;
  SubPath: string;
begin
  APath := APath + 'Values';
  AConfig.DeletePath(APath);
  for i := 0 to Count - 1 do
  begin
    SubPath := APath + '/Item[' + IntToStr(i + 1) + ']/';
    AConfig.SetValue(SubPath + 'Id', Items[i].Id);
    AConfig.SetValue(SubPath + 'PresetChosenValue', Items[i].PresetChosenValue);
  end;
  FLastSavedChangeStamp := FChangeStamp;
end;

end.
