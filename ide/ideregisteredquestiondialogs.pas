unit IdeRegisteredQuestionDialogs;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fgl, IDEDialogs, LCLStrConsts, EnvironmentOpts, QuestionDialogPresets,
  System.UITypes;

type
  { TIdeRegisteredQuestionDlg }

  TIdeRegisteredQuestionDlg = class
  private type
    TButtonResult = record
        Res: TModalResult;
        HasCaption: boolean; // caption may be explicit empty string
        Caption: String;
        PCaption: PString; // pointer to resource string
      end;
    TButtonResults = array of TButtonResult;
  private
    FId: string;
    FName: PString;
    FAnswers: TButtonResults;
    FOnChange: TUserSetDlgChoiceChangedEvent;
    function GetCaption: AnsiString;
  public
    constructor Create(const AnId: string; AName: PString);
    property Id: string read FId;
    property Name: PString read FName;
    property Caption: AnsiString read GetCaption;
    property OnChange: TUserSetDlgChoiceChangedEvent read FOnChange;
  end;

  { TIdeRegisteredQuestionDlgList }

  TIdeRegisteredQuestionDlgList = class(specialize TFPGObjectList<TIdeRegisteredQuestionDlg>,
    IUserSetDialogChoices, IRegisteredQuestionDialogs)
  private
    FLockSentChange: Boolean;
    function GetButtonCaption(AnId: string; AButtonRes: TModalResult): String;
    function GetCaption(AnId: string): String;
  public //IRegisteredQuestionDialogs
    procedure SentOnChange(AnId: String; ChoiceIsPreset: Boolean; AValue: TModalResult);
  public // IUserSetDialogChoices
    procedure RegisterDialog(AnId: String; AName: PString);
    procedure RegisterDialog(AnId: String; AName: PString;
      const AnAvailableChoices: array of const; // TModalResult, string
      AOnChangeCallback: TUserSetDlgChoiceChangedEvent = nil
    );
    procedure ApplyUserSetChoice(AnId: String; AValue: TModalResult);
    procedure RemoveUserSetChoice(AnId: String);
    function GetUserSetChoice(AnId: String; out AValue: TModalResult): boolean;
  public
    function IndexOfId(AnId: String): integer;
    function Find(AnId: String): TIdeRegisteredQuestionDlg;
    property Caption[AnId: string]: String read GetCaption;
    property ButtonCaption[AnId: string; AButtonRes: TModalResult]: String read GetButtonCaption;
  end;

var
  IdeRegisteredQuestionDlgList: TIdeRegisteredQuestionDlgList;

implementation

{ TIdeRegisteredQuestionDlg }

function TIdeRegisteredQuestionDlg.GetCaption: AnsiString;
begin
  Result := FName^;
end;

constructor TIdeRegisteredQuestionDlg.Create(const AnId: string; AName: PString);
begin
  FId := AnId;
  FName := AName;
end;

{ TIdeRegisteredQuestionDlgList }

function TIdeRegisteredQuestionDlgList.GetCaption(AnId: string): String;
var
  i: Integer;
begin
  Result := '';
  i := IndexOfId(AnId);
  if i >= 0 then
    Result := Items[i].Caption;
end;

function TIdeRegisteredQuestionDlgList.GetButtonCaption(AnId: string; AButtonRes: TModalResult
  ): String;
var
  itm: TIdeRegisteredQuestionDlg;
  i: integer;
begin
  itm := Find(AnId);
  if Length(itm.FAnswers) > 0 then begin
    i := Length(itm.FAnswers)-1;
    while i >= 0 do begin
      if itm.FAnswers[i].Res = AButtonRes then begin
        if itm.FAnswers[i].PCaption <> nil then begin
          Result := itm.FAnswers[i].PCaption^;
          exit;
        end
        else
        if itm.FAnswers[i].HasCaption then begin
          Result := itm.FAnswers[i].Caption;
          exit;
        end;

        break; // resolve default mr results
      end;
      dec(i);
    end;

    if i < 0 then begin // not found
      result := '>>Invalid value<<';
      exit;
    end;
  end;

  case AButtonRes of
    mrOk       : Result := rsMbOK;
    mrCancel   : Result := rsmbCancel;
    mrYes      : Result := rsmbYes;
    mrNo       : Result := rsmbNo;
    mrAbort    : Result := rsmbAbort;
    mrRetry    : Result := rsmbRetry;
    mrIgnore   : Result := rsmbIgnore;
    mrAll      : Result := rsmbAll;
    mrYesToAll : Result := rsmbYesToAll;
    mrNoToAll  : Result := rsmbNoToAll;
    else result := '>>Unknown value<<'
  end;
end;

procedure TIdeRegisteredQuestionDlgList.SentOnChange(AnId: String; ChoiceIsPreset: Boolean;
  AValue: TModalResult);
var
  Itm: TIdeRegisteredQuestionDlg;
begin
  if FLockSentChange then exit;
  Itm := Find(AnId);
  if (Itm <> nil) and (itm.OnChange <> nil) then
    Itm.OnChange(AnId, ChoiceIsPreset, AValue);
end;

procedure TIdeRegisteredQuestionDlgList.RegisterDialog(AnId: String; AName: PString);
begin
  RegisterDialog(AnId, AName, [], nil);
end;

procedure TIdeRegisteredQuestionDlgList.RegisterDialog(AnId: String; AName: PString;
  const AnAvailableChoices: array of const; AOnChangeCallback: TUserSetDlgChoiceChangedEvent);
var
  Itm: TIdeRegisteredQuestionDlg;
  i, j: Integer;
begin
  If IndexOfId(AnId) >= 0 then
    raise Exception.Create('Duplicate ID for dialog user presets');
  Itm := TIdeRegisteredQuestionDlg.Create(AnId, AName);
  Itm.FOnChange := AOnChangeCallback;

  SetLength(Itm.FAnswers, Length(AnAvailableChoices));
  i := 0;
  j := 0;
  while i < Length(AnAvailableChoices) do begin
    if AnAvailableChoices[i].VType = vtInteger then begin
      Itm.FAnswers[j].Res := AnAvailableChoices[i].VInteger;
      Itm.FAnswers[j].PCaption := nil;
      inc(i);
      if i < Length(AnAvailableChoices) then begin
        Itm.FAnswers[j].HasCaption := True;
        case AnAvailableChoices[i].VType of
          vtPointer:    begin
                        Itm.FAnswers[j].PCaption := PString(AnAvailableChoices[i].VPointer);
                        Itm.FAnswers[j].HasCaption := False;
                        end;
          vtString:     Itm.FAnswers[j].Caption := AnAvailableChoices[i].VString^;
          vtAnsiString: Itm.FAnswers[j].Caption := AnsiString(AnAvailableChoices[i].VAnsiString);
          vtChar:       Itm.FAnswers[j].Caption := AnAvailableChoices[i].VChar;
          vtPChar:      Itm.FAnswers[j].Caption := AnAvailableChoices[i].VPChar;
          vtPWideChar:  Itm.FAnswers[j].Caption := AnAvailableChoices[i].VPWideChar;
          vtWideChar:   Itm.FAnswers[j].Caption := AnsiString(AnAvailableChoices[i].VWideChar);
          vtWidestring: Itm.FAnswers[j].Caption := AnsiString(WideString(AnAvailableChoices[i].VWideString));
          else          begin
                        dec(i); // undo the inc(i) below
                        Itm.FAnswers[j].HasCaption := False;
                        end;
        end;
        inc(i);
      end;
      inc(j);
    end
    else
      raise Exception.Create('TIdeRegisteredQuestionDlgList.RegisterDialog Integer expected for AvailableChoices');
  end;
  SetLength(Itm.FAnswers, j);

  Add(Itm);
end;

procedure TIdeRegisteredQuestionDlgList.ApplyUserSetChoice(AnId: String;
  AValue: TModalResult);
var
  t: TModalResult;
begin
  if EnvironmentOptions= nil then exit;

  if EnvironmentOptions.PresetQuestionDlgChoices.FindChosenValue(AnId, t) and (t = AValue) then
    exit;

  FLockSentChange := True;
  try
    EnvironmentOptions.PresetQuestionDlgChoices.Remove(AnId);
  finally
    FLockSentChange := False;
  end;
  EnvironmentOptions.PresetQuestionDlgChoices.Add(AnId, AValue);
end;

procedure TIdeRegisteredQuestionDlgList.RemoveUserSetChoice(AnId: String);
begin
  if EnvironmentOptions= nil then exit;
  EnvironmentOptions.PresetQuestionDlgChoices.Remove(AnId);
end;

function TIdeRegisteredQuestionDlgList.GetUserSetChoice(AnId: String; out
  AValue: TModalResult): boolean;
var
  itm: TEnvQuestionDlgPreset;
begin
  if EnvironmentOptions.PresetQuestionDlgChoices = nil then exit(False);
  itm := EnvironmentOptions.PresetQuestionDlgChoices.Find(AnId);
  Result := itm <> nil;
  if Result then
    AValue := itm.PresetChosenValue
  else
    AValue := mrNone;
end;

function TIdeRegisteredQuestionDlgList.IndexOfId(AnId: String): integer;
begin
  Result := Count - 1;
  while (Result >= 0) and (Items[Result].Id <> AnId) do
    dec(Result);
end;

function TIdeRegisteredQuestionDlgList.Find(AnId: String): TIdeRegisteredQuestionDlg;
var
  i: Integer;
begin
  i := IndexOfId(AnId);
  Result := nil;
  if i >= 0 then
    Result := Items[i];
end;

initialization
  IdeRegisteredQuestionDlgList := TIdeRegisteredQuestionDlgList.Create;
  RegisteredQuestionDialogs := IdeRegisteredQuestionDlgList;
  UserSetDialogChoices := IdeRegisteredQuestionDlgList;


finalization
  FreeAndNil(IdeRegisteredQuestionDlgList);
  RegisteredQuestionDialogs := nil;
  UserSetDialogChoices := nil;

end.

