unit EnvQuestionDlgPresetsFrame;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, CheckLst, EnvironmentOpts,
  QuestionDialogPresets, IDEOptEditorIntf, IDEOptionsIntf, LazarusIDEStrConsts,
  IdeRegisteredQuestionDialogs;

type

  { TEnvQuestionDlgPresetsConfFrame }

  TEnvQuestionDlgPresetsConfFrame = class(TAbstractIDEOptionsEditor)
    lbPresets: TCheckListBox;
    lbNone: TLabel;
  public
    class function SupportedOptionsClass: TAbstractIDEOptionsClass; override;
    procedure Setup(ADialog: TAbstractOptionsEditorDialog); override;
    function GetTitle: String; override;
    procedure ReadSettings(AOptions: TAbstractIDEOptions); override;
    procedure WriteSettings(AOptions: TAbstractIDEOptions); override;
  end;

implementation

{$R *.lfm}

{ TEnvQuestionDlgPresetsConfFrame }

class function TEnvQuestionDlgPresetsConfFrame.SupportedOptionsClass: TAbstractIDEOptionsClass;
begin
  Result := TEnvironmentOptions;
end;

procedure TEnvQuestionDlgPresetsConfFrame.Setup(ADialog: TAbstractOptionsEditorDialog);
begin
  lbNone.Caption := optEdCompleteRemoveStoredChoicesForSel;
end;

function TEnvQuestionDlgPresetsConfFrame.GetTitle: String;
begin
  Result := optEdCompleteManagePresetChoicesForCon;
end;

procedure TEnvQuestionDlgPresetsConfFrame.ReadSettings(AOptions: TAbstractIDEOptions);
var
  i: Integer;
  itm: TEnvQuestionDlgPreset;
  n, b: String;
begin
  with AOptions as TEnvironmentOptions do begin
    if PresetQuestionDlgChoices.Count = 0 then
      lbNone.Caption := optEdCompleteThereAreNoStoredChoicesFo
    else
      lbNone.Caption := optEdCompleteRemoveStoredChoicesForSel;
    lbPresets.Visible := PresetQuestionDlgChoices.Count > 0;

    for i := 0 to PresetQuestionDlgChoices.Count - 1 do begin
      itm := PresetQuestionDlgChoices[i];
      n := IdeRegisteredQuestionDlgList.Caption[itm.Id];
      if n = '' then
        n := 'Unknown: '+itm.Id;

      b := IdeRegisteredQuestionDlgList.ButtonCaption[itm.id, itm.PresetChosenValue];
      if b <> '' then
        n := n + ': ' + b;
      lbPresets.AddItem(n, itm);
    end;
    lbPresets.CheckAll(cbChecked);
  end;
end;

procedure TEnvQuestionDlgPresetsConfFrame.WriteSettings(AOptions: TAbstractIDEOptions);
var
  itm: TEnvQuestionDlgPreset;
  i: Integer;
begin
  with AOptions as TEnvironmentOptions do begin
    for i := 0 to lbPresets.Count - 1 do begin
      if not lbPresets.Checked[i] then begin
        itm := TEnvQuestionDlgPreset(lbPresets.Items.Objects[i]);
        PresetQuestionDlgChoices.Remove(itm.Id);
      end;
    end;
  end;
end;

initialization
  RegisterIDEOptionsEditor(GroupEnvironment, TEnvQuestionDlgPresetsConfFrame, EnvOptionsDlgPresets);

end.

