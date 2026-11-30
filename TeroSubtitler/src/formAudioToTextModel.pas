{*
 *  URUWorks Tero Subtitler
 *
 *  The contents of this file are used with permission, subject to
 *  the Mozilla Public License Version 2.0 (the "License"); you may
 *  not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *  http://www.mozilla.org/MPL/2.0.html
 *
 *  Software distributed under the License is distributed on an
 *  "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 *  implied. See the License for the specific language governing
 *  rights and limitations under the License.
 *
 *  Copyright (C) 2023-2026 URUWorks, uruworks@gmail.com.
 *}

unit formAudioToTextModel;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLTranslator;

type

  { TfrmAudioToTextModel }

  TfrmAudioToTextModel = class(TForm)
    btnClose: TButton;
    btnDownload: TButton;
    cboModel: TComboBox;
    procedure btnCloseClick(Sender: TObject);
    procedure btnDownloadClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    function ModelIsInstalled(const AName: String): Boolean;
    function ModelCaption(const AIndex: Integer): String;
    procedure SetControlsEnabled(const AValue: Boolean);
  public

  end;

  TModelInfo = record
    Name,
    Size,
    URL : String;
  end;

  TModels = array of TModelInfo;

var
  frmAudioToTextModel: TfrmAudioToTextModel;

// -----------------------------------------------------------------------------

implementation

uses
  procWorkspace, procConfig, procTypes, formDownload, procDialogs, procLocalize, UWSystem.InetUtils;

const
  Models: TModels =
  (
    (Name: 'base'; Size: '142 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-base.bin'),
    (Name: 'base.en'; Size: '142 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-base.en.bin'),
    (Name: 'base-q5_1'; Size: '60 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-base-q5_1.bin'),
    (Name: 'base.en-q5_1'; Size: '60 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-base.en-q5_1.bin'),
    (Name: 'tiny'; Size: '75 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny.bin'),
    (Name: 'tiny.en'; Size: '75 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny.en.bin'),
    (Name: 'tiny-q5_1'; Size: '33 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny-q5_1.bin'),
    (Name: 'tiny.en-q5_1'; Size: '33 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny.en-q5_1.bin'),
    (Name: 'tiny.en-q8_0'; Size: '44 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny.en-q8_0.bin'),
    (Name: 'small'; Size: '466 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-small.bin'),
    (Name: 'small.en'; Size: '466 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-small.en.bin'),
    (Name: 'small-q5_1'; Size: '190 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-small-q5_1.bin'),
    (Name: 'small.en-q5_1'; Size: '190 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-small.en-q5_1.bin'),
    (Name: 'medium'; Size: '1.5 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-medium.bin'),
    (Name: 'medium.en'; Size: '1.5 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-medium.en.bin'),
    (Name: 'medium-q5_0'; Size: '539 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-medium-q5_0.bin'),
    (Name: 'medium.en-q5_0'; Size: '539 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-medium.en-q5_0.bin'),
    (Name: 'large-v1'; Size: '2.9 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v1.bin'),
    (Name: 'large-v2'; Size: '2.9 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v2.bin'),
    (Name: 'large-v2-q5_0'; Size: '1.08 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v2-q5_0.bin'),
    (Name: 'large-v3'; Size: '3.1 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3.bin'),
    (Name: 'large-v3-q5_0'; Size: '1.08 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-q5_0.bin'),
    (Name: 'large-v3-turbo'; Size: '1.62 GB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo.bin'),
    (Name: 'large-v3-turbo-q5_0'; Size: '574 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo-q5_0.bin'),
    (Name: 'large-v3-turbo-q8_0'; Size: '874 MB'; URL: 'https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo-q8_0.bin')
  );

  FasterModels: TModels =
  (
    (Name: 'base'; Size: '148 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-base/resolve/main/'),
    (Name: 'base.en'; Size: '148 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-base.en/resolve/main/'),
    (Name: 'tiny'; Size: '78 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-tiny/resolve/main/'),
    (Name: 'tiny.en'; Size: '78 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-tiny.en/resolve/main/'),
    (Name: 'small'; Size: '488 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-small/resolve/main/'),
    (Name: 'small.en'; Size: '488 MB'; URL: 'https://huggingface.co/Systran/faster-whisper-small.en/resolve/main/'),
    (Name: 'medium'; Size: '1.53 GB'; URL: 'https://huggingface.co/Systran/faster-whisper-medium/resolve/main/'),
    (Name: 'medium.en'; Size: '1.53 GB'; URL: 'https://huggingface.co/Systran/faster-whisper-medium.en/resolve/main/'),
    (Name: 'large-v1'; Size: '3.1 GB'; URL: 'https://huggingface.co/Systran/faster-whisper-large-v1/resolve/main/'),
    (Name: 'large-v2'; Size: '3.1 GB'; URL: 'https://huggingface.co/Systran/faster-whisper-large-v2/resolve/main/'),
    (Name: 'large-v3'; Size: '3.1 GB'; URL: 'https://huggingface.co/Systran/faster-whisper-large-v3/resolve/main/'),
    (Name: 'distil-small.en'; Size: '334 MB'; URL: 'https://huggingface.co/Systran/faster-distil-whisper-small.en/resolve/main/'),
    (Name: 'distil-medium.en'; Size: '789 MB'; URL: 'https://huggingface.co/Systran/faster-distil-whisper-medium.en/resolve/main/'),
    (Name: 'distil-large-v2'; Size: '1.51 GB'; URL: 'https://huggingface.co/Systran/faster-distil-whisper-large-v2/resolve/main/'),
    (Name: 'distil-large-v3'; Size: '1.51 GB'; URL: 'https://huggingface.co/Systran/faster-distil-whisper-large-v3/resolve/main/')
  );

  FasterModelFiles: array[0..5] of String = ('config.json', 'model.bin', 'preprocessor_config.json', 'tokenizer.json', 'vocabulary.json', 'vocabulary.txt');

var
  ModelsToUse: TModels;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmAudioToTextModel }

// -----------------------------------------------------------------------------

function TfrmAudioToTextModel.ModelIsInstalled(const AName: String): Boolean;
var
  Dir: String;
begin
  if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
    Exit(FileExists(ConcatPaths([WhisperModelsFolder, AName+'.bin'])));

  Dir := ConcatPaths([WhisperModelsFolder, 'faster-whisper-'+AName]);
  Result := FileExists(ConcatPaths([Dir, 'model.bin'])) and
    FileExists(ConcatPaths([Dir, 'config.json'])) and
    (FileExists(ConcatPaths([Dir, 'vocabulary.json'])) or
     FileExists(ConcatPaths([Dir, 'vocabulary.txt'])));
end;

// -----------------------------------------------------------------------------

function TfrmAudioToTextModel.ModelCaption(const AIndex: Integer): String;
var
  Model: TModelInfo;
begin
  Model := ModelsToUse[AIndex];
  Result := Format('%s (%s)', [Model.Name, Model.Size]);
  if ModelIsInstalled(Model.Name) then Result := '* ' + Result;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.FormCreate(Sender: TObject);
var
  i: Integer;
begin
  if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
    ModelsToUse := Models
  else
    ModelsToUse := FasterModels;

  cboModel.Items.BeginUpdate;
  for i := 0 to Length(ModelsToUse)-1 do
    cboModel.Items.Add(ModelCaption(i));

  if cboModel.Items.Count > 0 then cboModel.ItemIndex := 0;
  cboModel.Items.EndUpdate;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmAudioToTextModel := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.btnDownloadClick(Sender: TObject);
var
  s, d, f: String;
  i, ModelIndex: Integer;
  Model: TModelInfo;
  ModelDownloaded: Boolean;
begin
  ModelIndex := cboModel.ItemIndex;
  if ModelIndex < 0 then Exit;
  Model := ModelsToUse[ModelIndex];

  SetControlsEnabled(False);
  try
    ModelDownloaded := False;
    if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
    begin
      s := ConcatPaths([WhisperModelsFolder, Model.Name+'.bin']);
      if ShowDownloadDialog(Model.URL, s) <> dfCompleted then Exit;
      ModelDownloaded := True;
    end
    else
    begin
      d := ConcatPaths([WhisperModelsFolder, 'faster-whisper-' + Model.Name]);
      CreateDir(d);
      for i := Low(FasterModelFiles) to High(FasterModelFiles) do
      begin
        s := ConcatPaths([d, FasterModelFiles[i]]);
        f := Model.URL + FasterModelFiles[i];
        if FileExistsInServer(f) then
        begin
          if ShowDownloadDialog(f, s) <> dfCompleted then Exit;
          if FasterModelFiles[i] = 'model.bin' then ModelDownloaded := True;
        end;
      end;
    end;

    if not ModelDownloaded or not ModelIsInstalled(Model.Name) then
    begin
      ShowErrorMessageDialog(lngFailedToDownload);
      Exit;
    end;
  finally
    cboModel.Items[ModelIndex] := ModelCaption(ModelIndex);
    cboModel.ItemIndex := ModelIndex;
    SetControlsEnabled(True);
  end;
  ShowMessageDialog(lngDownloadCompleted);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToTextModel.SetControlsEnabled(const AValue: Boolean);
begin
  cboModel.Enabled := AValue;
  btnDownload.Enabled := AValue;
  btnClose.Enabled := AValue;
end;

// -----------------------------------------------------------------------------

end.

