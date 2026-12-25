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

unit procTranslateAI;

// Translation with a language model (#328), through the chat completions API
// of OpenAI, that Ollama, LM Studio, llama.cpp and most servers also give
// (http://localhost:11434/v1 for Ollama). The entries go in groups, so the
// model translates with the context of the dialogue, and it's asked to keep
// the tags, the line breaks and the characters per line

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpjson, jsonparser, fphttpclient, opensslsockets;

type

  TAITranslateSettings = record
    URL      : String;  // base url of the API, up to /v1
    Model    : String;
    APIKey   : String;  // not needed for a local server
    MaxCPL   : Integer; // characters per line, 0 = no limit
    Source   : String;  // language names, in English; Source '' = detect
    Target   : String;
  end;

  { TAITranslateJob }

  // one request, made out of the main thread so the window answers (and can
  // be cancelled) while the model works, which can take a while. The main
  // thread only uses this object (counted references, the thread has one
  // too): a cancelled request is left to end on its own, without waiting
  IAITranslateJob = interface
    ['{6E0B7C42-7F1D-4C55-9C1B-2E7A2B9A4D11}']
    function Done: Boolean;
    function Results: TStringArray; // '' = not translated
    function Error: String;
    procedure Cancel;
  end;

// starts the request of ATexts
function AITranslateStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;

const
  AIDefaultOpenAIURL = 'https://api.openai.com/v1';
  AIDefaultOllamaURL = 'http://localhost:11434/v1';
  AIDefaultOpenAIModel = 'gpt-4o-mini';
  AIDefaultOllamaModel = 'llama3.1';
  AIBatchSize = 20; // entries in each request

// the request and its answer, without the network (also for tests)
function AIBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
function AIParseResponse(const AResponse: String; const ACount: Integer; out AResults: TStringArray; out AError: String): Boolean;
// the json of the model, alone (it may come inside ```json ... ``` or text)
function AIExtractJSON(const AContent: String): String;

// -----------------------------------------------------------------------------

implementation

const
  HTTPConnectTimeout = 15000;  // ms
  HTTPIOTimeout      = 300000; // ms, a local model on cpu can be slow

// -----------------------------------------------------------------------------

function NormalizeLineBreaks(const S: String): String;
begin
  Result := StringReplace(S, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
end;

// -----------------------------------------------------------------------------

function AIBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
var
  Root, SysMsg, UserMsg: TJSONObject;
  Msgs, Lines: TJSONArray;
  Input: TJSONObject;
  i: Integer;
  Prompt, Src: String;
begin
  if ASettings.Source = '' then
    Src := 'the language of the text'
  else
    Src := ASettings.Source;

  Prompt := 'You are a professional subtitle translator. Translate the subtitles ' +
    'from ' + Src + ' to ' + ASettings.Target + '. They are consecutive lines of ' +
    'the same video: use them as context, keep the meaning, the tone and the ' +
    'register, and make the translation natural and short enough to be read.' + LineEnding +
    'Rules:' + LineEnding +
    '- Keep the line breaks (\n) of each subtitle where they make sense, and no more lines than the original.' + LineEnding;
  if ASettings.MaxCPL > 0 then
    Prompt := Prompt + '- Each line must have at most ' + IntToStr(ASettings.MaxCPL) + ' characters.' + LineEnding;
  Prompt := Prompt +
    '- Keep every tag exactly as it is and around the same words: HTML tags like <i>, <b>, <u>, <font ...>, and ASS tags in braces like {\i1} or {\an8}.' + LineEnding +
    '- Keep URLs, numbers, names and a leading dash of dialogue ("- ").' + LineEnding +
    '- Translate each subtitle on its own: never join, split, add or drop subtitles.' + LineEnding +
    '- Answer only with JSON: {"subtitles":[{"id":<the same id>,"text":"<translation>"}]}, one item for each id, nothing else.';

  Input := TJSONObject.Create;
  Lines := TJSONArray.Create;
  for i := 0 to High(ATexts) do
    Lines.Add(TJSONObject.Create(['id', i+1, 'text', NormalizeLineBreaks(ATexts[i])]));
  Input.Add('subtitles', Lines);

  Root := TJSONObject.Create;
  try
    Root.Add('model', ASettings.Model);
    Root.Add('temperature', 0.2);
    Root.Add('stream', False);
    Msgs := TJSONArray.Create;
    SysMsg := TJSONObject.Create(['role', 'system', 'content', Prompt]);
    UserMsg := TJSONObject.Create(['role', 'user', 'content', Input.AsJSON]);
    Msgs.Add(SysMsg);
    Msgs.Add(UserMsg);
    Root.Add('messages', Msgs);
    Result := Root.AsJSON;
  finally
    Root.Free;
    Input.Free;
  end;
end;

// -----------------------------------------------------------------------------

function AIExtractJSON(const AContent: String): String;
var
  a, b: Integer;
begin
  // reasoning models (deepseek-r1, qwen3...) write <think>...</think> first
  Result := AContent;
  a := Pos('</think>', Result);
  if a > 0 then Delete(Result, 1, a + Length('</think>') - 1);
  a := Pos('{', Result);
  b := LastDelimiter('}', Result);
  if (a > 0) and (b > a) then
    Result := Copy(Result, a, b - a + 1)
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

function AIParseResponse(const AResponse: String; const ACount: Integer; out AResults: TStringArray; out AError: String): Boolean;
var
  Data, Content, Items: TJSONData;
  Inner: TJSONData;
  i, id, Got: Integer;
  Item: TJSONObject;
  s: String;
begin
  Result := False;
  AError := '';
  SetLength(AResults, ACount);
  for i := 0 to ACount-1 do AResults[i] := '';

  Data := NIL;
  Inner := NIL;
  try
    try
      Data := GetJSON(AResponse);
      // an error of the server: {"error": {"message": "..."}} or {"error": "..."}
      if (Data.JSONType = jtObject) and (TJSONObject(Data).Find('error') <> NIL) then
      begin
        Content := TJSONObject(Data).Find('error');
        if (Content.JSONType = jtObject) and (TJSONObject(Content).Find('message') <> NIL) then
          AError := TJSONObject(Content).Get('message', '')
        else
          AError := Content.AsString;
        Exit;
      end;

      Content := Data.FindPath('choices[0].message.content');
      if (Content = NIL) or (Content.JSONType <> jtString) then
      begin
        AError := 'The answer of the server has no text';
        Exit;
      end;

      s := AIExtractJSON(Content.AsString);
      if s = '' then
      begin
        AError := 'The model did not answer with the translations';
        Exit;
      end;
      Inner := GetJSON(s);
      Items := NIL;
      if Inner.JSONType = jtObject then
        Items := TJSONObject(Inner).Find('subtitles')
      else if Inner.JSONType = jtArray then
        Items := Inner;
      if (Items = NIL) or (Items.JSONType <> jtArray) then
      begin
        AError := 'The model did not answer with the translations';
        Exit;
      end;

      Got := 0;
      for i := 0 to Items.Count-1 do
        if Items.Items[i].JSONType = jtObject then
        begin
          Item := TJSONObject(Items.Items[i]);
          id := Item.Get('id', 0);
          // without ids, in order
          if (id = 0) and (Item.Find('id') = NIL) then id := i+1;
          if (id >= 1) and (id <= ACount) and (Item.Find('text') <> NIL) and
            (Item.Find('text').JSONType = jtString) then
          begin
            s := Trim(NormalizeLineBreaks(Item.Get('text', '')));
            // the literal \n a model may write instead of a line break
            s := StringReplace(s, '\n', #10, [rfReplaceAll]);
            if (s <> '') and (AResults[id-1] = '') then Inc(Got);
            AResults[id-1] := StringReplace(s, #10, LineEnding, [rfReplaceAll]);
          end;
        end;

      Result := Got > 0;
      if not Result then AError := 'The model did not answer with the translations';
    except
      on E: Exception do
      begin
        if AError = '' then AError := E.Message;
        Result := False;
      end;
    end;
  finally
    Inner.Free;
    Data.Free;
  end;
end;

// -----------------------------------------------------------------------------

type

  { TAITranslateJobImpl }

  TAITranslateJobImpl = class(TInterfacedObject, IAITranslateJob)
  public
    FSettings  : TAITranslateSettings;
    FTexts     : TStringArray;
    FResults   : TStringArray;
    FError     : String;
    FDone      : Boolean;
    FCancelled : Boolean;
    function Done: Boolean;
    function Results: TStringArray;
    function Error: String;
    procedure Cancel;
  end;

  { TAITranslateThread }

  TAITranslateThread = class(TThread)
  private
    FJob: IAITranslateJob; // keeps the job alive until the thread ends
    FImpl: TAITranslateJobImpl;
  protected
    procedure Execute; override;
  public
    constructor Create(const AJob: TAITranslateJobImpl);
  end;

// -----------------------------------------------------------------------------

function TAITranslateJobImpl.Done: Boolean;
begin
  ReadBarrier;
  Result := FDone;
end;

function TAITranslateJobImpl.Results: TStringArray;
begin
  Result := Copy(FResults);
end;

function TAITranslateJobImpl.Error: String;
begin
  Result := FError;
end;

procedure TAITranslateJobImpl.Cancel;
begin
  FCancelled := True;
end;

// -----------------------------------------------------------------------------

constructor TAITranslateThread.Create(const AJob: TAITranslateJobImpl);
begin
  inherited Create(True);
  FreeOnTerminate := True;
  FImpl := AJob;
  FJob := AJob;
end;

// -----------------------------------------------------------------------------

procedure TAITranslateThread.Execute;
var
  Client: TFPHTTPClient;
  Body: TStringStream;
  Answer, AURL, AErr: String;
  AResults: TStringArray;
begin
  AErr := '';
  SetLength(AResults, 0);
  try
    AURL := Trim(FImpl.FSettings.URL);
    while (AURL <> '') and (AURL[Length(AURL)] = '/') do
      SetLength(AURL, Length(AURL)-1);
    // the base url of the API, or the whole one
    if not AURL.EndsWith('/chat/completions') then
      AURL := AURL + '/chat/completions';

    Client := TFPHTTPClient.Create(NIL);
    Body := TStringStream.Create(AIBuildRequest(FImpl.FSettings, FImpl.FTexts));
    try
      Client.ConnectTimeout := HTTPConnectTimeout;
      Client.IOTimeout := HTTPIOTimeout;
      Client.AllowRedirect := True;
      Client.AddHeader('Content-Type', 'application/json');
      Client.AddHeader('Accept', 'application/json');
      if Trim(FImpl.FSettings.APIKey) <> '' then
        Client.AddHeader('Authorization', 'Bearer ' + Trim(FImpl.FSettings.APIKey));
      Client.RequestBody := Body;
      try
        // any status: the body of an error says why (wrong key, model...)
        Answer := Client.Post(AURL);
      except
        on E: Exception do
        begin
          Answer := '';
          AErr := E.Message;
        end;
      end;
      if Answer <> '' then
      begin
        if not AIParseResponse(Answer, Length(FImpl.FTexts), AResults, AErr) and (AErr = '') then
          AErr := Format('HTTP %d', [Client.ResponseStatusCode]);
      end
      else if AErr = '' then
        AErr := Format('HTTP %d', [Client.ResponseStatusCode]);
    finally
      Client.RequestBody := NIL;
      Body.Free;
      Client.Free;
    end;
  except
    on E: Exception do
      AErr := E.Message;
  end;
  if Length(AResults) <> Length(FImpl.FTexts) then
    SetLength(AResults, Length(FImpl.FTexts));
  FImpl.FResults := AResults;
  FImpl.FError := AErr;
  WriteBarrier;
  FImpl.FDone := True;
  FImpl := NIL;
  FJob := NIL;
end;

// -----------------------------------------------------------------------------

function AITranslateStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;
var
  Job: TAITranslateJobImpl;
begin
  Job := TAITranslateJobImpl.Create;
  Job.FSettings := ASettings;
  Job.FTexts := Copy(ATexts);
  Job.FDone := False;
  Result := Job;
  TAITranslateThread.Create(Job).Start;
end;

end.
