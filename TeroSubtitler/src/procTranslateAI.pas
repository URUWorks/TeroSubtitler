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
    SourceCode : String; // the same, as codes of Google ('auto' or '' = detect), for DeepL
    TargetCode : String;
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
// the same, to review ATexts in the language ASettings.Source ('' = detect).
// The results are the texts corrected (the same text when nothing is wrong)
function AIReviewStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;

const
  AIDefaultOpenAIURL = 'https://api.openai.com/v1';
  AIDefaultOllamaURL = 'http://localhost:11434/v1';
  AIDefaultOpenAIModel = 'gpt-4o-mini';
  AIDefaultOllamaModel = 'llama3.1';
  AIBatchSize = 20; // entries in each request

// DeepL: ASettings.APIKey is the key of DeepL (its free keys end with ":fx"
// and go to its free server), and SourceCode/TargetCode the languages
function DeepLTranslateStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;

const
  DeepLBatchSize = 50; // texts in each request, the most DeepL takes

// the request and its answer, without the network (also for tests)
function DeepLURL(const AKey: String): String;
// the code of DeepL for a language of Google: target 'en' is EN-US, 'pt' PT-BR,
// 'zh-CN' ZH-HANS... ('' for 'auto' or '')
function DeepLLanguageCode(const ACulture: String; const ATarget: Boolean): String;
// a subtitle as the xml DeepL keeps: line breaks as <br/>, the tags of Tero
// for bold, italic, underline and strikeout as <b> <i> <u> <s>, and the other
// tags as <x n="..."/>, that DeepL moves but doesn't translate
function DeepLTextToXML(const AText: String; var ATags: TStringArray): String;
function DeepLXMLToText(const AXML: String; const ATags: TStringArray): String;
function DeepLBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray; out ATags: TStringArray): String;
function DeepLParseResponse(const AResponse: String; const ACount: Integer; const ATags: TStringArray; out AResults: TStringArray; out AError: String): Boolean;

function AIBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
function AIBuildReviewRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
function AIParseResponse(const AResponse: String; const ACount: Integer; out AResults: TStringArray; out AError: String): Boolean;
// the json of the model, alone (it may come inside ```json ... ``` or text)
function AIExtractJSON(const AContent: String): String;

// -----------------------------------------------------------------------------

implementation

uses
  RegExpr, Math;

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

// the body of a request: the instructions and the subtitles, with their ids
function BuildChatRequest(const AModel, APrompt: String; const ATexts: TStringArray): String;
var
  Root, SysMsg, UserMsg: TJSONObject;
  Msgs, Lines: TJSONArray;
  Input: TJSONObject;
  i: Integer;
begin
  Input := TJSONObject.Create;
  Lines := TJSONArray.Create;
  for i := 0 to High(ATexts) do
    Lines.Add(TJSONObject.Create(['id', i+1, 'text', NormalizeLineBreaks(ATexts[i])]));
  Input.Add('subtitles', Lines);

  Root := TJSONObject.Create;
  try
    Root.Add('model', AModel);
    Root.Add('temperature', 0.2);
    Root.Add('stream', False);
    Msgs := TJSONArray.Create;
    SysMsg := TJSONObject.Create(['role', 'system', 'content', APrompt]);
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

function AIBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
var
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

  Result := BuildChatRequest(ASettings.Model, Prompt, ATexts);
end;

// -----------------------------------------------------------------------------

function AIBuildReviewRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray): String;
var
  Prompt, Lang: String;
begin
  if ASettings.Source = '' then
    Lang := 'the language they are written in'
  else
    Lang := ASettings.Source;

  // only errors: a rewrite would be a different subtitle (and its timing,
  // its reading speed and its line lengths were already checked)
  Prompt := 'You are a professional subtitle proofreader. Review the subtitles, ' +
    'written in ' + Lang + ', and fix only real errors: spelling, typos, ' +
    'grammar (agreement, verb forms), punctuation and capitalization. They are ' +
    'consecutive lines of the same video: use them as context (a sentence can ' +
    'go on in the next subtitle).' + LineEnding +
    'Rules:' + LineEnding +
    '- Do not rephrase, translate, shorten, censor or change the style, the register, the slang or the words that are correct. Names and invented words stay as they are.' + LineEnding +
    '- If a subtitle has no errors, return it exactly as it is.' + LineEnding +
    '- Keep the line breaks (\n) where they are.' + LineEnding +
    '- Keep every tag exactly as it is and around the same words: HTML tags like <i>, <b>, <u>, <font ...>, and ASS tags in braces like {\i1} or {\an8}.' + LineEnding +
    '- Keep URLs, numbers and a leading dash of dialogue ("- "). Do not add a final period to a sentence that goes on in the next subtitle.' + LineEnding +
    '- Review each subtitle on its own: never join, split, add or drop subtitles.' + LineEnding +
    '- Answer only with JSON: {"subtitles":[{"id":<the same id>,"text":"<the subtitle reviewed>"}]}, one item for each id, nothing else.';

  Result := BuildChatRequest(ASettings.Model, Prompt, ATexts);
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

{ DeepL }

// -----------------------------------------------------------------------------

function DeepLURL(const AKey: String): String;
begin
  // the free keys end with ":fx" and only work on the free server
  if Trim(AKey).EndsWith(':fx') then
    Result := 'https://api-free.deepl.com/v2/translate'
  else
    Result := 'https://api.deepl.com/v2/translate';
end;

// -----------------------------------------------------------------------------

function DeepLLanguageCode(const ACulture: String; const ATarget: Boolean): String;
var
  c: String;
begin
  c := LowerCase(Trim(ACulture));
  Result := '';
  if (c = '') or (c = 'auto') then Exit;
  // the source has no variants, the target needs one for these
  if c.StartsWith('zh') then
  begin
    if not ATarget then
      Result := 'ZH'
    else if c = 'zh-tw' then
      Result := 'ZH-HANT'
    else
      Result := 'ZH-HANS';
  end
  else if c = 'en' then
  begin
    if ATarget then Result := 'EN-US' else Result := 'EN';
  end
  else if c = 'pt' then
  begin
    if ATarget then Result := 'PT-BR' else Result := 'PT';
  end
  else if (c = 'no') or (c = 'nb') then
    Result := 'NB'
  else if c = 'iw' then
    Result := 'HE'
  else
    Result := UpperCase(c);
end;

// -----------------------------------------------------------------------------

function XMLEscape(const S: String): String;
begin
  Result := StringReplace(S, '&', '&amp;', [rfReplaceAll]);
  Result := StringReplace(Result, '<', '&lt;', [rfReplaceAll]);
  Result := StringReplace(Result, '>', '&gt;', [rfReplaceAll]);
end;

// -----------------------------------------------------------------------------

function XMLUnescape(const S: String): String;
begin
  Result := StringReplace(S, '&lt;', '<', [rfReplaceAll]);
  Result := StringReplace(Result, '&gt;', '>', [rfReplaceAll]);
  Result := StringReplace(Result, '&quot;', '"', [rfReplaceAll]);
  Result := StringReplace(Result, '&apos;', '''', [rfReplaceAll]);
  Result := StringReplace(Result, '&#39;', '''', [rfReplaceAll]);
  Result := StringReplace(Result, '&amp;', '&', [rfReplaceAll]);
end;

// -----------------------------------------------------------------------------

function DeepLTextToXML(const AText: String; var ATags: TStringArray): String;
type
  TPart = record
    Text  : String;
    IsTag : Boolean;
    Pair  : Char;    // b, i, u or s: a tag that opens or closes; #0 other
    Open  : Boolean;
  end;
var
  Parts: array of TPart;
  R: TRegExpr;
  s, t: String;
  p, i, n: Integer;
  Stack: String;
  Paired: Boolean;

  procedure AddPart(const AStr: String; const ATag: Boolean);
  begin
    if AStr = '' then Exit;
    SetLength(Parts, Length(Parts)+1);
    with Parts[High(Parts)] do
    begin
      Text := AStr;
      IsTag := ATag;
      Pair := #0;
      Open := False;
      if ATag and (Length(AStr) = 5) and (AStr[3] in ['b','i','u','s']) and (AStr[4] in ['0','1']) then
      begin
        Pair := AStr[3];
        Open := AStr[4] = '1';
      end;
    end;
  end;

begin
  s := NormalizeLineBreaks(AText);
  SetLength(Parts, 0);
  R := TRegExpr.Create('\{\\[^{}]*\}');
  try
    p := 1;
    if R.Exec(s) then
      repeat
        AddPart(Copy(s, p, R.MatchPos[0] - p), False);
        AddPart(R.Match[0], True);
        p := R.MatchPos[0] + R.MatchLen[0];
      until not R.ExecNext;
    AddPart(Copy(s, p, MaxInt), False);
  finally
    R.Free;
  end;

  // <b> <i> <u> <s> only when they open and close well nested, the xml must
  // be valid; if not, all of them are kept as the other tags
  Stack := '';
  Paired := True;
  for i := 0 to High(Parts) do
    if Parts[i].Pair <> #0 then
    begin
      if Parts[i].Open then
        Stack := Stack + Parts[i].Pair
      else if (Stack <> '') and (Stack[Length(Stack)] = Parts[i].Pair) then
        SetLength(Stack, Length(Stack)-1)
      else
      begin
        Paired := False;
        Break;
      end;
    end;
  if Stack <> '' then Paired := False;

  Result := '';
  for i := 0 to High(Parts) do
    with Parts[i] do
      if not IsTag then
      begin
        t := XMLEscape(Text);
        Result := Result + StringReplace(t, #10, '<br/>', [rfReplaceAll]);
      end
      else if Paired and (Pair <> #0) then
      begin
        if Open then
          Result := Result + '<' + Pair + '>'
        else
          Result := Result + '</' + Pair + '>';
      end
      else
      begin
        n := Length(ATags);
        SetLength(ATags, n+1);
        ATags[n] := Text;
        Result := Result + '<x n="' + IntToStr(n) + '"/>';
      end;
end;

// -----------------------------------------------------------------------------

function DeepLXMLToText(const AXML: String; const ATags: TStringArray): String;
var
  R: TRegExpr;
  s, Lines: String;
  p, n: Integer;
  L: TStringArray;
  i: Integer;
begin
  s := NormalizeLineBreaks(AXML);
  s := ReplaceRegExpr('<br\s*/?>', s, #10, False);
  s := ReplaceRegExpr('</br\s*>', s, '', False);
  s := ReplaceRegExpr('<([bius])>', s, '{\\${1}1}', True);
  s := ReplaceRegExpr('</([bius])>', s, '{\\${1}0}', True);

  // the other tags, back as they were
  R := TRegExpr.Create('<x\s+n="(\d+)"\s*/?>(\s*</x>)?');
  try
    Lines := '';
    p := 1;
    if R.Exec(s) then
      repeat
        Lines := Lines + Copy(s, p, R.MatchPos[0] - p);
        n := StrToIntDef(R.Match[1], -1);
        if (n >= 0) and (n <= High(ATags)) then
          Lines := Lines + ATags[n];
        p := R.MatchPos[0] + R.MatchLen[0];
      until not R.ExecNext;
    s := Lines + Copy(s, p, MaxInt);
  finally
    R.Free;
  end;
  // anything else DeepL could add
  s := ReplaceRegExpr('</?[A-Za-z][^<>]*>', s, '', False);
  s := XMLUnescape(s);

  // the spaces DeepL leaves around the line breaks
  L := s.Split([#10]);
  Result := '';
  for i := 0 to High(L) do
    if Trim(L[i]) <> '' then
    begin
      if Result <> '' then Result := Result + LineEnding;
      Result := Result + Trim(L[i]);
    end;
end;

// -----------------------------------------------------------------------------

function DeepLBuildRequest(const ASettings: TAITranslateSettings; const ATexts: TStringArray; out ATags: TStringArray): String;
var
  Root: TJSONObject;
  Texts, NonSplitting: TJSONArray;
  i: Integer;
  Src, Context: String;
begin
  SetLength(ATags, 0);
  Root := TJSONObject.Create;
  try
    Texts := TJSONArray.Create;
    Context := '';
    for i := 0 to High(ATexts) do
    begin
      Texts.Add(DeepLTextToXML(ATexts[i], ATags));
      // the subtitles around, so each one is translated in its scene
      // (DeepL doesn't translate nor bill the context)
      Context := Context + StringReplace(NormalizeLineBreaks(ATexts[i]), #10, ' ', [rfReplaceAll]) + LineEnding;
    end;
    Root.Add('text', Texts);
    Src := DeepLLanguageCode(ASettings.SourceCode, False);
    if Src <> '' then Root.Add('source_lang', Src);
    Root.Add('target_lang', DeepLLanguageCode(ASettings.TargetCode, True));
    Root.Add('tag_handling', 'xml');
    // a sentence goes on after a line break or a tag
    NonSplitting := TJSONArray.Create(['br', 'x', 'b', 'i', 'u', 's']);
    Root.Add('non_splitting_tags', NonSplitting);
    Root.Add('split_sentences', 'nonewlines');
    Root.Add('preserve_formatting', True);
    Root.Add('context', ReplaceRegExpr('\{\\[^{}]*\}', Context, '', False));
    Result := Root.AsJSON;
  finally
    Root.Free;
  end;
end;

// -----------------------------------------------------------------------------

function DeepLParseResponse(const AResponse: String; const ACount: Integer; const ATags: TStringArray; out AResults: TStringArray; out AError: String): Boolean;
var
  Data, Items, Item: TJSONData;
  i, Got: Integer;
  s: String;
begin
  Result := False;
  AError := '';
  SetLength(AResults, ACount);
  for i := 0 to ACount-1 do AResults[i] := '';

  Data := NIL;
  try
    try
      Data := GetJSON(AResponse);
      if Data.JSONType <> jtObject then
      begin
        AError := 'The answer of DeepL has no translations';
        Exit;
      end;
      Items := TJSONObject(Data).Find('translations');
      if (Items = NIL) or (Items.JSONType <> jtArray) then
      begin
        // an error: {"message": "..."}
        AError := TJSONObject(Data).Get('message', '');
        if AError = '' then AError := 'The answer of DeepL has no translations';
        Exit;
      end;

      // in the same order as the texts sent
      Got := 0;
      for i := 0 to Min(Items.Count, ACount)-1 do
      begin
        Item := Items.Items[i];
        if (Item.JSONType = jtObject) and (TJSONObject(Item).Find('text') <> NIL) then
        begin
          s := DeepLXMLToText(TJSONObject(Item).Get('text', ''), ATags);
          if s <> '' then Inc(Got);
          AResults[i] := s;
        end;
      end;
      Result := Got > 0;
      if not Result then AError := 'The answer of DeepL has no translations';
    except
      on E: Exception do
      begin
        // not json: a proxy, a page of error...
        if AError = '' then AError := E.Message;
        Result := False;
      end;
    end;
  finally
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
    FReview    : Boolean; // AIBuildReviewRequest instead of AIBuildRequest
    FDeepL     : Boolean; // a request to DeepL, not to a model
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

// what the codes of DeepL mean, said in its own words when it gave a message
function DeepLStatusError(const AStatus: Integer; const AMessage: String): String;
begin
  case AStatus of
    403: Result := 'The DeepL API key is not valid';
    456: Result := 'The DeepL character quota of this key is used up';
    429: Result := 'Too many requests to DeepL, try again in a moment';
  else
    Result := '';
  end;
  if AMessage <> '' then
  begin
    if Result = '' then
      Result := AMessage
    else
      Result := Result + ' (' + AMessage + ')';
  end;
  if Result = '' then Result := Format('HTTP %d', [AStatus]);
end;

// -----------------------------------------------------------------------------

procedure TAITranslateThread.Execute;
var
  Client: TFPHTTPClient;
  Body: TStringStream;
  Answer, AURL, AErr: String;
  AResults, Tags: TStringArray;
begin
  AErr := '';
  SetLength(AResults, 0);
  try
    if FImpl.FDeepL then
      AURL := DeepLURL(FImpl.FSettings.APIKey)
    else
    begin
      AURL := Trim(FImpl.FSettings.URL);
      while (AURL <> '') and (AURL[Length(AURL)] = '/') do
        SetLength(AURL, Length(AURL)-1);
      // the base url of the API, or the whole one
      if not AURL.EndsWith('/chat/completions') then
        AURL := AURL + '/chat/completions';
    end;

    Client := TFPHTTPClient.Create(NIL);
    if FImpl.FDeepL then
      Body := TStringStream.Create(DeepLBuildRequest(FImpl.FSettings, FImpl.FTexts, Tags))
    else if FImpl.FReview then
      Body := TStringStream.Create(AIBuildReviewRequest(FImpl.FSettings, FImpl.FTexts))
    else
      Body := TStringStream.Create(AIBuildRequest(FImpl.FSettings, FImpl.FTexts));
    try
      Client.ConnectTimeout := HTTPConnectTimeout;
      Client.IOTimeout := HTTPIOTimeout;
      Client.AllowRedirect := True;
      Client.AddHeader('Content-Type', 'application/json');
      Client.AddHeader('Accept', 'application/json');
      if FImpl.FDeepL then
        Client.AddHeader('Authorization', 'DeepL-Auth-Key ' + Trim(FImpl.FSettings.APIKey))
      else if Trim(FImpl.FSettings.APIKey) <> '' then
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
      if FImpl.FDeepL and (Answer <> '') then
      begin
        if not DeepLParseResponse(Answer, Length(FImpl.FTexts), Tags, AResults, AErr) then
          AErr := DeepLStatusError(Client.ResponseStatusCode, AErr);
      end
      else if FImpl.FDeepL and (AErr = '') then
        AErr := DeepLStatusError(Client.ResponseStatusCode, '')
      else if Answer <> '' then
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

function StartJob(const ASettings: TAITranslateSettings; const ATexts: TStringArray; const AReview: Boolean; const ADeepL: Boolean = False): IAITranslateJob;
var
  Job: TAITranslateJobImpl;
begin
  Job := TAITranslateJobImpl.Create;
  Job.FSettings := ASettings;
  Job.FTexts := Copy(ATexts);
  Job.FDone := False;
  Job.FReview := AReview;
  Job.FDeepL := ADeepL;
  Result := Job;
  TAITranslateThread.Create(Job).Start;
end;

// -----------------------------------------------------------------------------

function AITranslateStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;
begin
  Result := StartJob(ASettings, ATexts, False);
end;

// -----------------------------------------------------------------------------

function AIReviewStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;
begin
  Result := StartJob(ASettings, ATexts, True);
end;

// -----------------------------------------------------------------------------

function DeepLTranslateStart(const ASettings: TAITranslateSettings; const ATexts: TStringArray): IAITranslateJob;
begin
  Result := StartJob(ASettings, ATexts, False, True);
end;

end.
