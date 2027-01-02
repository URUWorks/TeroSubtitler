{*
 *  URUWorks Subtitle API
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
 *  Copyright (C) 2001-2027 URUWorks, uruworks@gmail.com.
 *}

unit TTMLProfiles;

// -----------------------------------------------------------------------------
// What EBU-TT-D and IMSC 1.1 (Text Profile) share: both are TTML profiles for
// distribution. They are read the same way (styles by reference in <head>,
// regions, spans, <br/>) and written with the same body; the header changes.
//
// EBU-TT-D (EBU Tech 3380): the text goes only in <span>, the styles only in
//   <style> elements of the head (a span points to them with style="..."),
//   times in hh:mm:ss.fff of the media and ebuttm:conformsToStandard.
// IMSC 1.1 Text Profile (W3C): ttp:contentProfiles with the profile
//   designator; the same body is valid there too.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, UWSubtitleAPI;

type

  TTTMLProfile = (tpEBUTTD, tpIMSC11);

function TTMLProfileIsMine(const SubtitleFile: TUWStringList; const Row: Integer; const AProfile: TTTMLProfile): Boolean;
function TTMLProfileLoad(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
procedure TTMLProfileSave(const AList: TUWStringList; const FPS: Double; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem, ToItem: Integer; const AProfile: TTTMLProfile);

// -----------------------------------------------------------------------------

implementation

uses
  laz2_DOM, UWSubtitleAPI.Utils, UWSubtitleAPI.Tags, UWSystem.SysUtils, UWSystem.StrUtils,
  UWSystem.TimeUtils;

type

  { TTTMLState }

  // the formatting that Tero has as tags, as it applies to a node
  TTTMLState = record
    Bold, Italic, Underline, Strike : Boolean;
    Color : String; // BGR of the TS tag, '' = not set
  end;

const
  EBUTTDStandard = 'urn:ebu:tt:distribution:2018-04';
  IMSC11Profile  = 'http://www.w3.org/ns/ttml/profile/imsc1.1/text';

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function LocalName(const ANode: TDOMNode): String;
var
  p: Integer;
begin
  Result := LowerCase(ANode.NodeName);
  p := Pos(':', Result);
  if p > 0 then Delete(Result, 1, p);
end;

// -----------------------------------------------------------------------------

function XMLEscape(const S: String): String;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to Length(S) do
    case S[i] of
      '&': Result := Result + '&amp;';
      '<': Result := Result + '&lt;';
      '>': Result := Result + '&gt;';
      '"': Result := Result + '&quot;';
      #13: ;
    else
      Result := Result + S[i];
    end;
end;

// -----------------------------------------------------------------------------

// xml:space="default": the spaces, tabs and line breaks of the XML formatting
// are one space (the line breaks of the subtitle are <br/>)
function CollapseSpaces(const S: String): String;
var
  i: Integer;
  Prev: Boolean;
begin
  Result := '';
  Prev := False;
  for i := 1 to Length(S) do
    if S[i] in [' ', #9, #10, #13] then
    begin
      if not Prev then Result := Result + ' ';
      Prev := True;
    end
    else
    begin
      Result := Result + S[i];
      Prev := False;
    end;
end;

// -----------------------------------------------------------------------------

// Each line without the spaces of its ends (they are left by the collapsed
// XML formatting next to the <br/> or the edges of the <p>)
function TrimLines(const S: String): String;
var
  L: TStringList;
  i: Integer;
begin
  L := TStringList.Create;
  try
    L.Text := S;
    Result := '';
    for i := 0 to L.Count-1 do
    begin
      if i > 0 then Result := Result + LineEnding;
      Result := Result + Trim(L[i]);
    end;
  finally
    L.Free;
  end;
end;

// -----------------------------------------------------------------------------

function HasToken(const AList, AToken: String): Boolean;
var
  s: String;
begin
  Result := False;
  for s in LowerCase(AList).Split([' ', #9]) do
    if s = LowerCase(AToken) then Exit(True);
end;

// -----------------------------------------------------------------------------

// Applies the tts:* attributes of ANode to AState (a <style>, <region>, <p>
// or <span>). Only the ones Tero can keep: weight, style, decoration and color.
procedure ApplyAttributes(const ANode: TDOMNode; var AState: TTTMLState);
var
  i: Integer;
  N, V, C: String;
begin
  if not Assigned(ANode.Attributes) then Exit;
  for i := 0 to ANode.Attributes.Length-1 do
  begin
    N := LowerCase(ANode.Attributes[i].NodeName);
    V := Trim(ANode.Attributes[i].NodeValue);
    if N = 'tts:fontweight' then
      AState.Bold := SameText(V, 'bold')
    else if N = 'tts:fontstyle' then
      AState.Italic := SameText(V, 'italic') or SameText(V, 'oblique')
    else if N = 'tts:textdecoration' then
    begin
      // tokens: underline/noUnderline, lineThrough/noLineThrough, none
      if HasToken(V, 'none') then
      begin
        AState.Underline := False;
        AState.Strike := False;
      end;
      if HasToken(V, 'underline') then AState.Underline := True;
      if HasToken(V, 'nounderline') then AState.Underline := False;
      if HasToken(V, 'linethrough') or HasToken(V, 'line-through') then AState.Strike := True;
      if HasToken(V, 'nolinethrough') then AState.Strike := False;
    end
    else if N = 'tts:color' then
    begin
      C := TTMLColorToBGR(V);
      if C <> '' then AState.Color := C;
    end;
  end;
end;

// -----------------------------------------------------------------------------

{ Reading }

// -----------------------------------------------------------------------------

type

  { TTTMLReader }

  TTTMLReader = class
  private
    FStyles  : TStringList; // xml:id -> TDOMNode of the <style>
    FRegions : TStringList; // xml:id -> TDOMNode of the <region>
    procedure Collect(const ANode: TDOMNode);
    procedure ApplyStyleRefs(const ARefs: String; var AState: TTTMLState; const ADepth: Integer = 0);
    procedure ApplyNode(const ANode: TDOMNode; var AState: TTTMLState);
    function OpenTags(const AFrom, ATo: TTTMLState): String;
    function CloseTags(const AFrom, ATo: TTTMLState): String;
    function Extract(const ANode: TDOMNode; const AState: TTTMLState): String;
    function RegionAttr(const ARegion: TDOMNode; const AName: String): String;
  public
    constructor Create(const ARoot: TDOMNode);
    destructor Destroy; override;
    function Region(const AID: String): TDOMNode;
    function ParagraphText(const AParagraph: TDOMNode; const AParents: array of TDOMNode): String;
    procedure ParagraphAlign(const AParagraph: TDOMNode; const AParents: array of TDOMNode; out AHAlign: TSubtitleHAlign; out AVAlign: TSubtitleVAlign);
  end;

// -----------------------------------------------------------------------------

constructor TTTMLReader.Create(const ARoot: TDOMNode);
begin
  FStyles := TStringList.Create;
  FStyles.CaseSensitive := True;
  FRegions := TStringList.Create;
  FRegions.CaseSensitive := True;
  Collect(ARoot);
end;

// -----------------------------------------------------------------------------

destructor TTTMLReader.Destroy;
begin
  FStyles.Free;
  FRegions.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TTTMLReader.Collect(const ANode: TDOMNode);
var
  Child: TDOMNode;
  LN, ID: String;
begin
  Child := ANode.FirstChild;
  while Assigned(Child) do
  begin
    if Child.NodeType = ELEMENT_NODE then
    begin
      LN := LocalName(Child);
      if LN = 'body' then
        // the styles and regions are in the head
      else
      begin
        ID := XMLGetAttrValue(Child, 'xml:id');
        if (LN = 'style') and (ID <> '') then
          FStyles.AddObject(ID, Child)
        else if (LN = 'region') and (ID <> '') then
          FRegions.AddObject(ID, Child);
        Collect(Child);
      end;
    end;
    Child := Child.NextSibling;
  end;
end;

// -----------------------------------------------------------------------------

procedure TTTMLReader.ApplyStyleRefs(const ARefs: String; var AState: TTTMLState; const ADepth: Integer = 0);
var
  s: String;
  i: Integer;
  N: TDOMNode;
begin
  if ADepth > 8 then Exit; // a style that points to itself
  for s in ARefs.Split([' ', #9]) do
  begin
    if s = '' then Continue;
    i := FStyles.IndexOf(s);
    if i < 0 then Continue;
    N := TDOMNode(FStyles.Objects[i]);
    // a <style> can point to other styles, and its own attributes win
    ApplyStyleRefs(XMLGetAttrValue(N, 'style'), AState, ADepth + 1);
    ApplyAttributes(N, AState);
  end;
end;

// -----------------------------------------------------------------------------

procedure TTTMLReader.ApplyNode(const ANode: TDOMNode; var AState: TTTMLState);
begin
  // referential styles first, the attributes of the element win (TTML 8.4.4)
  ApplyStyleRefs(XMLGetAttrValue(ANode, 'style'), AState);
  ApplyAttributes(ANode, AState);
end;

// -----------------------------------------------------------------------------

function TTTMLReader.Region(const AID: String): TDOMNode;
var
  i: Integer;
begin
  Result := NIL;
  if AID = '' then Exit;
  i := FRegions.IndexOf(AID);
  if i >= 0 then Result := TDOMNode(FRegions.Objects[i]);
end;

// -----------------------------------------------------------------------------

// an attribute of the region, on it or in one of its styles (the styles of a
// region also apply to its content, but only displayAlign, origin and
// textAlign are read from it)
function TTTMLReader.RegionAttr(const ARegion: TDOMNode; const AName: String): String;
var
  s: String;
  i: Integer;
  N: TDOMNode;
begin
  Result := '';
  if not Assigned(ARegion) then Exit;
  Result := XMLGetAttrValue(ARegion, AName);
  if Result <> '' then Exit;
  // <region><style tts:displayAlign="after"/></region> (inline styles)
  N := ARegion.FirstChild;
  while Assigned(N) do
  begin
    if (N.NodeType = ELEMENT_NODE) and (LocalName(N) = 'style') then
    begin
      Result := XMLGetAttrValue(N, AName);
      if Result <> '' then Exit;
    end;
    N := N.NextSibling;
  end;
  for s in XMLGetAttrValue(ARegion, 'style').Split([' ']) do
  begin
    i := FStyles.IndexOf(s);
    if i < 0 then Continue;
    N := TDOMNode(FStyles.Objects[i]);
    Result := XMLGetAttrValue(N, AName);
    if Result <> '' then Exit;
  end;
end;

// -----------------------------------------------------------------------------

function TTTMLReader.OpenTags(const AFrom, ATo: TTTMLState): String;
begin
  Result := '';
  if ATo.Bold and not AFrom.Bold then Result := Result + '{\b1}';
  if ATo.Italic and not AFrom.Italic then Result := Result + '{\i1}';
  if ATo.Underline and not AFrom.Underline then Result := Result + '{\u1}';
  if ATo.Strike and not AFrom.Strike then Result := Result + '{\s1}';
  if (ATo.Color <> AFrom.Color) and (ATo.Color <> '') and (ATo.Color <> 'FFFFFF') then
    Result := Result + '{\c&' + ATo.Color + '&}';
end;

// -----------------------------------------------------------------------------

function TTTMLReader.CloseTags(const AFrom, ATo: TTTMLState): String;
begin
  Result := '';
  if (ATo.Color <> AFrom.Color) and (ATo.Color <> '') and (ATo.Color <> 'FFFFFF') then
    Result := Result + '{\c}';
  if ATo.Strike and not AFrom.Strike then Result := Result + '{\s0}';
  if ATo.Underline and not AFrom.Underline then Result := Result + '{\u0}';
  if ATo.Italic and not AFrom.Italic then Result := Result + '{\i0}';
  if ATo.Bold and not AFrom.Bold then Result := Result + '{\b0}';
end;

// -----------------------------------------------------------------------------

function TTTMLReader.Extract(const ANode: TDOMNode; const AState: TTTMLState): String;
var
  Child: TDOMNode;
  LN, Inner: String;
  St: TTTMLState;
begin
  Result := '';
  Child := ANode.FirstChild;
  while Assigned(Child) do
  begin
    if Child.NodeType = ELEMENT_NODE then
    begin
      LN := LocalName(Child);
      if LN = 'br' then
        Result := Result + #10
      else if (LN = 'metadata') or (LN = 'set') or (LN = 'animate') then
        // not text
      else
      begin
        St := AState;
        ApplyNode(Child, St);
        Inner := Extract(Child, St);
        if Inner <> '' then
          Result := Result + OpenTags(AState, St) + Inner + CloseTags(AState, St);
      end;
    end
    else if (Child.NodeType = TEXT_NODE) or (Child.NodeType = CDATA_SECTION_NODE) then
      Result := Result + CollapseSpaces(Child.NodeValue);
    Child := Child.NextSibling;
  end;
end;

// -----------------------------------------------------------------------------

function TTTMLReader.ParagraphText(const AParagraph: TDOMNode; const AParents: array of TDOMNode): String;
var
  Base, St: TTTMLState;
  i: Integer;
begin
  Base := Default(TTTMLState);
  // body and div styles are inherited by the <p>
  St := Base;
  for i := 0 to High(AParents) do ApplyNode(AParents[i], St);
  ApplyNode(AParagraph, St);
  Result := Extract(AParagraph, St);
  Result := TrimLines(ReplaceString(Result, #10, LineEnding));
  if Result <> '' then
    Result := OpenTags(Base, St) + Result + CloseTags(Base, St);
end;

// -----------------------------------------------------------------------------

procedure TTTMLReader.ParagraphAlign(const AParagraph: TDOMNode; const AParents: array of TDOMNode; out AHAlign: TSubtitleHAlign; out AVAlign: TSubtitleVAlign);
var
  R: TDOMNode;
  RegionID, V, TA: String;
  i: Integer;
  Y: Double;
  FS: TFormatSettings;

  // tts:textAlign of the node, in its attributes or in its styles
  function NodeTextAlign(const ANode: TDOMNode): String;
  var
    s: String;
    k: Integer;
  begin
    Result := XMLGetAttrValue(ANode, 'tts:textAlign');
    if Result <> '' then Exit;
    for s in XMLGetAttrValue(ANode, 'style').Split([' ']) do
    begin
      k := FStyles.IndexOf(s);
      if k < 0 then Continue;
      Result := XMLGetAttrValue(TDOMNode(FStyles.Objects[k]), 'tts:textAlign');
      if Result <> '' then Exit;
    end;
  end;

begin
  AHAlign := shaNone;
  AVAlign := svaBottom;

  // the region of the <p>, or the one it inherits from its div or body
  RegionID := XMLGetAttrValue(AParagraph, 'region');
  i := High(AParents);
  while (RegionID = '') and (i >= 0) do
  begin
    RegionID := XMLGetAttrValue(AParents[i], 'region');
    Dec(i);
  end;
  R := Region(RegionID);

  V := LowerCase(RegionAttr(R, 'tts:displayAlign'));
  if V = 'before' then
    AVAlign := svaTop
  else if V = 'center' then
    AVAlign := svaCenter
  else if (V = '') and Assigned(R) then
  begin
    // without displayAlign, by the position of the region (top if it starts
    // in the upper third), then by its name
    V := Trim(RegionAttr(R, 'tts:origin'));
    FS := DefaultFormatSettings;
    FS.DecimalSeparator := '.';
    Y := -1;
    if (Pos('%', V) > 0) and (Length(V.Split([' '])) = 2) then
      Y := StrToFloatDef(V.Split([' '])[1].Replace('%', ''), -1, FS);
    if (Y >= 0) and (Y < 33) then
      AVAlign := svaTop
    else if (Y < 0) and (Pos('top', LowerCase(RegionID)) > 0) then
      AVAlign := svaTop
    else if (Y < 0) and ((Pos('middle', LowerCase(RegionID)) > 0) or (Pos('center', LowerCase(RegionID)) > 0)) and
      (Pos('bottom', LowerCase(RegionID)) = 0) then
      AVAlign := svaCenter;
  end;

  // textAlign: <p>, then its parents, then the region
  TA := NodeTextAlign(AParagraph);
  i := High(AParents);
  while (TA = '') and (i >= 0) do
  begin
    TA := NodeTextAlign(AParents[i]);
    Dec(i);
  end;
  if TA = '' then TA := RegionAttr(R, 'tts:textAlign');
  TA := LowerCase(TA);
  if (TA = 'left') or (TA = 'start') then
    AHAlign := shaLeft
  else if (TA = 'right') or (TA = 'end') then
    AHAlign := shaRight;
end;

// -----------------------------------------------------------------------------

function FindElement(const ANode: TDOMNode; const ALocalName: String): TDOMNode;
var
  Child: TDOMNode;
begin
  Result := NIL;
  if not Assigned(ANode) then Exit;
  Child := ANode.FirstChild;
  while Assigned(Child) do
  begin
    if Child.NodeType = ELEMENT_NODE then
    begin
      if LocalName(Child) = ALocalName then Exit(Child);
      Result := FindElement(Child, ALocalName);
      if Assigned(Result) then Exit;
    end;
    Child := Child.NextSibling;
  end;
end;

// -----------------------------------------------------------------------------

function TTMLProfileIsMine(const SubtitleFile: TUWStringList; const Row: Integer; const AProfile: TTTMLProfile): Boolean;
var
  i: Integer;
  S: String;
begin
  Result := False;
  // iTunes Timed Text and Netflix have their own formats
  S := LowerCase(ExtractFileExt(SubtitleFile.FileName));
  if (S = '.itt') or (S = '.dfxp') then Exit;
  // the root element, '<tt ' or '<tt:tt ': its attributes can go on the next lines
  S := SubtitleFile[Row];
  if not ((Pos('<tt ', S) > 0) or (Pos('<tt:tt ', S) > 0) or (Trim(S) = '<tt') or (Trim(S) = '<tt:tt')) then Exit;

  for i := Row to SubtitleFile.Count-1 do
  begin
    if i > Row + 40 then Break;
    S := LowerCase(SubtitleFile[i]);
    case AProfile of
      tpEBUTTD : if Pos('urn:ebu:tt:distribution', S) > 0 then Exit(True);
      tpIMSC11 : if (Pos('/profile/imsc1', S) > 0) and (Pos('urn:ebu:tt:distribution', S) = 0) then Exit(True);
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TTMLProfileLoad(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  XmlDoc : TXMLDocument;
  Root, Body : TDOMNode;
  Reader : TTTMLReader;
  TickRate, Rate : Double;
  Parents : array of TDOMNode;
  Item : TUWSubtitleItem;

  procedure Walk(const ANode: TDOMNode);
  var
    Child: TDOMNode;
    LN: String;
    B, E: Integer;
  begin
    Child := ANode.FirstChild;
    while Assigned(Child) do
    begin
      if Child.NodeType = ELEMENT_NODE then
      begin
        LN := LocalName(Child);
        if LN = 'div' then
        begin
          SetLength(Parents, Length(Parents) + 1);
          Parents[High(Parents)] := Child;
          Walk(Child);
          SetLength(Parents, Length(Parents) - 1);
        end
        else if LN = 'p' then
        begin
          B := TTMLTimeToMS(XMLGetAttrValue(Child, 'begin'), Rate, TickRate);
          if XMLHasAttribute(Child, 'end') then
            E := TTMLTimeToMS(XMLGetAttrValue(Child, 'end'), Rate, TickRate)
          else if XMLHasAttribute(Child, 'dur') then
            E := B + TTMLTimeToMS(XMLGetAttrValue(Child, 'dur'), Rate, TickRate)
          else
            E := B;

          ClearSubtitleItem(Item);
          Item.InitialTime := B;
          Item.FinalTime   := E;
          Item.Text := Reader.ParagraphText(Child, Parents);
          Reader.ParagraphAlign(Child, Parents, Item.Align, Item.VAlign);
          if (Item.Text <> '') or (E > B) then
            Subtitles.Add(Item, NIL);
        end;
      end;
      Child := Child.NextSibling;
    end;
  end;

begin
  Result := False;
  XmlDoc := NIL;
  StringsToXML(XmlDoc, SubtitleFile);
  if not Assigned(XmlDoc) then Exit;
  try
    Root := XmlDoc.DocumentElement;
    if not Assigned(Root) then Exit;

    Subtitles.FrameRate := FPS;
    Rate := FPS;
    TickRate := 10000000;
    if XMLHasAttribute(Root, 'ttp:tickRate') then
      TickRate := StrToFloatDef(XMLGetAttrValue(Root, 'ttp:tickRate'), TickRate);
    if XMLHasAttribute(Root, 'ttp:frameRate') then
    begin
      Rate := StrToFloatDef(XMLGetAttrValue(Root, 'ttp:frameRate'), FPS);
      if XMLHasAttribute(Root, 'ttp:frameRateMultiplier') then
        Rate := XMLGetCorrectFPS(Rate, XMLGetAttrValue(Root, 'ttp:frameRateMultiplier'));
      Subtitles.FrameRate := Rate;
      Subtitles.FileFrameRate := Rate;
    end;
    if Trim(XMLGetAttrValue(Root, 'xml:lang')) <> '' then
      Subtitles.FormatProperties^.TimedText.Language := Trim(XMLGetAttrValue(Root, 'xml:lang'));

    Body := FindElement(Root, 'body');
    if not Assigned(Body) then Exit;

    Reader := TTTMLReader.Create(Root);
    try
      SetLength(Parents, 1);
      Parents[0] := Body;
      Walk(Body);
    finally
      Reader.Free;
    end;
  finally
    XmlDoc.Free;
    Result := Subtitles.Count > 0;
  end;
end;

// -----------------------------------------------------------------------------

{ Writing }

// -----------------------------------------------------------------------------

function StateKey(const S: TTTMLState): String;
begin
  Result := Format('%d%d%d%d%s', [Ord(S.Bold), Ord(S.Italic), Ord(S.Underline), Ord(S.Strike), S.Color]);
end;

// -----------------------------------------------------------------------------

function StateIsPlain(const S: TTTMLState): Boolean;
begin
  Result := not (S.Bold or S.Italic or S.Underline or S.Strike) and (S.Color = '');
end;

// -----------------------------------------------------------------------------

function StateToAttributes(const S: TTTMLState): String;
var
  D: String;
begin
  Result := '';
  if S.Bold then Result := Result + ' tts:fontWeight="bold"';
  if S.Italic then Result := Result + ' tts:fontStyle="italic"';
  D := '';
  if S.Underline then D := 'underline';
  if S.Strike then
  begin
    if D <> '' then D := D + ' ';
    D := D + 'lineThrough';
  end;
  if D <> '' then Result := Result + ' tts:textDecoration="' + D + '"';
  // BGR of the TS tag -> #RRGGBB
  if Length(S.Color) = 6 then
    Result := Result + ' tts:color="#' + UpperCase(Copy(S.Color, 5, 2) + Copy(S.Color, 3, 2) + Copy(S.Color, 1, 2)) + '"';
end;

// -----------------------------------------------------------------------------

// The text of one entry as <span> and <br/>. The formatting goes in styles of
// the head (EBU-TT-D doesn't allow it in the span), one style for each
// combination used, in AStyles ('key=id').
function TextToSpans(const AText: String; const AStyles: TStringList): String;
var
  Txt, Tag, Run, ID: String;
  St: TTTMLState;
  i, j: Integer;
  ColorStack: TStringList;

  procedure Flush;
  begin
    if Run = '' then Exit;
    if StateIsPlain(St) then
      Result := Result + '<span>' + XMLEscape(Run) + '</span>'
    else
    begin
      i := AStyles.IndexOfName(StateKey(St));
      if i < 0 then
      begin
        ID := 'c' + IntToStr(AStyles.Count + 1);
        AStyles.Add(StateKey(St) + '=' + ID);
      end
      else
        ID := AStyles.ValueFromIndex[i];
      Result := Result + '<span style="' + ID + '">' + XMLEscape(Run) + '</span>';
    end;
    Run := '';
  end;

var
  k: Integer;
begin
  Result := '';
  Run := '';
  St := Default(TTTMLState);
  // the tags Tero has, each in its own block; the others are removed
  Txt := ReplaceString(SplitTSTags(AText, True), #13, '');
  ColorStack := TStringList.Create;
  try
    k := 1;
    while k <= Length(Txt) do
    begin
      if (Txt[k] = '{') and (k < Length(Txt)) and (Txt[k+1] = '\') then
      begin
        j := Pos('}', Txt, k);
        if j > 0 then
        begin
          Tag := Copy(Txt, k + 1, j - k - 1);
          Flush;
          if Tag = '\b1' then St.Bold := True
          else if Tag = '\b0' then St.Bold := False
          else if Tag = '\i1' then St.Italic := True
          else if Tag = '\i0' then St.Italic := False
          else if Tag = '\u1' then St.Underline := True
          else if Tag = '\u0' then St.Underline := False
          else if Tag = '\s1' then St.Strike := True
          else if Tag = '\s0' then St.Strike := False
          else if Tag = '\c' then
          begin
            if ColorStack.Count > 0 then
            begin
              St.Color := ColorStack[ColorStack.Count-1];
              ColorStack.Delete(ColorStack.Count-1);
            end
            else
              St.Color := '';
          end
          else if (Length(Tag) = 10) and (Copy(Tag, 1, 3) = '\c&') then
          begin
            ColorStack.Add(St.Color);
            St.Color := UpperCase(Copy(Tag, 4, 6));
          end;
          k := j + 1;
          Continue;
        end;
      end;

      if Txt[k] = #10 then
      begin
        Flush;
        Result := Result + '<br/>';
      end
      else
        Run := Run + Txt[k];
      Inc(k);
    end;
    Flush;
  finally
    ColorStack.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TTMLProfileSave(const AList: TUWStringList; const FPS: Double; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem, ToItem: Integer; const AProfile: TTTMLProfile);
var
  Body, SpanStyles, Regions: TStringList;
  i: Integer;
  Txt, RegionID, PStyle, Header, Rate: String;
  St: TTTMLState;

  function TimeStr(const MS: Integer): String;
  begin
    // hh:mm:ss.fff of the media (EBU-TT-D doesn't allow frames)
    Result := TimeToString(MS, 'hh:mm:ss.zzz');
  end;

begin
  AList.Clear;
  Body := TStringList.Create;
  SpanStyles := TStringList.Create;
  Regions := TStringList.Create;
  try
    for i := FromItem to ToItem do
    begin
      Txt := iff(SubtitleMode = smText, Subtitles.Text[i], Subtitles.Translation[i]);

      case Subtitles[i].VAlign of
        svaTop    : RegionID := 'top';
        svaCenter : RegionID := 'center';
      else
        RegionID := 'bottom';
      end;
      if Regions.IndexOf(RegionID) < 0 then Regions.Add(RegionID);

      case Subtitles[i].Align of
        shaLeft  : PStyle := 'pLeft';
        shaRight : PStyle := 'pRight';
      else
        PStyle := 'pCenter';
      end;

      Body.Add(Format('      <p xml:id="sub%d" begin="%s" end="%s" region="%s" style="%s">%s</p>',
        [i - FromItem + 1, TimeStr(Subtitles.InitialTime[i]), TimeStr(Subtitles.FinalTime[i]),
         RegionID, PStyle, TextToSpans(Txt, SpanStyles)]));
    end;

    if IsInteger(FPS) then
      Rate := ' ttp:frameRate="' + Trunc(FPS).ToString + '"'
    else if Abs(FPS - Round(FPS) * 1000 / 1001) < 0.01 then
      Rate := ' ttp:frameRate="' + Round(FPS).ToString + '" ttp:frameRateMultiplier="1000 1001"'
    else
      Rate := '';

    AList.Add('<?xml version="1.0" encoding="UTF-8"?>');
    Header := '<tt xmlns="http://www.w3.org/ns/ttml" xmlns:ttp="http://www.w3.org/ns/ttml#parameter"' +
      ' xmlns:tts="http://www.w3.org/ns/ttml#styling" xmlns:ttm="http://www.w3.org/ns/ttml#metadata"';
    if AProfile = tpEBUTTD then
      Header := Header + ' xmlns:ebuttm="urn:ebu:tt:metadata" xmlns:ebutts="urn:ebu:tt:style"' +
        ' ttp:timeBase="media" ttp:cellResolution="50 30"'
    else
      Header := Header + ' ttp:contentProfiles="' + IMSC11Profile + '" ttp:timeBase="media"' + Rate;
    Header := Header + ' xml:lang="' + XMLEscape(TimedTextLanguage(Subtitles)) + '">';
    AList.Add(Header);

    AList.Add('  <head>');
    if AProfile = tpEBUTTD then
    begin
      AList.Add('    <metadata>');
      AList.Add('      <ebuttm:documentMetadata>');
      AList.Add('        <ebuttm:conformsToStandard>' + EBUTTDStandard + '</ebuttm:conformsToStandard>');
      AList.Add('      </ebuttm:documentMetadata>');
      AList.Add('    </metadata>');
    end;
    AList.Add('    <styling>');
    AList.Add('      <style xml:id="base" tts:fontFamily="proportionalSansSerif" tts:fontSize="100%" tts:lineHeight="normal" tts:color="#FFFFFF"/>');
    AList.Add('      <style xml:id="pCenter" tts:textAlign="center"/>');
    AList.Add('      <style xml:id="pLeft" tts:textAlign="left"/>');
    AList.Add('      <style xml:id="pRight" tts:textAlign="right"/>');
    for i := 0 to SpanStyles.Count-1 do
    begin
      // the key is the state: bold, italic, underline, strike (0/1) and color
      Txt := SpanStyles.Names[i];
      St := Default(TTTMLState);
      St.Bold      := Txt[1] = '1';
      St.Italic    := Txt[2] = '1';
      St.Underline := Txt[3] = '1';
      St.Strike    := Txt[4] = '1';
      St.Color     := Copy(Txt, 5, 6);
      AList.Add('      <style xml:id="' + SpanStyles.ValueFromIndex[i] + '"' + StateToAttributes(St) + '/>');
    end;
    AList.Add('    </styling>');

    // the regions used, 80% wide and with the text against the edge
    AList.Add('    <layout>');
    if Regions.Count = 0 then Regions.Add('bottom');
    for i := 0 to Regions.Count-1 do
      if Regions[i] = 'top' then
        AList.Add('      <region xml:id="top" tts:origin="10% 10%" tts:extent="80% 80%" tts:displayAlign="before"/>')
      else if Regions[i] = 'center' then
        AList.Add('      <region xml:id="center" tts:origin="10% 10%" tts:extent="80% 80%" tts:displayAlign="center"/>')
      else
        AList.Add('      <region xml:id="bottom" tts:origin="10% 10%" tts:extent="80% 80%" tts:displayAlign="after"/>');
    AList.Add('    </layout>');
    AList.Add('  </head>');

    AList.Add('  <body style="base">');
    AList.Add('    <div>');
    for i := 0 to Body.Count-1 do AList.Add(Body[i]);
    AList.Add('    </div>');
    AList.Add('  </body>');
    AList.Add('</tt>');
  finally
    Body.Free;
    SpanStyles.Free;
    Regions.Free;
  end;
end;

// -----------------------------------------------------------------------------

end.
