{*
 *  URUWorks Edit Decision Lists (EDL)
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

unit UWSubtitleAPI.EDL;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, StrUtils, FGL;

type

  { THeader }

  TFCM = (fcmNONDROPFRAME, fcmDROPFRAME);

  PHeader = ^THeader;
  THeader = record
    Title : String; // project title
    FCM   : TFCM;   // NON-DROP FRAME
  end;

  { TItem }

  TTypeOfTrack = (totAAV, totAA, totV);
  TTypeOfCut   = (tocC);

  PItem = ^TItem;
  TItem = record
    Index       : Cardinal;     // line event number
    ReelName    : String;       // reel name 7 digit abbreviation
    TypeOfTrack : TTypeOfTrack; // AA/V, AA, V
    TrackName   : String;       // track as written in the edl (V, A, A2, AA/V, B...)
    TypeOfCut   : TTypeOfCut;   // C
    ClipIn,                     // clip in
    ClipOut,                    // clip out
    TapeIn,                     // tape/timeline in
    TapeOut     : Cardinal;     // tape/timeline out
    ClipName,                   // clip name
    Comment     : String;       // comments
  end;

  TEDLList = specialize TFPGList<PItem>;

  { TEDL }

  TEDL = class
  private
    FFileName  : String;
    FHeader    : THeader;
    FList      : TEDLList;
    FChanged   : Boolean;
    FFPS       : Single;
    FID        : Integer;
    FFSettings : TFormatSettings;
    FMediaDuration : Cardinal; // ms, duration of the video (for the XML)
    FVideoWidth,
    FVideoHeight   : Integer;  // frame size of the video (for the XML)
  public
    constructor Create(const AFileName: String; const ATitle: String; const AFPS: Single; const AFormatSettings: TFormatSettings; const AFCM: TFCM = fcmNONDROPFRAME);
    destructor Destroy; override;
    procedure Clear;
    procedure Close;
    function Ready: Boolean;
    function IsSMPTE: Boolean;
    procedure LoadFromFile(const AFileName: String);
    function SaveToFile(const AFileName: String): Boolean;
    function SaveToFileXML(const AFileName: String): Boolean;
    function GetXMLTrackList(const AFileName: String; out ATracks: TStrings): Boolean;
    function AddItem(const AItem: TItem): Integer; overload;
    function AddItem(const AIndex: Cardinal; const AReelName: String; const ATypeOfTrack: TTypeOfTrack; const ATypeOfCut: TTypeOfCut; const AClipIn, AClipOut, ATapeIn, ATapeOut: Cardinal; const AClipName, AComment: String): Integer; overload;
    property FileName       : String           read FFileName  write FFileName;
    property ID             : Integer          read FID        write FID;
    property Items          : TEDLList         read FList;
    property Header         : THeader          read FHeader    write FHeader;
    property FormatSettings : TFormatSettings  read FFSettings write FFSettings;
    property MediaDuration  : Cardinal         read FMediaDuration write FMediaDuration;
    property VideoWidth     : Integer          read FVideoWidth    write FVideoWidth;
    property VideoHeight    : Integer          read FVideoHeight   write FVideoHeight;
  end;

// -----------------------------------------------------------------------------

implementation

uses
  UWSystem.TimeUtils, UWSystem.SysUtils, UWSystem.StrUtils,
  laz2_XMLRead, laz2_DOM, laz2_XMLWrite;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function totToStr(const ATOT: TTypeOfTrack): String;
begin
  if ATOT = totAAV then
    Result := 'AAV'
  else if ATOT = totAA then
    Result := 'AA'
  else
    Result := 'V'
end;

// -----------------------------------------------------------------------------

function tocToStr(const ATOC: TTypeOfCut): String;
begin
  Result := 'C';
end;

// -----------------------------------------------------------------------------

constructor TEDL.Create(const AFileName: String; const ATitle: String; const AFPS: Single; const AFormatSettings: TFormatSettings; const AFCM: TFCM = fcmNONDROPFRAME);
begin
  FillByte(FHeader, SizeOf(THeader), 0);
  FList := TEDLList.Create;

  FHeader.Title := ATitle;
  FHeader.FCM   := AFCM;

  FFPS       := AFPS;
  FID        := 0;
  FMediaDuration := 0;
  FVideoWidth    := 0;
  FVideoHeight   := 0;
  FChanged   := False;
  FFileName  := AFileName;
  FFSettings := AFormatSettings; //SysUtils.FormatSettings;
  if AFileName <> '' then LoadFromFile(AFileName);
end;

// -----------------------------------------------------------------------------

destructor TEDL.Destroy;
begin
  Close;
  FList.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TEDL.Clear;
var
  i: Integer;
begin
  if FList.Count > 0 then
  begin
    for i := FList.Count-1 downto 0 do
    begin
      Dispose(PItem(FList.Items[i]));
      FList.Items[i] := NIL;
      FList.Delete(i);
    end;
  end;

  FHeader.Title := '';
  FHeader.FCM   := fcmNONDROPFRAME;
end;

// -----------------------------------------------------------------------------

procedure TEDL.Close;
begin
  if FChanged then
    SaveToFile(FFileName);

  Clear;
end;

// -----------------------------------------------------------------------------

function TEDL.Ready: Boolean;
begin
  Result := (FFileName <> '');
end;

// -----------------------------------------------------------------------------

function TEDL.IsSMPTE: Boolean;
begin
  Result := not IsInteger(FFPS);
end;

// -----------------------------------------------------------------------------

procedure TEDL.LoadFromFile(const AFileName: String);

  function CopyAndDel(var AText: String; const ASpace: String): String;
  var
    z: Integer;
  begin
    z := Pos(ASpace, AText);
    Result := Copy(AText, 1, z-1);
    Delete(AText, 1, z);
  end;

var
  SL: TStrings;
  s, sx: String;
  x, i: Integer;
  Item: TItem;

  XmlDoc: TXMLDocument;
  Node, SubNode, ntscNode: TDOMNode;
  NodeTrack, NodeList: TDOMNodeList;
begin
  if not FileExists(AFileName) then Exit;
  Clear;

  if AFileName.ToLower.EndsWith('.xml') then // XML
  begin
    XmlDoc := NIL;
    try
      ReadXMLFile(XmlDoc, AFileName);
    except
      Exit;
    end;

    if Assigned(XmlDoc) then
    try
      // the frame rate of the sequence (<rate> with <timebase> and <ntsc>),
      // a <rate> in the track has priority (see below)
      NodeList := XmlDoc.GetElementsByTagName('rate');
      if Assigned(NodeList) then
        for i := 0 to NodeList.Count-1 do
        begin
          SubNode := NodeList.Item[i].FindNode('timebase');
          if Assigned(SubNode) then
          begin
            FFPS := StrToFloatDef(SubNode.TextContent, FFPS, FFSettings);
            ntscNode := NodeList.Item[i].FindNode('ntsc');
            if Assigned(ntscNode) and (ntscNode.TextContent.ToLower = 'true') then
              FFPS := FFPS * (1000 / 1001);
            Break;
          end;
        end;

      NodeTrack := XmlDoc.GetElementsByTagName('track');
      if Assigned(NodeTrack) and (NodeTrack.Count > 0) and (FID < NodeTrack.Count) then
      begin
        with Item do
        begin
          NodeList := NodeTrack.Item[FID].GetChildNodes;
          if Assigned(NodeList) then
            for i := 0 to NodeList.Count-1 do
            begin
              Node    := NodeList.Item[i];
              SubNode := Node.FindNode('rate');
              if Assigned(SubNode) then
              begin
                ntscNode := SubNode.FindNode('ntsc');
                SubNode := SubNode.FindNode('timebase');
                if Assigned(SubNode) then
                begin
                  FFPS := StrToFloatDef(SubNode.TextContent, 24, FFSettings);

                  if Assigned(ntscNode) and (ntscNode.TextContent.ToLower = 'true') then
                    FFPS := FFPS * (1000 / 1001);
                end;
              end;

              SubNode := Node.FindNode('start');
              if Assigned(SubNode) then
              begin
                Index       := i+1;
                ReelName    := '';
                TypeOfTrack := totV;
                TrackName   := '';
                TypeOfCut   := tocC;
                ClipName    := '';
                Comment     := '';
                ClipIn      := 0;
                ClipOut     := FramesToTime(StrToIntDef(SubNode.TextContent, 0), FFPS);
                TapeIn      := 0;
                TapeOut     := 0;

                if ClipOut > 0 then
                  AddItem(Item);
              end;
            end;
        end;
      end
      else
      begin // EZT
        NodeTrack := XmlDoc.GetElementsByTagName('video');
        if Assigned(NodeTrack) and (NodeTrack.Count > 0) then
        begin
          NodeList := NodeTrack.Item[0].GetChildNodes;
          if Assigned(NodeList) then
            for i := 0 to NodeList.Count-1 do
            begin
              Node := NodeList.Item[i];
              if Assigned(Node) then
              begin
                Node := Node.FindNode('frame_rate');
                if Assigned(Node) then
                  FFPS := StrToFloatDef(Node.TextContent, 24, FFSettings);
              end;
            end;

          NodeTrack := XmlDoc.GetElementsByTagName('shotchanges_list');
          if Assigned(NodeTrack) and (NodeTrack.Count > 0) then
            with Item do
            begin
              NodeList := NodeTrack.Item[0].GetChildNodes;
              if Assigned(NodeList) then
                for i := 0 to NodeList.Count-1 do
                begin
                  Node := NodeList.Item[i];
                  if Assigned(Node) then
                  begin
                    SubNode := Node.Attributes.GetNamedItem('frame');
                    if Assigned(SubNode) then
                    begin
                      Index       := i+1;
                      ReelName    := '';
                      TypeOfTrack := totV;
                      TrackName   := '';
                      TypeOfCut   := tocC;
                      ClipName    := '';
                      Comment     := '';
                      ClipIn      := 0;
                      ClipOut     := FramesToTime(StrToIntDef(SubNode.NodeValue, 0), FFPS);
                      TapeIn      := 0;
                      TapeOut     := 0;

                      if ClipOut > 0 then
                        AddItem(Item);
                    end;
                  end;
                end;
            end;
        end;
      end;
    finally
      XmlDoc.Free;
    end;
  end
  else // TEXT
  begin
    SL := TStringList.Create;
    try
      SL.LoadFromFile(AFileName);
      if SL.Count < 2 then Exit;

      if SL[0].StartsWith('TITLE') then
      begin
        x := Pos(':', SL[0]);
        FHeader.Title := Trim(Copy(SL[0], x+1, SL[0].Length-x));
        SL.Delete(0);
      end;

      if SL[0].StartsWith('FCM') then
      begin
        x := Pos(' ', SL[0]);
        s := Copy(SL[0], x+1, SL[0].Length-x);
        if s = 'NON-DROP FRAME' then
          FHeader.FCM := fcmNONDROPFRAME
        else
          FHeader.FCM := fcmDROPFRAME;
        SL.Delete(0);
      end;

      for i := 0 to SL.Count-1 do
        with Item do
        begin
          // "* FROM CLIP NAME: ...", "* FROM CLIP IS A STILL"... are notes of
          // the previous event
          s := Trim(SL[i]);
          if s.StartsWith('*') then
          begin
            if FList.Count > 0 then
              with FList.Last^ do
              begin
                s := Trim(Copy(s, 2, Length(s)));
                if Comment <> '' then Comment := Comment + LineEnding;
                Comment := Comment + s;
                if s.ToUpper.StartsWith('FROM CLIP NAME:') then
                  ClipName := Trim(Copy(s, Length('FROM CLIP NAME:')+1, Length(s)));
              end;
            Continue;
          end;

          s  := SL[i];
          sx := CopyAndDel(s, ' ');
          s  := s.Trim;

          Index := StrToIntDef(sx, 0);
          if Index = 0 then Continue;

          ReelName := '';
          ClipName := '';
          Comment  := '';

          if sx.Length = 6 then // 000001
          begin
            ReelName := CopyAndDel(s, '|');
            ClipName := CopyAndDel(s, ' ');

            sx := CopyAndDel(s, ' ');
            TrackName := sx;
            if sx = 'V' then
              TypeOfTrack := totV
            else if sx.StartsWith('A') then
              TypeOfTrack := totAA
            else
              TypeOfTrack := totAAV;

            s := Trim(s);

            sx := CopyAndDel(s, ' ');
            if sx = 'C' then
              TypeOfCut := tocC;

            s := s.Trim;

            ClipIn  := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            ClipOut := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            TapeIn  := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            TapeOut := SMPTEStringToMS(s, FFPS, FHeader.FCM = fcmDROPFRAME);

            AddItem(Item);
          end
          else
          begin // 001
            sx := CopyAndDel(s, ' '); // AX
            ReelName := sx;
            s := s.Trim;

            sx := CopyAndDel(s, ' '); // AA...
            s := s.Trim;
            TrackName := sx;
            if sx = 'V' then
              TypeOfTrack := totV
            else if sx = 'AA' then
              TypeOfTrack := totAA
            else
              TypeOfTrack := totAAV;

            s := s.Trim;

            sx := CopyAndDel(s, ' '); // C
            if sx = 'C' then
              TypeOfCut := tocC;

            s := s.Trim;

            ClipIn  := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            ClipOut := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            TapeIn  := SMPTEStringToMS(CopyAndDel(s, ' '), FFPS, FHeader.FCM = fcmDROPFRAME);
            TapeOut := SMPTEStringToMS(s, FFPS, FHeader.FCM = fcmDROPFRAME);

            AddItem(Item);
          end;
        end;
    finally
      SL.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TEDL.SaveToFile(const AFileName: String): Boolean;
var
  SL: TStrings;
  i: Integer;
  s, f: String;
begin
  Result := False;
  if FList.Count = 0 then Exit;

  if AFileName.ToLower.EndsWith('.xml') then // XML
    Result := SaveToFileXML(AFileName)
  else
  begin
    SL := TStringList.Create;
    try
      f := ExtractFileName(FHeader.Title);
      FHeader.Title := ChangeFileExt(f, '');

      SL.Add('TITLE : ' + FHeader.Title);
      SL.Add('FCM: NON-DROP FRAME');
      // SMPTE timecode (counting frames, as the editors and LoadFromFile do):
      // with 23.976/29.97 the "clock" time with frames drifts 0.1%
      for i := 0 to FList.Count-1 do
        with FList.Items[i]^ do
        begin
          s := Format('%s  %s|%s %s     %s        %s %s %s %s',
            [AddChar('0', Index.ToString, 6),
            ReplaceString(FHeader.Title, ' ', '_'),
            ReplaceString(f, ' ', '_'),
            totToStr(TypeOfTrack),
            tocToStr(TypeOfCut),
            MSToHHMMSSFFTime(ClipIn, FFPS),
            MSToHHMMSSFFTime(ClipOut, FFPS),
            MSToHHMMSSFFTime(ClipIn, FFPS),
            MSToHHMMSSFFTime(ClipOut, FFPS)]);

          SL.Add(s);
        end;
      SL.SaveToFile(AFileName);
      Result := True;
    finally
      SL.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

// "file://localhost/..." url of a local file, as Final Cut Pro writes it

function FileNameToPathURL(const AFileName: String): String;
const
  Hex = '0123456789ABCDEF';
var
  s : String;
  i : Integer;
  c : Char;
begin
  s := StringReplace(AFileName, '\', '/', [rfReplaceAll]);
  if not s.StartsWith('/') then s := '/' + s; // C:/... (Windows)
  Result := '';
  for i := 1 to Length(s) do // byte by byte (UTF-8)
  begin
    c := s[i];
    if c in ['A'..'Z', 'a'..'z', '0'..'9', '-', '_', '.', '~', '/', ':'] then
      Result := Result + c
    else
      Result := Result + '%' + Hex[(Ord(c) shr 4) + 1] + Hex[(Ord(c) and $F) + 1];
  end;
  Result := 'file://localhost' + Result;
end;

// -----------------------------------------------------------------------------

// Final Cut Pro 7 XML (xmeml version 5): a sequence with one clip for each
// shot (from one shot change to the next) of the same video file. Final Cut
// Pro needs name, duration, rate, start, end, in and out in each clipitem
// ("Required element duration not found..."), and the first clipitem defines
// the file, the next ones only reference it by its id. LoadFromFile reads
// the <start> of each clip, so the shot changes come back as they were.

function TEDL.SaveToFileXML(const AFileName: String): Boolean;
var
  XmlDoc   : TXMLDocument;
  Root, Element, Media, Track, Clip, FileNode, Node, VideoNode : TDOMNode;
  i, cStart, cEnd, Total : Integer;
  Starts, Ends : array of Integer;
  ClipName, FileTitle, NTSC : String;

  function AddText(const AParent: TDOMNode; const AName, AText: String): TDOMNode;
  begin
    Result := XmlDoc.CreateElement(AName);
    Result.TextContent := AText;
    AParent.AppendChild(Result);
  end;

  procedure AddRate(const AParent: TDOMNode);
  var
    R : TDOMNode;
  begin
    // timebase is the rounded rate, ntsc TRUE for the 1000/1001 rates
    // (23.976 = 24 ntsc, 29.97 = 30 ntsc)
    R := XmlDoc.CreateElement('rate');
    AddText(R, 'timebase', Round(FFPS).ToString);
    AddText(R, 'ntsc', NTSC);
    AParent.AppendChild(R);
  end;

  procedure AddSize(const AParent: TDOMNode);
  var
    R : TDOMNode;
  begin
    // the frame size, when it is known
    if (FVideoWidth <= 0) or (FVideoHeight <= 0) then Exit;
    R := XmlDoc.CreateElement('samplecharacteristics');
    AddText(R, 'width', FVideoWidth.ToString);
    AddText(R, 'height', FVideoHeight.ToString);
    AParent.AppendChild(R);
  end;

begin
  Result := False;
  if FList.Count = 0 then Exit;

  if Abs(Round(FFPS) - FFPS) > 0.001 then
    NTSC := 'TRUE'
  else
    NTSC := 'FALSE';

  // the shots, in frames: [ClipIn, ClipOut) of each item and the last one
  // from the last shot change to the end of the video
  SetLength(Starts, 0);
  SetLength(Ends, 0);
  for i := 0 to FList.Count-1 do
  begin
    cStart := TimeToFrames(FList.Items[i]^.ClipIn, FFPS);
    cEnd   := TimeToFrames(FList.Items[i]^.ClipOut, FFPS);
    if (Length(Ends) > 0) and (cStart < Ends[High(Ends)]) then
      cStart := Ends[High(Ends)];
    if cEnd > cStart then
    begin
      SetLength(Starts, Length(Starts)+1);
      SetLength(Ends, Length(Ends)+1);
      Starts[High(Starts)] := cStart;
      Ends[High(Ends)]     := cEnd;
    end;
  end;
  if Length(Ends) = 0 then Exit;

  Total := TimeToFrames(FMediaDuration, FFPS);
  if Total <= Ends[High(Ends)] then // unknown duration: a last clip of 1 frame
    Total := Ends[High(Ends)] + 1;
  SetLength(Starts, Length(Starts)+1);
  SetLength(Ends, Length(Ends)+1);
  Starts[High(Starts)] := Ends[High(Ends)-1];
  Ends[High(Ends)]     := Total;

  FileTitle := ExtractFileName(FHeader.Title);
  if FileTitle = '' then FileTitle := ChangeFileExt(ExtractFileName(AFileName), '');
  ClipName := FileTitle;

  XmlDoc := TXMLDocument.Create;
  try
    Root := XmlDoc.CreateElement('xmeml');
    TDOMElement(Root).SetAttribute('version', '5');
    XmlDoc.AppendChild(Root);

    Element := XmlDoc.CreateElement('sequence');
    TDOMElement(Element).SetAttribute('id', 'sequence-1');
    Root.AppendChild(Element);
    AddText(Element, 'updatebehavior', 'add');
    AddText(Element, 'name', ChangeFileExt(FileTitle, ''));
    AddText(Element, 'duration', Total.ToString);
    AddRate(Element);
    AddText(Element, 'in', '-1');
    AddText(Element, 'out', '-1');
    Node := XmlDoc.CreateElement('timecode');
    AddRate(Node);
    AddText(Node, 'string', '00:00:00:00');
    AddText(Node, 'frame', '0');
    AddText(Node, 'displayformat', 'NDF');
    Element.AppendChild(Node);

    Media := XmlDoc.CreateElement('media');
    Element.AppendChild(Media);
    Node := XmlDoc.CreateElement('video');
    Media.AppendChild(Node);
    if (FVideoWidth > 0) and (FVideoHeight > 0) then
    begin
      Clip := XmlDoc.CreateElement('format');
      AddSize(Clip);
      Node.AppendChild(Clip);
    end;
    Track := XmlDoc.CreateElement('track');
    Node.AppendChild(Track);

    for i := 0 to High(Starts) do
    begin
      Clip := XmlDoc.CreateElement('clipitem');
      TDOMElement(Clip).SetAttribute('id', 'clipitem-' + (i+1).ToString);
      Track.AppendChild(Clip);
      AddText(Clip, 'name', ClipName);
      AddText(Clip, 'duration', Total.ToString); // of the source (the file)
      AddRate(Clip);
      AddText(Clip, 'start', Starts[i].ToString); // in the sequence
      AddText(Clip, 'end', Ends[i].ToString);
      AddText(Clip, 'in', Starts[i].ToString); // in the file
      AddText(Clip, 'out', Ends[i].ToString);

      FileNode := XmlDoc.CreateElement('file');
      TDOMElement(FileNode).SetAttribute('id', 'file-1');
      Clip.AppendChild(FileNode);
      if i = 0 then // the definition, the next clips only use its id
      begin
        AddText(FileNode, 'name', FileTitle);
        if FHeader.Title <> '' then
          AddText(FileNode, 'pathurl', FileNameToPathURL(FHeader.Title));
        AddRate(FileNode);
        AddText(FileNode, 'duration', Total.ToString);
        Node := XmlDoc.CreateElement('timecode');
        AddRate(Node);
        AddText(Node, 'string', '00:00:00:00');
        AddText(Node, 'frame', '0');
        AddText(Node, 'displayformat', 'NDF');
        FileNode.AppendChild(Node);
        Node := XmlDoc.CreateElement('media');
        VideoNode := XmlDoc.CreateElement('video');
        AddSize(VideoNode);
        Node.AppendChild(VideoNode);
        FileNode.AppendChild(Node);
      end;
    end;

    try
      WriteXML(XmlDoc, AFileName);
      Result := True;
    except
    end;
  finally
    XmlDoc.Free;
  end;
end;

// -----------------------------------------------------------------------------

function TEDL.GetXMLTrackList(const AFileName: String; out ATracks: TStrings): Boolean;
var
  i, x: Integer;
  XmlDoc: TXMLDocument;
  Node, SubNode, IdNode: TDOMNode;
  NodeList: TDOMNodeList;
begin
  Result := False;
  if not FileExists(AFileName) then Exit;

  if AFileName.ToLower.EndsWith('.xml') then // XML
  begin
    XmlDoc := NIL;
    try
      ReadXMLFile(XmlDoc, AFileName);
    except
      Exit;
    end;

    if Assigned(XmlDoc) then
    try
      NodeList := XmlDoc.GetElementsByTagName('track');
      if Assigned(NodeList) and (NodeList.Count > 0) then
      begin
        Result := True;
        if not Assigned(ATracks) then ATracks := TStringList.Create;
        for i := 0 to NodeList.Count-1 do
        begin
          Node := NodeList.Item[i];
          SubNode := Node.FindNode('clipitem');
          if Assigned(SubNode) and SubNode.HasAttributes then
          begin
            IdNode := SubNode.Attributes.GetNamedItem('id');
            if Assigned(IdNode) then
            begin
              x := ATracks.Add(IdNode.NodeValue);
              SubNode := SubNode.FindNode('sourcetrack');
              if Assigned(SubNode) then
              begin
                SubNode := SubNode.FindNode('mediatype');
                if Assigned(SubNode) then
                  ATracks[x] := ATracks[x] + ' [' + SubNode.TextContent + ']';
              end;
            end;
          end;
        end;
      end;
    finally
      XmlDoc.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TEDL.AddItem(const AItem: TItem): Integer;
var
  Item: PItem;
begin
  New(Item);
  with Item^ do
  begin
    Index       := AItem.Index;
    ReelName    := AItem.ReelName;
    TypeOfTrack := AItem.TypeOfTrack;
    TrackName   := AItem.TrackName;
    TypeOfCut   := AItem.TypeOfCut;
    ClipIn      := AItem.ClipIn;
    ClipOut     := AItem.ClipOut;
    TapeIn      := AItem.TapeIn;
    TapeOut     := AItem.TapeOut;
    ClipName    := AItem.ClipName;
    Comment     := AItem.Comment;
  end;
  Result := FList.Add(Item)+1;
end;

// -----------------------------------------------------------------------------

function TEDL.AddItem(const AIndex: Cardinal; const AReelName: String; const ATypeOfTrack: TTypeOfTrack; const ATypeOfCut: TTypeOfCut; const AClipIn, AClipOut, ATapeIn, ATapeOut: Cardinal; const AClipName, AComment: String): Integer;
var
  Item: TItem;
begin
  with Item do
  begin
    Index       := AIndex;
    ReelName    := AReelName;
    TypeOfTrack := ATypeOfTrack;
    TrackName   := totToStr(ATypeOfTrack);
    TypeOfCut   := ATypeOfCut;
    ClipIn      := AClipIn;
    ClipOut     := AClipOut;
    TapeIn      := ATapeIn;
    TapeOut     := ATapeOut;
    ClipName    := AClipName;
    Comment     := AComment;
  end;
  Result := AddItem(Item);
end;

// -----------------------------------------------------------------------------

end.

