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

unit procUndo;

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Types, UWSubtitleAPI, UWSubtitleAPI.ExtraInfo, FGL, LCLIntf, laz.VirtualTrees,
  UWSystem.TimeUtils;

type

  { TUndoItem }

  TUndoType = (utInsertLine, utDeleteLine, utSubtitleChange, utFPSChange,
    utHeaderChange,  // the styles (Subtitles.ASSHeader)
    utShotChanges);  // the shot changes of the timeline

  PUndoItem = ^TUndoItem;
  TUndoItem = record
    UndoType : TUndoType;
    Index    : Integer;
    Subtitle : TUWSubtitleItem;
    Group    : Byte;
    OldFPS   : TFPSInfo;
    NewFPS   : TFPSInfo;
    HasExtra : Boolean;                  // Extra must be restored with the item
    Extra    : Pointer;                  // copy of Subtitles.ExtraInfo[Index] (owned)
    ExtraType: TUWSubtitleExtraInfoType; // type of Extra
    Header   : String;                   // utHeaderChange: Subtitles.ASSHeader before the change
    Shots    : TIntegerDynArray;         // utShotChanges: the list before the change, in video time (ms)
    Media    : String;                   // utShotChanges: the video of the list
  end;

  { TUndoList }

  TUndoList = specialize TFPGList<PUndoItem>;

  { TUndo }

  TUndoChangeType = (uctCount, uctItems, uctReIndex);
  TUndoChangeEvent = procedure(const ChangeType: TUndoChangeType) of object;

  TUndo = class
  private
    FUndoList      : TUndoList;
    FRedoList      : TUndoList;
    FMax           : Integer;
    FLastUndoGroup : Byte;
    FLastTickCount : Cardinal;
    FLastResentIndex : Integer;
    FLastResentType  : TUndoType;
    FOnChange      : TUndoChangeEvent;
    procedure TrimUndoList;
    procedure DropOldShotChanges(var AList: TUndoList);
    function GetGroupChangeType(const AList: TUndoList): TUndoChangeType;
    procedure Changed(const ChangeType: TUndoChangeType);
    procedure SetOnChanged(const AValue: TUndoChangeEvent);
  public
    constructor Create;
    destructor Destroy; override;
    function CanUndo: Boolean;
    function CanRedo: Boolean;
    function UndoCount: Integer;
    function RedoCount: Integer;
    procedure Clear;
    procedure AddUndo(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
    procedure AddUndoWithExtra(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const Extra: Pointer; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
    procedure AddUndoIfNotResent(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
    procedure AddRedo(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const Group: Byte);
    procedure AddUndoFPS(const OldFPS, NewFPS: TFPSInfo; const InputFPS: Boolean);
    procedure AddUndoHeader(const OldHeader: String; const IncrementGroup: Boolean = True);
    procedure AddUndoShotChanges(const OldList: TIntegerDynArray);
    function UndoIsShotChanges: Boolean;
    function RedoIsShotChanges: Boolean;
    procedure Undo(const VST: TLazVirtualStringTree);
    procedure Redo(const VST: TLazVirtualStringTree);
    procedure IncrementUndoGroup;
    property Max: Integer read FMax write FMax;
    property OnChange: TUndoChangeEvent read FOnChange write SetOnChanged;
  end;

var
  UndoInstance: TUndo;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procVST, procWorkspace, procFiles, formMain;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function NewPUndo(const AUndoType: TUndoType; const AIndex: Integer; const ASubtitle: TUWSubtitleItem; const AGroup: Byte; const AHasExtra: Boolean = False; const AExtra: Pointer = NIL): PUndoItem;
begin
  New(Result);
  Result^.UndoType := AUndoType;
  Result^.Index    := AIndex;
  Result^.Subtitle := ASubtitle;
  Result^.Group    := AGroup;
  //Result^.OldFPS   := NIL;
  //Result^.NewFPS   := NIL;
  // a deleted line takes its extra info with it, so undo can insert it again
  // with the same data (layer, margins, positions...) and the lists stay in sync
  Result^.HasExtra  := AHasExtra or (AUndoType = utDeleteLine);
  Result^.ExtraType := Subtitles.ExtraInfoType;
  if AHasExtra then
    Result^.Extra := AExtra
  else if AUndoType = utDeleteLine then
    Result^.Extra := Subtitles.CopyExtraInfo(AIndex)
  else
    Result^.Extra := NIL;
end;

// -----------------------------------------------------------------------------

procedure DisposePUndo(var AItem: PUndoItem);
begin
  if AItem = NIL then Exit;
  DisposeExtraInfo(AItem^.Extra, AItem^.ExtraType);
  Dispose(AItem);
  AItem := NIL;
end;

// -----------------------------------------------------------------------------

function TakeExtra(const AItem: PUndoItem): Pointer;
begin
  // the extra info passes to the subtitle list, only if it's of the same type
  Result := NIL;
  if AItem^.Extra = NIL then Exit;
  if AItem^.ExtraType = Subtitles.ExtraInfoType then
  begin
    Result := AItem^.Extra;
    AItem^.Extra := NIL;
  end
  else
    DisposeExtraInfo(AItem^.Extra, AItem^.ExtraType);
end;

// -----------------------------------------------------------------------------

function NewPUndoFPS(const AGroup: Byte; const AOldFPS, ANewFPS: TFPSInfo; const AInputFPS: Boolean): PUndoItem;
begin
  New(Result);
  if AInputFPS then
    Result^.Index := -1
  else
    Result^.Index := -2;

  Result^.UndoType := utFPSChange;
  Result^.Subtitle := Default(TUWSubtitleItem);
  Result^.Group    := AGroup;
  Result^.OldFPS   := AOldFPS;
  Result^.NewFPS   := ANewFPS;
  Result^.HasExtra := False;
  Result^.Extra    := NIL;
  Result^.ExtraType:= eiNone;
end;

// -----------------------------------------------------------------------------

function NewPUndoHeader(const AGroup: Byte; const AHeader: String): PUndoItem;
begin
  New(Result);
  Result^.UndoType := utHeaderChange;
  Result^.Index    := -1;
  Result^.Subtitle := Default(TUWSubtitleItem);
  Result^.Group    := AGroup;
  Result^.HasExtra := False;
  Result^.Extra    := NIL;
  Result^.ExtraType:= eiNone;
  Result^.Header   := AHeader;
end;

// -----------------------------------------------------------------------------

// the list is kept in video time: the video offset can change before undo
function NewPUndoShotChanges(const AGroup: Byte; const AList: TIntegerDynArray): PUndoItem;
var
  i: Integer;
begin
  New(Result);
  Result^.UndoType := utShotChanges;
  Result^.Index    := -1;
  Result^.Subtitle := Default(TUWSubtitleItem);
  Result^.Group    := AGroup;
  Result^.HasExtra := False;
  Result^.Extra    := NIL;
  Result^.ExtraType:= eiNone;
  Result^.Media    := frmMain.MPV.Core.FileName;
  SetLength(Result^.Shots, Length(AList));
  for i := 0 to High(AList) do
    Result^.Shots[i] := AList[i] - frmMain.WAVE.OffsetMs;
end;

// -----------------------------------------------------------------------------

procedure RestoreShotChanges(const AItem: PUndoItem);
var
  sc: TIntegerDynArray;
  i: Integer;
begin
  if Length(AItem^.Shots) = 0 then
    frmMain.WAVE.ClearSceneChange // SetSceneChangeList ignores an empty list
  else
  begin
    sc := NIL;
    SetLength(sc, Length(AItem^.Shots));
    for i := 0 to High(sc) do
      sc[i] := AItem^.Shots[i] + frmMain.WAVE.OffsetMs;
    frmMain.WAVE.SetSceneChangeList(sc);
  end;
  // to the cache of the video: they are loaded again with it
  SaveShotChangesCache;
end;

// -----------------------------------------------------------------------------

procedure ClearList(var AList: TUndoList);
var
  i: Integer;
  P: PUndoItem;
begin
  if not Assigned(AList) then Exit;

  if AList.Count > 0 then
  begin
    for i := AList.Count-1 downto 0 do
    begin
      P := AList.Items[i];
      DisposePUndo(P);
      AList.Items[i] := NIL;
    end;
    AList.Clear;
  end;
end;

// -----------------------------------------------------------------------------

procedure DeleteLastItem(var AList: TUndoList);
var
  i: Integer;
  P: PUndoItem;
begin
  if not Assigned(AList) then Exit;

  i := AList.Count-1;
  P := AList.Items[i];
  DisposePUndo(P);
  AList.Items[i] := NIL;
  AList.Delete(i);
end;

// -----------------------------------------------------------------------------

procedure CheckList(const VST: TLazVirtualStringTree; var FromList, ToList: TUndoList);
var
  group: Byte;
  Item: PUndoItem;
  i, it, ft: Integer;
begin
  if not Assigned(VST) or not Assigned(FromList) or not Assigned(ToList) or (FromList.Count = 0) then Exit;

  VST.BeginUpdate;
  try
    // the shot changes don't touch the entries: the selected ones stay
    if FromList.Last^.UndoType <> utShotChanges then
      VST.ClearSelection;
    group := FromList.Last^.Group;

    while (FromList.Count > 0) and (FromList.Last^.Group = group) do
    begin
      Item := FromList.Last;

      case Item^.UndoType of
        utSubtitleChange:
          if Subtitles.ValidIndex(Item^.Index) then
          begin
            if Item^.HasExtra then
            begin
              // the entry moved (sort), its extra info goes back with it
              ToList.Add(NewPUndo(utSubtitleChange, Item^.Index, Subtitles.Items[Item^.Index], Item^.Group, True, Subtitles.CopyExtraInfo(Item^.Index)));
              Subtitles.ReplaceExtraInfo(Item^.Index, TakeExtra(Item));
            end
            else
              ToList.Add(NewPUndo(utSubtitleChange, Item^.Index, Subtitles.Items[Item^.Index], Item^.Group));
            Subtitles.Items[Item^.Index] := Item^.Subtitle;
            VSTSelectNode(VST, Item^.Index, False, True);
          end;

        utInsertLine:
          if Subtitles.ValidIndex(Item^.Index) then
          begin
            ToList.Add(NewPUndo(utDeleteLine, Item^.Index, Subtitles.Items[Item^.Index], Item^.Group));
            Subtitles.Delete(Item^.Index);
          end;

        utDeleteLine:
          begin
            ToList.Add(NewPUndo(utInsertLine, Item^.Index, Item^.Subtitle, Item^.Group));
            Subtitles.Insert(Item^.Index, Item^.Subtitle, TakeExtra(Item));
            VSTSelectNode(VST, Item^.Index, False, True);
          end;

        utHeaderChange:
          begin
            ToList.Add(NewPUndoHeader(Item^.Group, Subtitles.ASSHeader));
            Subtitles.ASSHeader := Item^.Header;
          end;

        utShotChanges:
          begin
            ToList.Add(NewPUndoShotChanges(Item^.Group, frmMain.WAVE.GetSceneChangeList));
            RestoreShotChanges(Item);
          end;

        utFPSChange:
        begin
          ToList.Add(NewPUndoFPS(Item^.Group, Item^.NewFPS, Item^.OldFPS, Item^.Index = -1));

          for i := 0 to Subtitles.Count - 1 do
          begin
            if Item^.Index = -1 then
            begin
              it := TimeToFrames(Subtitles.Items[i].InitialTime, Item^.OldFPS.FPS);
              ft := TimeToFrames(Subtitles.Items[i].FinalTime, Item^.OldFPS.FPS);
              Subtitles.ItemPointer[i]^.InitialTime := FramesToTime(it, Item^.NewFPS.FPS);
              Subtitles.ItemPointer[i]^.FinalTime   := FramesToTime(ft, Item^.NewFPS.FPS);
            end
            else
            begin
              it := TimeToFrames(Subtitles.Items[i].InitialTime, Item^.NewFPS.FPS);
              ft := TimeToFrames(Subtitles.Items[i].FinalTime, Item^.NewFPS.FPS);
              Subtitles.ItemPointer[i]^.InitialTime := FramesToTime(it, Item^.OldFPS.FPS);
              Subtitles.ItemPointer[i]^.FinalTime   := FramesToTime(ft, Item^.OldFPS.FPS);
            end;
          end;

          if Item^.Index = -1 then
          begin
            Workspace.FPS.InputFPS  := Item^.OldFPS;
            Workspace.FPS.OutputFPS := Item^.OldFPS;

            frmMain.cboInputFPS.ItemIndex := FPSInfoToIndex(Workspace.FPS.InputFPS);
            frmMain.cboFPS.ItemIndex := frmMain.cboInputFPS.ItemIndex;
          end
          else
          begin
            Workspace.FPS.OutputFPS := Item^.OldFPS;
            frmMain.cboFPS.ItemIndex := FPSInfoToIndex(Workspace.FPS.OutputFPS);
          end;

          SetTimeFPStoTimeEditCtrls;
        end;
      end;

      DeleteLastItem(FromList);
    end;
  finally
    VST.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

{ TUndo }

// -----------------------------------------------------------------------------

constructor TUndo.Create;
begin
  FUndoList      := TUndoList.Create;
  FRedoList      := TUndoList.Create;
  FMax           := 20000; // maximum number of undo items kept
  FLastUndoGroup := 0;
  FLastTickCount := GetTickCount;
  FLastResentIndex := -1;
  FLastResentType  := utSubtitleChange;
end;

// -----------------------------------------------------------------------------

destructor TUndo.Destroy;
begin
  FOnChange := NIL;
  Clear;
  FUndoList.Free;
  FRedoList.Free;

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

function TUndo.CanUndo: Boolean;
begin
  Result := UndoCount > 0;
end;

// -----------------------------------------------------------------------------

function TUndo.CanRedo: Boolean;
begin
  Result := RedoCount > 0;
end;

// -----------------------------------------------------------------------------

function TUndo.UndoCount: Integer;
begin
  Result := FUndoList.Count;
end;

// -----------------------------------------------------------------------------

function TUndo.RedoCount: Integer;
begin
  Result := FRedoList.Count;
end;

// -----------------------------------------------------------------------------

procedure TUndo.Clear;
begin
  ClearList(FUndoList);
  ClearList(FRedoList);
end;

// -----------------------------------------------------------------------------

procedure TUndo.Changed(const ChangeType: TUndoChangeType);
begin
  if Assigned(FOnChange) then FOnChange(ChangeType);
end;

// -----------------------------------------------------------------------------

procedure TUndo.SetOnChanged(const AValue: TUndoChangeEvent);
begin
  FOnChange := AValue;
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddUndo(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
begin
  FUndoList.Add(NewPUndo(UndoType, Index, Subtitle, FLastUndoGroup));
  TrimUndoList;
  if IncrementGroup then IncrementUndoGroup;
  if ClearRedo then ClearList(FRedoList);
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddUndoWithExtra(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const Extra: Pointer; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
begin
  // Extra is a copy owned by the undo item (Subtitles.CopyExtraInfo)
  FUndoList.Add(NewPUndo(UndoType, Index, Subtitle, FLastUndoGroup, True, Extra));
  TrimUndoList;
  if IncrementGroup then IncrementUndoGroup;
  if ClearRedo then ClearList(FRedoList);
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddUndoIfNotResent(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const IncrementGroup: Boolean = True; const ClearRedo: Boolean = True);
begin
  // merge with the previous undo only when it was for the same entry and the
  // same kind of change, sent less than 500ms ago (e.g. typing in the memo)
  if ((GetTickCount - FLastTickCount) > 500) or
     (Index <> FLastResentIndex) or (UndoType <> FLastResentType) then
  begin
    AddUndo(UndoType, Index, Subtitle, False, ClearRedo);
    if IncrementGroup then IncrementUndoGroup;
    FLastResentIndex := Index;
    FLastResentType  := UndoType;
    FLastTickCount   := GetTickCount;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUndo.TrimUndoList;
var
  Group: Byte;
  P: PUndoItem;
begin
  // drop whole groups from the oldest end so memory doesn't grow forever
  if (FMax <= 0) or (FUndoList.Count <= FMax) then Exit;

  while (FUndoList.Count > FMax) do
  begin
    Group := FUndoList.First^.Group;
    while (FUndoList.Count > 1) and (FUndoList.First^.Group = Group) do
    begin
      P := FUndoList.First;
      DisposePUndo(P);
      FUndoList.Delete(0);
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TUndo.GetGroupChangeType(const AList: TUndoList): TUndoChangeType;
var
  i: Integer;
  Group: Byte;
begin
  // reindex if any item of the last group inserts or deletes lines
  Result := uctItems;
  if AList.Count = 0 then Exit;
  // the entries are the same
  if AList.Last^.UndoType = utShotChanges then Exit(uctCount);
  Group := AList.Last^.Group;
  for i := AList.Count-1 downto 0 do
  begin
    if AList[i]^.Group <> Group then Break;
    if AList[i]^.UndoType in [utInsertLine, utDeleteLine] then
      Exit(uctReIndex);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddRedo(const UndoType: TUndoType; const Index: Integer; const Subtitle: TUWSubtitleItem; const Group: Byte);
begin
  FRedoList.Add(NewPUndo(UndoType, Index, Subtitle, Group));
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddUndoFPS(const OldFPS, NewFPS: TFPSInfo; const InputFPS: Boolean);
begin
  FUndoList.Add(NewPUndoFPS(FLastUndoGroup, OldFPS, NewFPS, InputFPS));
  IncrementUndoGroup;
  ClearList(FRedoList);
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

procedure TUndo.AddUndoHeader(const OldHeader: String; const IncrementGroup: Boolean = True);
begin
  FUndoList.Add(NewPUndoHeader(FLastUndoGroup, OldHeader));
  TrimUndoList;
  if IncrementGroup then IncrementUndoGroup;
  ClearList(FRedoList);
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

// call it after the change, with a copy of the list before it
// (Copy(WAVE.GetSceneChangeList): DeleteSceneChange edits the array in place)
procedure TUndo.AddUndoShotChanges(const OldList: TIntegerDynArray);
var
  NewList: TIntegerDynArray;
  i: Integer;
  Same: Boolean;
begin
  // nothing changed (e.g. inserted where there was one already)
  NewList := frmMain.WAVE.GetSceneChangeList;
  Same := Length(OldList) = Length(NewList);
  i := 0;
  while Same and (i < Length(OldList)) do
  begin
    Same := OldList[i] = NewList[i];
    Inc(i);
  end;
  if Same then Exit;

  // always a group of its own, not mixed with changes to the entries
  if (FUndoList.Count > 0) and (FUndoList.Last^.Group = FLastUndoGroup) then
    IncrementUndoGroup;
  FUndoList.Add(NewPUndoShotChanges(FLastUndoGroup, OldList));
  TrimUndoList;
  IncrementUndoGroup;
  // what is typed next in the same entry is not merged with the text before
  FLastResentIndex := -1;
  ClearList(FRedoList);
  Changed(uctCount);
end;

// -----------------------------------------------------------------------------

// the shot changes of a video that is not the one in the timeline now can't
// be restored: skipped, so undo goes on with the change before them
procedure TUndo.DropOldShotChanges(var AList: TUndoList);
begin
  while (AList.Count > 0) and (AList.Last^.UndoType = utShotChanges) and
    (not frmMain.WAVE.IsTimeLineEnabled or (AList.Last^.Media <> frmMain.MPV.Core.FileName)) do
    DeleteLastItem(AList);
end;

// -----------------------------------------------------------------------------

function TUndo.UndoIsShotChanges: Boolean;
begin
  DropOldShotChanges(FUndoList);
  Result := CanUndo and (FUndoList.Last^.UndoType = utShotChanges);
end;

// -----------------------------------------------------------------------------

function TUndo.RedoIsShotChanges: Boolean;
begin
  DropOldShotChanges(FRedoList);
  Result := CanRedo and (FRedoList.Last^.UndoType = utShotChanges);
end;

// -----------------------------------------------------------------------------

procedure TUndo.Undo(const VST: TLazVirtualStringTree);
var
  ChangeType: TUndoChangeType;
begin
  if VST = NIL then Exit;
  DropOldShotChanges(FUndoList);
  if not CanUndo then
  begin
    Changed(uctCount);
    Exit;
  end;

  ChangeType := GetGroupChangeType(FUndoList);

  CheckList(VST, FUndoList, FRedoList);
  Changed(ChangeType);
  VST.Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TUndo.Redo(const VST: TLazVirtualStringTree);
var
  ChangeType: TUndoChangeType;
begin
  if VST = NIL then Exit;
  DropOldShotChanges(FRedoList);
  if not CanRedo then
  begin
    Changed(uctCount);
    Exit;
  end;

  ChangeType := GetGroupChangeType(FRedoList);

  CheckList(VST, FRedoList, FUndoList);
  Changed(ChangeType);
  VST.Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TUndo.IncrementUndoGroup;
begin
  if FLastUndoGroup < 100 then
    Inc(FLastUndoGroup)
  else
    FLastUndoGroup := 0;
end;

// -----------------------------------------------------------------------------

initialization
  UndoInstance := TUndo.Create;

// -----------------------------------------------------------------------------

finalization
  UndoInstance.Free;

// -----------------------------------------------------------------------------

end.
