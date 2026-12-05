{*
 *  URUWorks Lazarus Process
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
 *  Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit UWSystem.ThreadProcess;

// -----------------------------------------------------------------------------

interface

uses
  Forms, Classes, SysUtils, Process;

type

  TOnDataReceived = procedure(Output: String; var ATerminate: Boolean);
  TOnTimeElapsed  = procedure(const ATime: Double);

  { TUWThreadProcessResult }

  TUWThreadProcessResult = record
    Started   : Boolean; // the app could be run
    Cancelled : Boolean; // stopped by the callback (ATerminate), the app was killed
    ExitCode  : Integer; // exit status of the app (-1 if it didn't start or was killed)
    Error     : String;  // why it couldn't be run
  end;

  { TUWThreadProcess }

  TUWThreadProcess = class(TThread)
  private
    FFileName  : String;
    FParams    : TStringArray;
    FOnProcess : TOnDataReceived;
    procedure DataReceived;
  protected
    procedure Execute; override;
  public
    TerminateProcess : Boolean;
    OutputString     : String;
    Environment      : TStringArray;
    TimeElapsed      : Double;
    Started          : Boolean;
    Cancelled        : Boolean;
    ExitCode         : Integer;
    ErrorMessage     : String;
    constructor Create(const AFileName: String; const AParams: TStringArray; AOnDataReceived: TOnDataReceived = NIL; AOnDone: TNotifyEvent = NIL);
    property Terminated;
  end;

// Runs AAppFileName in a thread and waits for it (keeping the UI alive).
// AOnDataReceived receives the output (stdout + stderr) in the main thread; it's
// also called with an empty output every 100 ms, so setting ATerminate to True
// cancels at once (the app is killed) even when the app writes nothing.
// Result: False only if the app couldn't be run.
function ExecuteThreadProcess(const AAppFileName: String; const AParams: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): Boolean; overload;
function ExecuteThreadProcess(const AAppFileName: String; const AParams: TStringArray; const AEnvironment: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): Boolean; overload;
// the same, with the details: cancelled, exit code and error
function ExecuteThreadProcessEx(const AAppFileName: String; const AParams: TStringArray; const AEnvironment: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): TUWThreadProcessResult;

// -----------------------------------------------------------------------------

implementation

//------------------------------------------------------------------------------

constructor TUWThreadProcess.Create(const AFileName: String; const AParams: TStringArray; AOnDataReceived: TOnDataReceived = NIL; AOnDone: TNotifyEvent = NIL);
begin
  inherited Create(True);

  FFileName        := AFileName;
  FParams          := AParams;
  TerminateProcess := False;
  FOnProcess       := AOnDataReceived;
  OnTerminate      := AOnDone;
  OutputString     := '';
  TimeElapsed      := 0;
  Started          := False;
  Cancelled        := False;
  ExitCode         := -1;
  ErrorMessage     := '';
  // the owner frees it (after WaitFor): with FreeOnTerminate, the loop of
  // ExecuteThreadProcess read Finished and wrote TimeElapsed in a freed object
  FreeOnTerminate  := False;
  SetLength(Environment, 0);
end;

// -----------------------------------------------------------------------------

procedure TUWThreadProcess.Execute;
const
  BUF_SIZE = 2048; // Buffer size for reading the output in chunks

var
  AProcess  : TProcess;
  Buffer    : array[1..BUF_SIZE] of Byte;
  i         : Integer;

  // reads what is in the pipe now, without blocking
  function ReadAvailable: Boolean;
  var
    Avail, BytesRead : LongInt;
  begin
    Result := False;
    Avail  := AProcess.Output.NumBytesAvailable;
    while Avail > 0 do
    begin
      if Avail > BUF_SIZE then Avail := BUF_SIZE;
      BytesRead := AProcess.Output.Read(Buffer, Avail);
      if BytesRead <= 0 then Break;
      Result := True;
      SetLength(OutputString, BytesRead);
      Move(Buffer[1], OutputString[1], BytesRead);
      if Assigned(FOnProcess) then
        Synchronize(@DataReceived);
      if TerminateProcess then Exit;
      Avail := AProcess.Output.NumBytesAvailable;
    end;
  end;

begin
  AProcess := TProcess.Create(NIL);
  try
    try
      // Set up the process
      AProcess.ShowWindow := swoHide;
      AProcess.Executable := FFileName;

      // Process option poUsePipes has to be used so the output can be captured.
      // Process option poWaitOnExit can not be used because that would block
      // this program, preventing it from reading the output data of the process.
      AProcess.Options := [poUsePipes, poStderrToOutPut];

      // Params
      for i := 0 to High(FParams) do
        AProcess.Parameters.Add(FParams[i]);

      // Environment
      for i := 1 to GetEnvironmentVariableCount do
        AProcess.Environment.Add(GetEnvironmentString(i));

      if Length(Environment) > 0 then
        for i := 0 to High(Environment) do
          if Environment[i] <> '' then
            AProcess.Environment.Add(Environment[i]);

      // Start the process
      AProcess.Execute;
      Started := True;

      // the output is read without blocking, so a cancel is seen at once
      // (a blocking Read waited until the app wrote something)
      while AProcess.Running and not TerminateProcess do
        if not ReadAvailable then
          Sleep(20);

      if TerminateProcess and AProcess.Running then
      begin
        // freeing TProcess doesn't stop the app: whisper or ffmpeg went on
        // in the background (CPU/GPU) after Cancel
        AProcess.Terminate(1);
        AProcess.WaitOnExit;
        Cancelled := True;
      end
      else
      begin
        // what the app wrote just before ending was lost
        ReadAvailable;
        if TerminateProcess then
          Cancelled := True
        else
          ExitCode := AProcess.ExitCode;
      end;
    except
      on E: Exception do
      begin
        ErrorMessage := E.Message;
        if Started and AProcess.Running then
        begin
          AProcess.Terminate(1);
          Cancelled := True;
        end;
      end;
    end;
  finally
    // The process has finished so it can be cleaned up
    AProcess.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWThreadProcess.DataReceived;
begin
  if Assigned(FOnProcess) then
    FOnProcess(OutputString, TerminateProcess);
end;

// -----------------------------------------------------------------------------

function ExecuteThreadProcessEx(const AAppFileName: String; const AParams: TStringArray; const AEnvironment: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): TUWThreadProcessResult;
var
  Thread  : TUWThreadProcess;
  Elapsed : Double;
  Cancel  : Boolean;
begin
  Result.Started   := False;
  Result.Cancelled := False;
  Result.ExitCode  := -1;
  Result.Error     := '';

  Elapsed := 0;
  Thread  := TUWThreadProcess.Create(AAppFileName, AParams, AOnDataReceived);
  try
    Thread.Environment := AEnvironment;
    Thread.Start;
    while not Thread.Finished do
    begin
      Application.ProcessMessages;
      Sleep(100);
      Elapsed += 0.1;
      Thread.TimeElapsed := Elapsed;
      if Assigned(AOnTimeElapsed) then
        AOnTimeElapsed(Elapsed);
      // the cancel button is checked even if the app writes nothing
      if Assigned(AOnDataReceived) and not Thread.TerminateProcess then
      begin
        Cancel := False;
        AOnDataReceived('', Cancel);
        if Cancel then Thread.TerminateProcess := True;
      end;
    end;
    Thread.WaitFor;

    Result.Started   := Thread.Started;
    Result.Cancelled := Thread.Cancelled;
    Result.ExitCode  := Thread.ExitCode;
    Result.Error     := Thread.ErrorMessage;
  finally
    Thread.Free;
  end;
end;

// -----------------------------------------------------------------------------

function ExecuteThreadProcess(const AAppFileName: String; const AParams: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): Boolean;
begin
  Result := ExecuteThreadProcessEx(AAppFileName, AParams, NIL, AOnDataReceived, AOnTimeElapsed).Started;
end;

// -----------------------------------------------------------------------------

function ExecuteThreadProcess(const AAppFileName: String; const AParams: TStringArray; const AEnvironment: TStringArray; const AOnDataReceived: TOnDataReceived = NIL; const AOnTimeElapsed: TOnTimeElapsed = NIL): Boolean;
begin
  Result := ExecuteThreadProcessEx(AAppFileName, AParams, AEnvironment, AOnDataReceived, AOnTimeElapsed).Started;
end;

// -----------------------------------------------------------------------------

end.
