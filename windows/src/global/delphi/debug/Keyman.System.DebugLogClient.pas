unit Keyman.System.DebugLogClient;

interface

uses
  Winapi.Windows,
  JwaEventDefs,
  JwaEventTracing,
  JwaEvntProv;

type
  TDebugLogClient = class
  private
    LogToFile: Boolean;
    LogFileHandle: THandle;
    FRegHandle: TRegHandle;
    class var FInstance: TDebugLogClient;
    procedure WriteMessageToLogFile(const sMsg: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure WriteLastError(const ParentMethod, FailingMethod: string; const Message: string = '');
    procedure WriteMessage(const Format: string; const Args: array of const);

    class function Instance: TDebugLogClient;
  end;

implementation

uses
  System.SysUtils,
  System.Win.Registry,

  RegistryKeys,
  Keyman.System.DebugLogCommon;

{ TDebugLogClient }

const
  // This comes from keyman-debug-etw.h. If the event descriptor is ever changed,
  // then this needs to be updated.
  DebugEvent: EVENT_DESCRIPTOR = (
    Id : $1;
    Version : $0;
    Channel : $10;
    Level   : $4;
    Opcode  : $0;
    Task    : $0;
    Keyword : $8000000000000000
  );

constructor TDebugLogClient.Create;
var
  status: ULONG;
  reg: TRegistry;
  LogFilename: string;
begin
  if ShouldDebug then
  begin
    status := EventRegister(@DebugLogProviderGuid, nil, nil, FRegHandle);
    if ERROR_SUCCESS <> status then
    begin
      FRegHandle := 0;
      RaiseLastOSError(status, 'EventRegister');
    end;
  end;

  reg := TRegistry.Create;
  try
    LogToFile := reg.OpenKeyReadOnly(SRegKey_KeymanEngineDiag_CU) and reg.ValueExists(SRegValue_KeymanExeDebugLogfile);
    if LogToFile then
    begin
      LogFilename := reg.ReadString(SRegValue_KeymanExeDebugLogfile);
      LogToFile := LogFilename <> '';
    end;
  finally
    reg.Free;
  end;

  if LogToFile then
  begin
    LogFileHandle := CreateFile(PChar(LogFilename), GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ, nil, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL or FILE_FLAG_WRITE_THROUGH, 0);
    if LogFileHandle = INVALID_HANDLE_VALUE then
    begin
      // We won't log failure; in the case of failure, use procmon to diagnose
      LogToFile := False;
    end;
  end;
end;

destructor TDebugLogClient.Destroy;
var
  status: ULONG;
begin
  if FRegHandle <> 0 then
  begin
    status := EventUnregister(FRegHandle);
    if ERROR_SUCCESS <> status then
      OutputDebugString(PChar('EventUnregister failed with '+IntToStr(status)));
  end;

  if LogToFile then
  begin
    CloseHandle(LogFileHandle);
  end;

  inherited Destroy;
end;

class function TDebugLogClient.Instance: TDebugLogClient;
begin
  if not Assigned(FInstance) then
    FInstance := TDebugLogClient.Create;

  Result := FInstance;
end;

procedure TDebugLogClient.WriteLastError(const ParentMethod,
  FailingMethod, Message: string);
var
  FLastError: DWord;
  FLastErrorString: string;
begin
  FLastError := GetLastError;
  FLastErrorString := SysErrorMessage(GetLastError);
  WriteMessage('ERROR %d in %s [%s]: %s %s', [FLastError, FailingMethod, ParentMethod, FLastErrorString, Message]);
end;

procedure TDebugLogClient.WriteMessageToLogFile(const sMsg: string);
var
  st: TSystemTime;
  logMessage: string;
  logMessageUTF8: RawByteString;
  written: Cardinal;
begin
  if not LogToFile then
    Exit;

  DateTimeToSystemTime(Now, st);
  logMessage := System.SysUtils.Format('%04.4d-%02.2d-%02.2d %02.2d:%02.2d:%02.2d.%04.4d ', [st.wYear, st.wMonth, st.wDay, st.wHour, st.wMinute, st.wSecond, st.wMilliseconds]) + sMsg + #13#10;
  logMessageUTF8 := UTF8Encode(logMessage);
  WriteFile(LogFileHandle, PAnsiChar(logMessageUTF8)^, Length(logMessageUTF8), written, nil);
end;

procedure TDebugLogClient.WriteMessage(const Format: string;
  const Args: array of const);
const
  MAX_DESCRIPTORS = 12;
var
  Descriptors: array[0..MAX_DESCRIPTORS-1] of EVENT_DATA_DESCRIPTOR;
  dwPlatform: DWORD;
  sDummy, sMsg, sProcessName: string;
  pid, tid: DWORD;
  dwTickCount, dwDummy: DWORD;
  status: ULONG;
begin
  if not ShouldDebug then
    Exit;

  pid := GetCurrentProcessId;
  tid := GetCurrentThreadId;
  dwTickCount := GetTickCount;

  dwPlatform := 1; // x86
  dwDummy := 0;
  sProcessName := 'keyman[host]';
  sMsg := System.SysUtils.Format(Format, Args);

  WriteMessageToLogFile(sMsg);

  // These must match the manifest template in keyman-debug-etw.man
  EventDataDescCreate(Descriptors[0], @dwPlatform, sizeof(DWORD)); // <data name = "Platform" inType = "Platform" / >
  EventDataDescCreate(Descriptors[1], PChar(sProcessName), (Length(sProcessName) + 1) * sizeof(WCHAR)); //  <data name = "Process" inType = "win:UnicodeString" / >
  EventDataDescCreate(Descriptors[2], @pid, sizeof(DWORD)); //  <data name = "PID" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[3], @tid, sizeof(DWORD)); //  <data name = "TID" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[4], @dwDummy, sizeof(DWORD)); //  <data name = "ShiftState" inType = "ShiftState" / >
  EventDataDescCreate(Descriptors[5], @dwDummy, sizeof(DWORD)); //  <data name = "ActualShiftState" inType = "ShiftState" / >
  EventDataDescCreate(Descriptors[6], @dwTickCount, sizeof(DWORD)); //  <data name = "TickCount" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[7], @dwDummy, sizeof(DWORD)); //  <data name = "FocusHWND" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[8], @dwDummy, sizeof(DWORD)); //  <data name = "ActiveHKL" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[9], PChar(sDummy), sizeof(WCHAR)); //  <data name = "SourceFile" inType = "win:UnicodeString" / >
  EventDataDescCreate(Descriptors[10], @dwDummy, sizeof(DWORD)); //  <data name = "SourceLine" inType = "win:UInt32" / >
  EventDataDescCreate(Descriptors[11], PChar(sMsg), (Length(sMsg)+1) * sizeof(WCHAR)); //  <data name = "Message" inType = "win:UnicodeString" / >

  status := EventWrite(FRegHandle, @DebugEvent, MAX_DESCRIPTORS, @Descriptors[0]);
  if ERROR_SUCCESS <> status then
    OutputDebugString(PChar('EventWrite failed with '+IntToStr(status)));
end;

initialization
finalization
  FreeAndNil(TDebugLogClient.FInstance);
end.
