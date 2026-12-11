unit Sentry.Client.Test.SentryClientTestMain;

interface

procedure main;

implementation

uses
  sentry,
  Sentry.Client,
  System.SysUtils;

procedure DoCrash; forward;
procedure DoEvent; forward;

{$I ../../../general/keymansentry_dsns.inc}

procedure main;
begin
  if ParamStr(1) = 'crash'
    then DoCrash
    else DoEvent;
end;

function Init: TSentryClient;
var
  o: TSentryClientOptions;
begin
  o.Debug := False;
  o.DSN := SENTRY_DSN_DESKTOP;
  o.Release := 'keyman-14.0.22-alpha-local';
  o.HandlerPath := 'c:\Projects\keyman\app\windows\src\ext\sentry\test\Win32\Release\crashpad_handler.exe';
  o.DatabasePath := '.\sentry-'+SENTRY_SDK_VERSION+'-db';
  Result := TSentryClient.Create(o);
end;

type
  EFoo = class(Exception);

procedure DoCrash;
var
  c: TSentryClient;
begin
  c := Init;
  try
    try
      raise EFoo.Create('This should be captured by TSentryClient');
    except
      on E:Exception do
        SentryHandleException(E);
    end;
  finally
    c.Free;
  end;
end;

procedure DoEvent;
var
  c: TSentryClient;
begin
  c := Init;
  try
//    c.ExceptionEvent('fpp');
    c.MessageEvent(SENTRY_LEVEL_INFO, 'customer', 'Now testing with TSentryClient');
  finally
    c.Free;
  end;
end;

end.
