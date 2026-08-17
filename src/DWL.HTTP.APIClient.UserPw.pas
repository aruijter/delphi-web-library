unit DWL.HTTP.APIClient.UserPw;

interface

uses
  DWL.HTTP.APIClient, System.JSON;

type
  TdwlAPIUserNamePasswordAuthorizerCallBackAction = (acapwNone, acapwGetUserNamePassword, acapwGetRefreshtoken, acapwNewAccesstoken, acapwNewRefreshtoken, acapwInvalidateAuthorization);
  TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod = procedure(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue) of object;
  TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic = procedure(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue);

function New_UserPwAuthorizer(const Authorization_Endpoint: string; CallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod): IdwlAPIAuthorizer; overload;
function New_UserPwAuthorizer(const Authorization_Endpoint: string; CallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic): IdwlAPIAuthorizer; overload;

implementation

uses
  DWL.HTTP.Client, DWL.HTTP.Consts, System.SysUtils, System.NetEncoding,
  Winapi.WinInet, Winapi.Windows, DWL.MediaTypes;

type
  TdwlAPIUserNamePasswordAuthorizer = class(TdwlAPIAuthorizerWithRefreshToken)
  strict private
    FAuthorization_Endpoint: string;
    procedure ParentCallBack(var Token: string; Action: TdwlAPIAuthorizerCallBackAction);
    procedure ProcessAccessTokenFromJSON(JsonVal: TJSONValue);
  protected
    procedure AcquireAccessToken; override;
    procedure AcquireRefreshtoken; override;
    procedure CallBack(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue); virtual; abstract;
  public
    constructor Create(const Authorization_Endpoint: string);
  end;

  TdwlAPIUserNamePasswordAuthorizer_Method = class(TdwlAPIUserNamePasswordAuthorizer)
  strict private
    FCallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod;
  protected
    procedure CallBack(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue); override;
  public
    constructor Create(const Authorization_Endpoint: string; CallbackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod);
  end;

  TdwlAPIUserNamePasswordAuthorizer_Static = class(TdwlAPIUserNamePasswordAuthorizer)
  strict private
    FCallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic;
  protected
    procedure CallBack(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue); override;
  public
    constructor Create(const Authorization_Endpoint: string; CallbackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic);
  end;

function New_UserPwAuthorizer(const Authorization_Endpoint: string; CallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod): IdwlAPIAuthorizer;
begin
  Result := TdwlAPIUserNamePasswordAuthorizer_Method.Create(Authorization_Endpoint, CallBackproc);
end;

function New_UserPwAuthorizer(const Authorization_Endpoint: string; CallBackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic): IdwlAPIAuthorizer;
begin
  Result := TdwlAPIUserNamePasswordAuthorizer_Static.Create(Authorization_Endpoint, CallBackproc);
end;

{ TdwlAPIUserNamePasswordAuthorizer }

procedure TdwlAPIUserNamePasswordAuthorizer.AcquireRefreshtoken;
begin
  var Username := '';
  var Password := '';
  if Assigned(FCallBackProc) then
  begin
    var Dummy: string;
    CallBack(Username, Password, Dummy, acapwGetUserNamePassword, nil);
  end;
  if Username<>'' then
  begin
    var lRequest := New_HTTPRequest(FAuthorization_Endpoint+'/refreshtoken');
    lRequest.Method := HTTP_METHOD_POST;
    lRequest.WritePostData(Format('username=%s&password=%s', [TNetEncoding.URL.Encode(Username), TNetEncoding.URL.Encode(Password)]));
    lRequest.Header[HTTP_FIELD_CONTENT_TYPE] := MEDIA_TYPE_X_WWW_FORM_URLENCODED;
    var lResponse := lRequest.Execute;
    if lResponse.StatusCode=200 then
    begin
      var lTmp := lResponse.AsString;
      if lTmp='' then
        Exit;
      var JsonVal := TJsonObject.ParseJSONValue(lTmp);
      try
        var Refr_Token: string;
        if JsonVal.TryGetValue<string>('refresh_token', Refr_Token) then
        begin
          NewRefreshtoken(Refr_Token);
          // an accesstoken is also delivered as service
          ProcessAccessTokenFromJSON(JsonVal);
        end;
      finally
        JsonVal.Free;
      end;
    end;
  end;
end;

procedure TdwlAPIUserNamePasswordAuthorizer.AcquireAccessToken;
begin
  var RefreshToken := GetRefreshToken;
  // maybe getting refreshtoken already filled accesstoken
  if AccessTokenPresent then
    Exit;
  var lRequest := New_HTTPRequest(FAuthorization_Endpoint+'/accesstoken');
  lRequest.Method := HTTP_METHOD_POST;
  lRequest.WritePostData(Format('refreshtoken=%s', [GetRefreshToken]));
  lRequest.Header[HTTP_FIELD_CONTENT_TYPE] := MEDIA_TYPE_X_WWW_FORM_URLENCODED;
  var lResponse := lRequest.Execute;
  case lResponse.StatusCode of
  HTTP_STATUS_OK:
    begin
      var lTmp := lResponse.AsString;
      if lTmp='' then
        Exit;
      var JsonVal := TJsonObject.ParseJSONValue(lTmp);
      try
        ProcessAccessTokenFromJSON(JsonVal);
      finally
        JsonVal.Free;
      end;
    end;
  HTTP_STATUS_DENIED:
    InvalidateAuthorization;
  end;
end;

constructor TdwlAPIUserNamePasswordAuthorizer.Create(const Authorization_Endpoint: string);
begin
  inherited Create(ParentCallBack);
  FAuthorization_Endpoint := Authorization_Endpoint;
end;

procedure TdwlAPIUserNamePasswordAuthorizer.ParentCallBack(var Token: string; Action: TdwlAPIAuthorizerCallBackAction);
begin
  var NewAction := acapwNone;
  case Action  of
    acaGetRefreshtoken: NewAction := acapwGetRefreshtoken;
    acaNewRefreshtoken: NewAction := acapwNewRefreshtoken;
    acaInvalidateAuthorization: NewAction := acapwInvalidateAuthorization;
  end;
  var Dummy: string;
  CallBack(Dummy, Dummy, Token, NewAction, nil);
end;

procedure TdwlAPIUserNamePasswordAuthorizer.ProcessAccessTokenFromJSON(JsonVal: TJSONValue);
begin
  var Acc_Token: string;
  if JsonVal.TryGetValue<string>('access_token', Acc_Token) then
  begin
    var ExpireTick: UInt64;
    if JsonVal.TryGetValue<UInt64>('expires_in', ExpireTick) then
    begin
      ExpireTick := GetTickCount64+ExpireTick*1000;
      NewAccessToken(Acc_Token, ExpireTick);
      var Dummy: string;
      CallBack(Dummy, Dummy, Acc_Token, acapwNewAccesstoken, JsonVal);
    end;
  end;
end;

{ TdwlAPIUserNamePasswordAuthorizer_Method }

procedure TdwlAPIUserNamePasswordAuthorizer_Method.CallBack(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue);
begin
  FCallBackProc(UserName, Password, Token, Action, JSONResponse);
end;

constructor TdwlAPIUserNamePasswordAuthorizer_Method.Create(const Authorization_Endpoint: string; CallbackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcMethod);
begin
  inherited Create(Authorization_Endpoint);
  FCallBackProc := CallbackProc;
end;

{ TdwlAPIUserNamePasswordAuthorizer_Static }

procedure TdwlAPIUserNamePasswordAuthorizer_Static.CallBack(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue);
begin
  FCallBackProc(UserName, Password, Token, Action, JSONResponse);
end;

constructor TdwlAPIUserNamePasswordAuthorizer_Static.Create(const Authorization_Endpoint: string; CallbackProc: TdwlAPIUserNamePasswordAuthorizerCallBackProcStatic);
begin
  inherited Create(Authorization_Endpoint);
  FCallBackProc := CallbackProc;
end;

end.
