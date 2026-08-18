unit DiscoAgent.Main;

interface

uses
  DWL.Params, DWL.HTTP.APIClient, DWL.HTTP.APIClient.UserPw, System.JSON;

type
  TMain = record
  strict private
    class var
      FParams: IdwlParams;
    class procedure GetUserNamePassword(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue); static;
    class function GetApiSession: IdwlAPISession; static;
  public
    class constructor Create;
    class property ApiSession: IdwlAPISession read GetApiSession;
    class property Params: IdwlParams read FParams;
  end;

implementation

uses
  System.IOUtils, System.SysUtils, DWL.Params.Consts, DiscoAgent.Consts,
  DWL.HTTP.APIClient.OAuth2, DWL.OS, DWL.DisCo.UIClient;

{ TMain }

class constructor TMain.Create;
begin
  inherited;
  // Initialize Parameters
  FParams := New_Params;
  var ConfigFileName := ChangeFileExt(ParamStr(0), '.config');
  if FileExists(ConfigFileName) then
    Params.WriteJSON(TFile.ReadAllText(ConfigFileName));

  // Create Authorizer depending on configuration
  var Authorizer: IdwlAPIAuthorizer;
  if Params.StrValue(Param_Username)='' then
    Authorizer := New_OAuth2Authorizer(ChangeFileExt(ParamStr(0), '.secret'), TdwlOS.MachineSpecific_AESKey(Machine_Pepper), Params.StrValue(Param_Auth_Endpoint), Params.StrValue(Param_Auth_ClientID),  Params.StrValue(Param_Auth_Redirect_Uri), [ Params.StrValue(Param_Auth_Redirect_Scope)], 'Login')
  else
    Authorizer := New_UserPwAuthorizer(Params.StrValue(Param_Auth_Endpoint), GetUsernamePassword);

  TdwlDisCoUIClient.Initialize(Params.StrValue(Param_DisCo_Endpoint), Authorizer);
  TdwlDisCoUIClient.CheckDLL_OpenSSL3;
  TdwlDisCoUIClient.CheckApplicationUpdate;
end;

class function TMain.GetApiSession: IdwlAPISession;
begin
  Result := TdwlDisCoUIClient.ApiSession;
end;

class procedure TMain.GetUserNamePassword(var Username, Password, Token: string; Action: TdwlAPIUserNamePasswordAuthorizerCallBackAction; JSONResponse: TJSONValue);
begin
  if Action=acapwGetUserNamePassword then
  begin
    UserName := Params.StrValue(Param_Username);
    Password := Params.StrValue(Param_Password);
  end;
end;

end.
