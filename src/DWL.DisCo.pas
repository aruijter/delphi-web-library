unit DWL.DisCo;

interface

uses
  DWL.HTTP.APIClient, DWL.Params, DWL.Classes, DWL.HTTP.Types;

type
  TdwlDiscoMsgFunc = procedure(const Msg: string; ProcessingFinished: boolean) of object;

  TdwlDisCo = class abstract
  private
    class var
      FAuthorizer: IdwlAPIAuthorizer;
      FApiSession: IdwlAPISession;
  public
    class property ApiSession: IdwlAPISession read FApiSession;
    class property Authorizer: IdwlAPIAuthorizer read FAuthorizer;
    class procedure Initialize(const Disco_BaseURL: string; Authorizer: IdwlAPIAuthorizer); virtual;
  end;

  TdwlDiscoClient = class abstract(TdwlDisCo)
  strict private
    class var
      FAppName: string;
      FConfigParams: IdwlParams;
      FVersionParams: IdwlParams;
      FTempUpdateDir: string;
      FPackages_BaseDir: string;
    class procedure EmptyTempUpdateDir;
    class procedure Init_Params;
    class function VersionParams: IdwlParams;
    class function TempUpdateDir: string;
    class procedure ProgressMsg(const Msg: string; ProcessingFinished: boolean=false);
    class function CheckDLL(const PackageName, FileVersion: string; WithoutAuthentication: boolean=false): boolean;
  protected
    class var
      FProgressBytesFunc: TdwlHTTPProgressEvent;
      FProgressMsgFunc: TdwlDiscoMsgFunc;
  public
    class property Packages_BaseDir: string read FPackages_BaseDir write FPackages_BaseDir;
    class constructor Create;
    class function AppName: string;
    class function CheckApplicationUpdate(ForceUpdate: boolean=false): boolean;
    class function CheckPreReleaseUpdate: TdwlResult;
    class function Package_IsInstalled(const PackageName: string; const PackageDir: string=''): boolean;
    class function Package_IsLatestVersion(const PackageName: string; const PackageDir: string=''): boolean;
    class function CheckPackageUpdate(const PackageName: string; const PackageDir: string=''): boolean;
    class function ConfigParams: IdwlParams;
    class function CheckDLL_7Z: boolean;
    class function CheckDLL_MySQL: boolean;
    class function CheckDLL_OpenSSL3: boolean;
    class function CheckDLL_WebView2: boolean;
    class function GetReleaseInDir(const PackageName, DestinationDir: string; RequestPrerelease: boolean=false; WithoutAuthentication: boolean=false): boolean;
  end;

implementation

uses
  DWL.HTTP.Consts, DWL.IOUtils, System.SysUtils, System.JSON, System.IOUtils,
  Winapi.WinInet, System.Classes, DWL.Compression, DWL.DisCo.Consts,
  System.Math, DWL.OS, sevenzip, DWL.Params.Utils, DWL.Params.Consts,
  System.StrUtils, System.NetEncoding, DWL.Application;


{ TdwlDisCo }

class procedure TdwlDisCo.Initialize(const Disco_BaseURL: string; Authorizer: IdwlAPIAuthorizer);
begin
  FAuthorizer := Authorizer;
  FApiSession := New_APISession(Disco_BaseURL, Authorizer);
end;

{ TdwlDiscoClient }

class function TdwlDiscoClient.AppName: string;
begin
  Result := FAppName;
end;

class function TdwlDiscoClient.CheckApplicationUpdate(ForceUpdate: boolean=false): boolean;
begin
  Result := false;
  if ConfigParams.ContainsKey('skipupdate') then
    Exit;
  var DoUpdate := ForceUpdate;
  if not DoUpdate then
  begin
    var ConfigVersion := TdwlFileVersionInfo.CreateFromString(VersionParams.StrValue(AppName));
    var FileVersion := TdwlFileVersionInfo.CreateFromFile;
    DoUpdate := (not ConfigVersion.IsEmpty) and (not FileVersion.IsEmpty) and (ConfigVersion>FileVersion);
  end;
  if not DoUpdate then
    Exit;
  Result := false;
  EmptyTempUpdateDir;
  if not GetReleaseInDir(AppName, TempUpdateDir) then
    Exit;
  var TempExeFn := TempUpdateDir+'\'+AppName+'.exe';
  if not FileExists(TempExeFn) then
    Exit;
  if not GetReleaseInDir('CoCon', TempUpdateDir) then
    Exit;
  var CoconFn := TempUpdateDir+'\CoCon.exe';
  if not FileExists(CoconFn) then
    Exit;
  var Parm := 'skipupdate';
  for var i := 1 to ParamCount do
    Parm := Parm+' '+ParamStr(i);
  TdwlOS.ExecuteFile(CoconFn, '"'+TempExeFn+'" "'+ParamStr(0)+'" '+Parm);
  TdwlApplication.GoDown;
  Result := true;
end;

class function TdwlDiscoClient.CheckDLL(const PackageName, FileVersion: string; WithoutAuthentication: boolean=false): boolean;
begin
  var ExeDir := ExtractFileDir(ParamStr(0));
  var Fn := ExeDir+'\'+PackageName+'.dll';
  Result := FileExists(Fn) and (TdwlFileVersionInfo.CreateFromFile(Fn)>=TdwlFileVersionInfo.CreateFromString(FileVersion));
  if not Result then
    Result := GetReleaseInDir(PackageName, ExeDir, false, WithoutAuthentication);
end;

class function TdwlDiscoClient.CheckDLL_7Z: boolean;
begin
  {$IFDEF WIN64}
  Result := CheckDLL('7z64', '18.5.0', true);
  {$ELSE}
  Result := CheckDLL('7z', '18.5.0');
  {$ENDIF}
end;

class function TdwlDiscoClient.CheckDLL_MySQL: boolean;
begin
  {$IFDEF WIN64}
  Result := CheckDLL('libmysql64', '5.6.24');
  {$ELSE}
  Result := CheckDLL('libmysql', '5.6.24');
  {$ENDIF}
end;

class function TdwlDiscoClient.CheckDLL_OpenSSL3: boolean;
begin
  {$IFDEF WIN64}
  Result := CheckDLL('libcrypto-3-x64', '3.0.0', true);
  {$ELSE}
  Result := false;
  {$ENDIF}
end;

class function TdwlDiscoClient.CheckDLL_WebView2: boolean;
begin
  {$IFDEF WIN64}
  Result := CheckDLL('WebView2Loader', '1.0.664');
  {$ELSE}
  Result := false;
  {$ENDIF}
end;

class function TdwlDiscoClient.CheckPackageUpdate(const PackageName: string; const PackageDir: string=''): boolean;
begin
  var Dir := PackageDir;
  if Dir='' then
    Dir := Packages_BaseDir+'\'+PackageName;
  Result := not Package_IsLatestVersion(PackageName, Dir);
  if Result then
  begin
    if DirectoryExists(Dir) then
      TDirectory.Delete(Dir, true);
    Result := GetReleaseInDir(PackageName, Dir);
  end;
end;

class function TdwlDiscoClient.CheckPreReleaseUpdate: TdwlResult;
begin
  var Response := TdwlDisco.FApiSession.Request('release?packagename='+AppName).Execute;
  if (not Response.Success) or (Response.JSON_Data.GetValue<integer>('kind')<>discoreleasekindPreRelease) then
  begin
    Result.AddErrorMsg('No PreRelease available right now.');
    Exit;
  end;
  var ConfigVersion: TdwlFileVersionInfo;
  ConfigVersion.SetFromString(Response.JSON_Data.GetValue<string>('version'));
  ConfigVersion.IsPreRelease := true;
  var FileVersion := TdwlFileVersionInfo.CreateFromFile;
  if ConfigVersion.IsEmpty or FileVersion.IsEmpty or (FileVersion>=ConfigVersion) then
  begin
    Result.AddErrorMsg('PreRelease not needed: currrent version is already latest.');
    Exit;
  end;
  EmptyTempUpdateDir;
  if not GetReleaseInDir(AppName, TempUpdateDir, true) then
  begin
    Result.AddErrorMsg('Error while downloading PreRelease');
    Exit;
  end;
  var TempExeFn := TempUpdateDir+'\'+AppName+'.exe';
  if not FileExists(TempExeFn) then
  begin
    Result.AddErrorMsg('Error while downloading PreRelease');
    Exit;
  end;
  if not GetReleaseInDir('CoCon', TempUpdateDir) then
  begin
    Result.AddErrorMsg('Error while downloading PreRelease');
    Exit;
  end;
  var CoconFn := TempUpdateDir+'\CoCon.exe';
  if not FileExists(CoconFn) then
  begin
    Result.AddErrorMsg('Error while downloading PreRelease');
    Exit;
  end;
  var Parm := 'skipupdate';
  for var i := 1 to ParamCount do
    Parm := Parm+' '+ParamStr(i);
  TdwlOS.ExecuteFile(CoconFn, '"'+TempExeFn+'" "'+ParamStr(0)+'" '+Parm);
  TdwlApplication.GoDown;
end;

class function TdwlDiscoClient.ConfigParams: IdwlParams;
begin
  if FConfigParams=nil then
    Init_Params;
  Result := FConfigParams;
end;

class constructor TdwlDiscoClient.Create;
begin
  inherited;
  FAppName := TdwlFile.ExtractBareName;
  FPackages_BaseDir := ExtractFileDir(GetModuleName(HInstance));
end;

class procedure TdwlDiscoClient.EmptyTempUpdateDir;
begin
  if not TDirectory.IsEmpty(TempUpdateDir) then
  begin
    TDirectory.Delete(TempUpdateDir, true);
    TDirectory.CreateDirectory(TempUpdateDir);
  end;
end;

class function TdwlDiscoClient.GetReleaseInDir(const PackageName, DestinationDir: string; RequestPrerelease: boolean=false; WithoutAuthentication: boolean=false): boolean;
begin
  Result := false;
  try
    ProgressMsg('Downloading '+PackageName);
    try
      var Request := FApiSession.Request(IfThen(WithoutAuthentication, 'download/supportpackage', 'download/package')+
        '?packagename='+TNetEncoding.URL.Encode(PackageName)+'&kind='+IfThen(RequestPrerelease, discoreleasekindPreRelease, discoreleasekindRelease).ToString, HTTP_METHOD_GET, WithoutAuthentication);
      Request.SetOnProgress(FProgressBytesFunc);
      var Response := Request.Execute;
      if Response.StatusCode<>HTTP_STATUS_OK then
        Exit;
      var FileName: string;
      var DispList := TStringList.Create;
      try
        DispList.Delimiter := ';';
        DispList.DelimitedText := Response.HTTPResponse.Header[HTTP_FIELD_CONTENT_DISPOSITION];
        FileName := DispList.Values['filename'];
      finally
        DispList.Free;
      end;
      if FileName='' then
        Exit;
      ForceDirectories(DestinationDir);
      if SameText(ExtractFileExt(FileName), '.7z') then
      begin
        CheckDLL_7Z;
        var ZipFn := TempUpdateDir+'\'+FileName;
        TFile.WriteAllBytes(ZipFn, Response.HTTPResponse.AsBytes);
        if not TdwlCompression.ExtractArchive(ZipFn, DestinationDir).Success then
          Exit;
        try
          TFile.Delete(ZipFn);
        except
        end;
      end
      else
        TFile.WriteAllBytes(DestinationDir+'\'+FileName, Response.HTTPResponse.AsBytes);
      Result := true;
    finally
      ProgressMsg('', true);
    end;
  except
  end;
end;

class procedure TdwlDiscoClient.Init_Params;

begin
  FConfigParams := New_Params;
  FVersionParams := New_Params;
  var CommandLineParams := New_Params;
  try
    TdwlParamsUtils.Import_CommandLine(CommandLineParams);
  except
  end;
  var Profile := CommandLineParams.StrValue(Param_Profile);
  {$IFDEF DEBUG}
  if Profile='' then
    Profile := 'localhost';
  {$ENDIF}
  FConfigParams.WriteValue(Param_Profile, Profile);
  var Response := FApiSession.Request('phonehome?appname='+AppName.ToLower+IfThen(Profile<>'', '&profile='+Profile)).Execute;
  var Data: TJSONObject := nil;
  var FreeData := false;
  var CacheFn: string;
  try
    // seen the naming convention 'Path' you would expect a trailing backslash, but it comes without
    // create a safe workaround for this:
    CacheFn := TPath.GetCachePath.TrimRight(['\'])+'\DWL\DisCo\PhoneHome';
    ForceDirectories(CacheFn);
    CacheFn := CacheFn+'\'+AppName+IfThen(Profile<>'', '_'+Profile)+'.json';
  except
    CacheFn := '';
  end;
  if (Response<>nil) and Response.Success then
  begin
    Data := Response.JSON_Data;
    try
      if CacheFn<>'' then
        TFile.WriteAllText(CacheFn, Data.ToJSON);
    except
      // Writing to cache never can lead to stopping the flow, resulting in a not updating application
    end;
  end
  else
  begin
    try
      if FileExists(CacheFn) then
      begin
        FreeData := true;
        Data := TJSONObject(TJSONValue.ParseJSONValue(TFile.ReadAllText(CacheFn)));
      end
    except
    end;
  end;
  if Data<>nil then
  begin
    try
      var ParseData := Data.GetValue<TJSONObject>('parameters');
      if ParseData<>nil then
        FConfigParams.WriteJSON(ParseData);
      ParseData := Data.GetValue<TJSONObject>('versions');
      if ParseData<>nil then
        FVersionParams.WriteJSON(ParseData);
    finally
      if FreeData then
        Data.Free;
    end;
  end;
  // Now add commandline params to configparams
  // Doing this at the end give the commandline the highest priority
  try
    CommandLineParams.AssignTo(FConfigParams);
  except
  end;
end;

class function TdwlDiscoClient.Package_IsInstalled(const PackageName, PackageDir: string): boolean;
begin
  var Dir := PackageDir;
  if Dir='' then
    Dir := Packages_BaseDir+'\'+PackageName;
  var FnVersion := Dir+'\version.info';
  Result := FileExists(FnVersion);
end;

class function TdwlDiscoClient.Package_IsLatestVersion(const PackageName: string; const PackageDir: string=''): boolean;
begin
  var Dir := PackageDir;
  if Dir='' then
    Dir := Packages_BaseDir+'\'+PackageName;
  var FnVersion := Dir+'\version.info';
  Result := FileExists(FnVersion);
  if Result then // check current version
  begin
    var CurrentVersion := TdwlFileVersionInfo.CreateFromString(TFile.ReadAllText(FnVersion));
    var ConfigVersion := TdwlFileVersionInfo.CreateFromString(TdwlDiscoClient.VersionParams.StrValue(PackageName));
    Result := ConfigVersion.IsEmpty or CurrentVersion.IsEmpty or (CurrentVersion>=ConfigVersion);
  end;
end;

class procedure TdwlDiscoClient.ProgressMsg(const Msg: string; ProcessingFinished: boolean=false);
begin
  if Assigned(FProgressMsgFunc) then
    FProgressMsgFunc(Msg, ProcessingFinished);
end;

class function TdwlDiscoClient.TempUpdateDir: string;
begin
  if FTempUpdateDir='' then
  begin
    FTempUpdateDir :=TPath.GetTempPath+'DisCo';
    TDirectory.CreateDirectory(FTempUpdateDir);
  end;
  Result := FTempUpdateDir;
end;

class function TdwlDiscoClient.VersionParams: IdwlParams;
begin
  if FVersionParams=nil then
    Init_Params;
  Result := FVersionParams;
end;

end.
