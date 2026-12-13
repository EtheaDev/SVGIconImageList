{******************************************************************************}
{ Unit Name: Browser.IconifyApi                                                }
{ Author:    Luca Minuti                                                       }
{ Purpose:   Client REST API to https://iconify.design/docs/api/               }
{ History:                                                                     }
{******************************************************************************}
{                                                                              }
{  Licensed under the Apache License, Version 2.0 (the "License");             }
{  you may not use this file except in compliance with the License.            }
{  You may obtain a copy of the License at                                     }
{                                                                              }
{      http://www.apache.org/licenses/LICENSE-2.0                              }
{                                                                              }
{  Unless required by applicable law or agreed to in writing, software         }
{  distributed under the License is distributed on an "AS IS" BASIS,           }
{  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.    }
{  See the License for the specific language governing permissions and         }
{  limitations under the License.                                              }
{                                                                              }
{******************************************************************************}
unit Browser.IconifyApi;

interface

uses
  System.Classes
  , System.SysUtils
  , System.Math
  , System.Json
  , System.Net.HttpClient
  , System.NetEncoding
  , System.Generics.Collections
  , REST.Json
  ;

type
  TIconifyError = class(Exception);

  TIconifySearch = class
  private
    FIcons: TArray<string>;
    FLimit: Integer;
    FTotal: Integer;
    FStart: Integer;
  public
    property Icons: TArray<string> read FIcons write FIcons;
    property Total: Integer read FTotal write FTotal;
    property Limit: Integer read FLimit write FLimit;
    property Start: Integer read FStart write FStart;
  end;

  TIconifyCollection = class
  private
    FName: string;
    FTotal: Integer;
    FCategory: string;
    FPrefix: string;
  public
    property Name: string read FName write FName;
    property Prefix: string read FPrefix write FPrefix;
    property Total: Integer read FTotal write FTotal;
    property Category: string read FCategory write FCategory;
  end;

  TIconifyCollections = class(TObjectList<TIconifyCollection>)
  end;

  TIconifyCollectionIcons = class
  private
    FTotal: Integer;
    FTitle: string;
    FIcons: TArray<string>;
    FPrefix: string;
  public
    property Title: string read FTitle write FTitle;
    property Prefix: string read FPrefix write FPrefix;
    property Total: Integer read FTotal write FTotal;
    property Icons: TArray<string> read FIcons write FIcons;
  end;

  TIconifyApi = class
  private
    //Index (in ApiHosts) of the host that answered the last request
    FHostIndex: Integer;
    function GetIconsData(const AClient: THTTPClient; const APrefix,
      ANames: string; out AJson: string; var AError: string): Boolean;
  public
    /// <summary>URL of the SVG of an icon: AName is "prefix:name", as returned
    /// by Search and Collection; the API wants "prefix/name.svg".</summary>
    class function IconUrl(const AName: string): string; static;
    /// <summary>URL of a search, with query and prefix URL-encoded.</summary>
    class function SearchUrl(const APattern, APrefix: string;
      const AMaxIcons: Integer): string; static;
    procedure Search(const APattern, APrefix: string; const AMaxIcons: Integer;
      AResult: TIconifySearch);
    function Download(const AName: string): string;
    /// <summary>URL of the data of some icons of the same icon set: AHost is
    /// the API host with the trailing slash, ANames the names of the icons
    /// (without prefix) separated by a comma.</summary>
    class function IconsDataUrl(const AHost, APrefix, ANames: string): string; static;
    /// <summary>Builds the SVG of every icon (and alias) found in AJson, the
    /// icon data of an icon set as returned by IconsDataUrl, and adds it to
    /// AIcons with the key "prefix:name". False when AJson is not icon data.
    /// </summary>
    class function ParseIconsData(const AJson: string;
      AIcons: TDictionary<string, string>): Boolean; static;
    /// <summary>
    ///  Downloads the SVG of the icons ANames ("prefix:name", as returned by
    ///  Search and Collection) into AIcons, with one request for each icon set
    ///  instead of one for each icon: a burst of single downloads is stopped
    ///  by the API after a few tens of icons (HTTP 429, for some minutes).
    ///  An icon that cannot be downloaded is just missing from AIcons.
    /// </summary>
    /// <returns>An empty string, or the first error met.</returns>
    function DownloadIcons(const ANames: TArray<string>;
      AIcons: TDictionary<string, string>): string;
    procedure Collections(AResult: TIconifyCollections);
    procedure Collection(const APrefix: string; AResult: TIconifyCollectionIcons);
  end;

implementation

{ TIconifyApi }

const
  BaseUrl = 'https://api.iconify.design/';
  //The icon data is served by three hosts: the others are the backup of the first
  ApiHosts: array[0..2] of string = (BaseUrl,
    'https://api.simplesvg.com/', 'https://api.unisvg.com/');
  //Names of the icons in a single request: the API asks for short URLs
  MaxIconsDataNamesLength = 400;

type
  TIconData = record
    Body: string;
    Left, Top, Width, Height: Double;
    Rotate: Integer;
    HFlip, VFlip: Boolean;
  end;

function IconNumber(const AValue: Double): string;
var
  LFormatSettings: TFormatSettings;
begin
  LFormatSettings := TFormatSettings.Create('en-US');
  LFormatSettings.DecimalSeparator := '.';
  Result := FloatToStr(AValue, LFormatSettings);
end;

function JsonNumber(const AObject: TJSONObject; const AName: string;
  var AValue: Double): Boolean;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  Result := LValue is TJSONNumber;
  if Result then
    AValue := TJSONNumber(LValue).AsDouble;
end;

function JsonIsTrue(const AObject: TJSONObject; const AName: string): Boolean;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  Result := (LValue <> nil) and (LValue.ToString = 'true');
end;

//Same result of the "prefix/name.svg" request of the API
function IconDataToSvg(const AData: TIconData): string;
var
  LLeft, LTop, LWidth, LHeight, LTemp: Double;
  LRotate: Integer;
  LTransform, LBody, LSvgWidth, LNameSpaces: string;
begin
  LLeft := AData.Left;
  LTop := AData.Top;
  LWidth := AData.Width;
  LHeight := AData.Height;
  LRotate := AData.Rotate;
  LTransform := '';
  if AData.HFlip and AData.VFlip then
    Inc(LRotate, 2)
  else if AData.HFlip then
  begin
    LTransform := Format('translate(%s %s) scale(-1 1)',
      [IconNumber(LWidth + LLeft), IconNumber(0 - LTop)]);
    LLeft := 0;
    LTop := 0;
  end
  else if AData.VFlip then
  begin
    LTransform := Format('translate(%s %s) scale(1 -1)',
      [IconNumber(0 - LLeft), IconNumber(LHeight + LTop)]);
    LLeft := 0;
    LTop := 0;
  end;
  LRotate := ((LRotate mod 4) + 4) mod 4;
  case LRotate of
    1:
    begin
      LTemp := LHeight / 2 + LTop;
      LTransform := Trim(Format('rotate(90 %s %s) ',
        [IconNumber(LTemp), IconNumber(LTemp)]) + LTransform);
    end;
    2:
      LTransform := Trim(Format('rotate(180 %s %s) ',
        [IconNumber(LWidth / 2 + LLeft), IconNumber(LHeight / 2 + LTop)]) + LTransform);
    3:
    begin
      LTemp := LWidth / 2 + LLeft;
      LTransform := Trim(Format('rotate(-90 %s %s) ',
        [IconNumber(LTemp), IconNumber(LTemp)]) + LTransform);
    end;
  end;
  if Odd(LRotate) then
  begin
    //A quarter turn swaps the sides of the view box
    LTemp := LLeft;
    LLeft := LTop;
    LTop := LTemp;
    LTemp := LWidth;
    LWidth := LHeight;
    LHeight := LTemp;
  end;
  LBody := AData.Body;
  if LTransform <> '' then
    LBody := Format('<g transform="%s">%s</g>', [LTransform, LBody]);
  LSvgWidth := '1em';
  //A ratio Ceil cannot hold as an Integer (a tiny height) keeps 1em:
  //checked without dividing, so the ratio itself cannot overflow
  if (LWidth <> LHeight) and (LHeight > 0) and
    (Abs(LWidth) * 100 < LHeight * MaxInt) then
    LSvgWidth := IconNumber(Ceil(LWidth * 100 / LHeight) / 100) + 'em';
  LNameSpaces := '';
  if Pos('xlink:', LBody) > 0 then
    LNameSpaces := ' xmlns:xlink="http://www.w3.org/1999/xlink"';
  Result := Format('<svg xmlns="http://www.w3.org/2000/svg"%s width="%s" height="1em" viewBox="%s %s %s %s">%s</svg>',
    [LNameSpaces, LSvgWidth, IconNumber(LLeft), IconNumber(LTop),
     IconNumber(LWidth), IconNumber(LHeight), LBody]);
end;

procedure TIconifyApi.Collection(const APrefix: string;
  AResult: TIconifyCollectionIcons);
var
  LHttpClient: THTTPClient;
  LHttpResponse: IHTTPResponse;
  LJsonObject: TJSONObject;
  LJsonString: string;
  LURL: string;
  LIconName: TJSONValue;
  LJsonPair: TJSONPair;
begin
  LHttpClient := THTTPClient.Create;
  try
    LURL := Format('%scollection?prefix=%s', [BaseUrl, TNetEncoding.URL.Encode(APrefix)]);
    LHttpResponse := LHttpClient.Get(LURL);
    if LHttpResponse.StatusCode >= 400 then
      raise TIconifyError.Create(LHttpResponse.StatusText);
    LJsonString := LHttpResponse.ContentAsString(TEncoding.UTF8);
    {$if compilerversion > 32}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString, False, True) as TJSONObject;
    {$else}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString) as TJSONObject;
    {$endif}
    try
      //TJson.JsonToObject(AResult, LJsonObject);
      AResult.Prefix := LJsonObject.GetValue<string>('prefix');
      AResult.Total := LJsonObject.GetValue<Integer>('total');
      AResult.Title := LJsonObject.GetValue<string>('title');
      AResult.Icons := [];
      if LJsonObject.GetValue('categories') <> nil then
      begin
        for LJsonPair in LJsonObject.GetValue('categories') as TJSONObject do
        begin
          for LIconName in LJsonPair.JsonValue as TJSONArray do
          begin
            AResult.Icons := AResult.Icons + [AResult.Prefix + ':' + LIconName.Value];
          end;
        end;
      end
      else if LJsonObject.GetValue('uncategorized') <> nil then
      begin
        for LIconName in LJsonObject.GetValue('uncategorized') as TJSONArray do
        begin
          AResult.Icons := AResult.Icons + [AResult.Prefix + ':' + LIconName.Value];
        end;
      end;
    finally
      LJsonObject.Free;
    end;
  finally
    LHttpClient.Free;
  end;end;

procedure TIconifyApi.Collections(AResult: TIconifyCollections);
var
  LHttpClient: THTTPClient;
  LHttpResponse: IHTTPResponse;
  LJsonObject: TJSONObject;
  LJsonString: string;
  LURL: string;
  LItem: TIconifyCollection;
  LJsonPair: TJSONPair;
  LJsonItem: TJSONObject;
  LHidden: Boolean;
begin
  LHttpClient := THTTPClient.Create;
  try
    LURL := Format('%scollections', [BaseUrl]);
    LHttpResponse := LHttpClient.Get(LURL);
    if LHttpResponse.StatusCode >= 400 then
      raise TIconifyError.Create(LHttpResponse.StatusText + ' - ' + LURL);
    LJsonString := LHttpResponse.ContentAsString(TEncoding.UTF8);
    {$if compilerversion > 32}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString, False, True) as TJSONObject;
    {$else}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString) as TJSONObject;
    {$endif}
    try
      AResult.Clear;
      for LJsonPair in LJsonObject do
      begin
        LJsonItem := LJsonPair.JsonValue as TJSONObject;
        if LJsonItem.TryGetValue<Boolean>('hidden', LHidden) and LHidden then
          Continue;
        LItem := TIconifyCollection.Create;
        LItem.Prefix := LJsonPair.JsonString.Value;
        TJson.JsonToObject(LItem, LJsonItem);
        AResult.Add(LItem);
      end;
    finally
      LJsonObject.Free;
    end;
  finally
    LHttpClient.Free;
  end;
end;

class function TIconifyApi.IconUrl(const AName: string): string;
begin
  //Iconify API no longer accepts "prefix:name.svg": use "prefix/name.svg"
  Result := BaseUrl + StringReplace(AName, ':', '/', []) + '.svg';
end;

class function TIconifyApi.SearchUrl(const APattern, APrefix: string;
  const AMaxIcons: Integer): string;
begin
  //Query and prefix URL-encoded: spaces and non-ASCII characters
  Result := Format('%ssearch?query=%s&limit=%d&prefix=%s', [BaseUrl,
    TNetEncoding.URL.Encode(APattern), AMaxIcons, TNetEncoding.URL.Encode(APrefix)]);
end;

function TIconifyApi.Download(const AName: string): string;
var
  LHttpClient: THTTPClient;
  LHttpResponse: IHTTPResponse;
begin
  LHttpClient := THTTPClient.Create;
  try
    LHttpResponse := LHttpClient.Get(IconUrl(AName));
    if LHttpResponse.StatusCode >= 400 then
      raise TIconifyError.CreateFmt('HTTP %d %s (%s)',
        [LHttpResponse.StatusCode, LHttpResponse.StatusText, AName]);
    Result := LHttpResponse.ContentAsString(TEncoding.UTF8);
  finally
    LHttpClient.Free;
  end;
end;

class function TIconifyApi.IconsDataUrl(const AHost, APrefix,
  ANames: string): string;
var
  LNames: TArray<string>;
  I: Integer;
begin
  //Each part encoded, as in SearchUrl and CollectionUrl: a reserved character
  //would corrupt the URL. The commas between the names stay literal.
  LNames := ANames.Split([',']);
  for I := 0 to High(LNames) do
    LNames[I] := TNetEncoding.URL.Encode(LNames[I]);
  Result := Format('%s%s.json?icons=%s', [AHost, TNetEncoding.URL.Encode(APrefix),
    string.Join(',', LNames)]);
end;

class function TIconifyApi.ParseIconsData(const AJson: string;
  AIcons: TDictionary<string, string>): Boolean;
var
  LRoot: TJSONValue;
  LIcons, LAliases: TJSONObject;
  LDefaults, LData: TIconData;
  LPrefix: string;
  LPair: TJSONPair;

  procedure ReadSize(const AObject: TJSONObject; var AIconData: TIconData);
  begin
    JsonNumber(AObject, 'left', AIconData.Left);
    JsonNumber(AObject, 'top', AIconData.Top);
    JsonNumber(AObject, 'width', AIconData.Width);
    JsonNumber(AObject, 'height', AIconData.Height);
  end;

  function ObjectOf(const AParent: TJSONObject; const AName: string): TJSONObject;
  var
    LValue: TJSONValue;
  begin
    Result := nil;
    if AParent <> nil then
    begin
      LValue := AParent.GetValue(AName);
      if LValue is TJSONObject then
        Result := TJSONObject(LValue);
    end;
  end;

  //An alias is another icon (or alias), with its own size and transformations
  function GetIconData(const AName: string; const ADepth: Integer;
    out AIconData: TIconData): Boolean;
  var
    LObject: TJSONObject;
    LValue: TJSONValue;
    LRotate: Double;
  begin
    Result := False;
    LRotate := 0;
    LObject := ObjectOf(LIcons, AName);
    if LObject <> nil then
    begin
      LValue := LObject.GetValue('body');
      if not (LValue is TJSONString) then
        Exit;
      AIconData := LDefaults;
      AIconData.Body := TJSONString(LValue).Value;
      ReadSize(LObject, AIconData);
      JsonNumber(LObject, 'rotate', LRotate);
      //Only quarter turns modulo 4 matter: reduced before Round, so a value
      //out of the Integer range cannot raise ERangeError
      AIconData.Rotate := Round(FMod(LRotate, 4));
      AIconData.HFlip := JsonIsTrue(LObject, 'hFlip');
      AIconData.VFlip := JsonIsTrue(LObject, 'vFlip');
      Result := True;
      Exit;
    end;
    LObject := ObjectOf(LAliases, AName);
    if (LObject = nil) or (ADepth > 5) then
      Exit;
    LValue := LObject.GetValue('parent');
    if not (LValue is TJSONString) or
      not GetIconData(TJSONString(LValue).Value, ADepth + 1, AIconData) then
      Exit;
    ReadSize(LObject, AIconData);
    JsonNumber(LObject, 'rotate', LRotate);
    AIconData.Rotate := AIconData.Rotate + Round(FMod(LRotate, 4));
    AIconData.HFlip := AIconData.HFlip xor JsonIsTrue(LObject, 'hFlip');
    AIconData.VFlip := AIconData.VFlip xor JsonIsTrue(LObject, 'vFlip');
    Result := True;
  end;

begin
  Result := False;
  LRoot := TJSONObject.ParseJSONValue(AJson);
  try
    if not (LRoot is TJSONObject) then
      Exit;
    LIcons := ObjectOf(TJSONObject(LRoot), 'icons');
    if not (TJSONObject(LRoot).GetValue('prefix') is TJSONString) or (LIcons = nil) then
      Exit;
    LPrefix := TJSONObject(LRoot).GetValue('prefix').Value;
    LAliases := ObjectOf(TJSONObject(LRoot), 'aliases');
    LDefaults.Body := '';
    LDefaults.Left := 0;
    LDefaults.Top := 0;
    LDefaults.Width := 16;
    LDefaults.Height := 16;
    LDefaults.Rotate := 0;
    LDefaults.HFlip := False;
    LDefaults.VFlip := False;
    ReadSize(TJSONObject(LRoot), LDefaults);
    for LPair in LIcons do
      if GetIconData(LPair.JsonString.Value, 0, LData) then
        AIcons.AddOrSetValue(LPrefix + ':' + LPair.JsonString.Value, IconDataToSvg(LData));
    if LAliases <> nil then
      for LPair in LAliases do
        if GetIconData(LPair.JsonString.Value, 0, LData) then
          AIcons.AddOrSetValue(LPrefix + ':' + LPair.JsonString.Value, IconDataToSvg(LData));
    Result := True;
  finally
    LRoot.Free;
  end;
end;

function TIconifyApi.GetIconsData(const AClient: THTTPClient; const APrefix,
  ANames: string; out AJson: string; var AError: string): Boolean;
var
  I, LHost: Integer;
  LHttpResponse: IHTTPResponse;
  LError: string;
begin
  Result := False;
  AJson := '';
  //From the host that answered the last time: a host that refuses the
  //requests (429) goes on refusing them for minutes
  for I := 0 to High(ApiHosts) do
  begin
    LHost := (FHostIndex + I) mod Length(ApiHosts);
    try
      LHttpResponse := AClient.Get(IconsDataUrl(ApiHosts[LHost], APrefix, ANames));
      if LHttpResponse.StatusCode = 200 then
      begin
        AJson := LHttpResponse.ContentAsString(TEncoding.UTF8);
        FHostIndex := LHost;
        Result := True;
        Exit;
      end;
      LError := Format('HTTP %d %s (%s%s.json)', [LHttpResponse.StatusCode,
        LHttpResponse.StatusText, ApiHosts[LHost], APrefix]);
    except
      on E: Exception do
        LError := Format('%s (%s%s.json)', [E.Message, ApiHosts[LHost], APrefix]);
    end;
    if AError = '' then
      AError := LError;
  end;
end;

function TIconifyApi.DownloadIcons(const ANames: TArray<string>;
  AIcons: TDictionary<string, string>): string;
var
  LHttpClient: THTTPClient;
  LPrefixes: TStringList;
  LName, LPrefix, LIconName, LNames: string;
  I, P: Integer;

  procedure DownloadPrefix(const APrefix: string);
  var
    LJson: string;
  begin
    if LNames = '' then
      Exit;
    if GetIconsData(LHttpClient, APrefix, LNames, LJson, Result) then
    begin
      if not ParseIconsData(LJson, AIcons) and (Result = '') then
        Result := Format('Invalid icon data (%s.json)', [APrefix]);
    end;
    LNames := '';
  end;

begin
  Result := '';
  LPrefixes := TStringList.Create;
  LHttpClient := THTTPClient.Create;
  try
    //Icon sets in the order they are met in ANames
    for LName in ANames do
    begin
      P := Pos(':', LName);
      if P > 1 then
      begin
        LPrefix := Copy(LName, 1, P - 1);
        if LPrefixes.IndexOf(LPrefix) < 0 then
          LPrefixes.Add(LPrefix);
      end;
    end;
    for I := 0 to LPrefixes.Count - 1 do
    begin
      LPrefix := LPrefixes[I];
      LNames := '';
      for LName in ANames do
      begin
        if Copy(LName, 1, Length(LPrefix) + 1) <> LPrefix + ':' then
          Continue;
        LIconName := Copy(LName, Length(LPrefix) + 2, MaxInt);
        if (LNames <> '') and
          (Length(LNames) + Length(LIconName) >= MaxIconsDataNamesLength) then
          DownloadPrefix(LPrefix);
        if LNames <> '' then
          LNames := LNames + ',';
        LNames := LNames + LIconName;
      end;
      DownloadPrefix(LPrefix);
    end;
  finally
    LHttpClient.Free;
    LPrefixes.Free;
  end;
end;

procedure TIconifyApi.Search(const APattern, APrefix: string;
  const AMaxIcons: Integer; AResult: TIconifySearch);
var
  LHttpClient: THTTPClient;
  LHttpResponse: IHTTPResponse;
  LJsonObject: TJSONObject;
  LJsonString: string;
  LURL: string;
begin
  LHttpClient := THTTPClient.Create;
  try
    LURL := SearchUrl(APattern, APrefix, AMaxIcons);
    LHttpResponse := LHttpClient.Get(LURL);
    if LHttpResponse.StatusCode >= 400 then
      raise TIconifyError.Create(LHttpResponse.StatusText);
    LJsonString := LHttpResponse.ContentAsString(TEncoding.UTF8);
    {$if compilerversion > 32}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString, False, True) as TJSONObject;
    {$else}
    LJsonObject := TJSONObject.ParseJSONValue(LJsonString) as TJSONObject;
    {$endif}
    try
      TJson.JsonToObject(AResult, LJsonObject);
    finally
      LJsonObject.Free;
    end;
  finally
    LHttpClient.Free;
  end;
end;

end.
