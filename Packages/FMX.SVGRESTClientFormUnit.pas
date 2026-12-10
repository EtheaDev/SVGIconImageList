{******************************************************************************}
{                                                                              }
{       SVG Icon ImageList: An extended ImageList for Delphi/VLC+FMX           }
{       to simplify use of Icons (resize, opacity and more...)                 }
{                                                                              }
{       Copyright (c) 2019-2026 (Ethea S.r.l.)                                 }
{       Author: Carlo Barazzetta                                               }
{                                                                              }
{       https://github.com/EtheaDev/SVGIconImageList                           }
{                                                                              }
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
unit FMX.SVGRESTClientFormUnit;

interface

{$INCLUDE ..\Source\SVGIconImageList.inc}

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Dialogs, FMX.EditBox,
  FMX.SpinBox, FMX.StdCtrls, FMX.Edit, FMX.Controls.Presentation, FMX.Layouts,
  FMX.ListBox, FMX.SVGIconImageList, Browser.IconifyApi;

type
  TSVGRESTClientSearchForm = class(TForm)
    ItemGroupBox: TGroupBox;
    IconControlsPanel: TPanel;
    SearchEdit: TEdit;
    OpacityLabel: TLabel;
    MaxIconsEdit: TSpinBox;
    SearchGroupBox: TGroupBox;
    SearchButton: TButton;
    BottomPanel: TPanel;
    OKButton: TButton;
    CancelButton: TButton;
    HelpButton: TButton;
    SearchView: TListBox;
    SplitterView: TSplitter;
    SelectedGroupBox: TGroupBox;
    SelectedView: TListBox;
    RemovePrefixCheckBox: TCheckBox;
    TrackBar: TTrackBar;
    CollectionsCombo: TComboBox;
    procedure SearchButtonClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure SearchViewDblClick(Sender: TObject);
    procedure SelectedViewDblClick(Sender: TObject);
    procedure HelpButtonClick(Sender: TObject);
    procedure TrackBarTracking(Sender: TObject);
    procedure CollectionsComboKeyDown(Sender: TObject; var Key: Word;
      var KeyChar: Char; Shift: TShiftState);
    procedure CollectionsComboChange(Sender: TObject);
    procedure SearchEditTyping(Sender: TObject);
  private
    FIconify: TIconifyApi;
    FSearchList, FSelectedList: TSVGIconImageList;
    FIconsSize: Integer;
    FSingleIcon: Boolean;
    FSingleSVGText: string;
    FCollections: TIconifyCollections;
    procedure AddImagesToSource(const ASourceList: TSVGIconImageList);
    procedure UpdateGUI;
    procedure SetIconsSize(const AValue: Integer);
    procedure SetSingleIcon(const AValue: Boolean);
    procedure LoadCollections;
    function GetIconList: TArray<string>;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property IconsSize: Integer read FIconsSize write SetIconsSize;
    property SingleIcon: Boolean read FSingleIcon write SetSingleIcon;
  end;

function SearchSVGIconsFromWeb(var AImageList: TSVGIconImageList): Boolean;

function SearchSVGIconFromWeb(out ASVGText: string;
  const AIconSize: Integer): Boolean;

implementation

{$R *.fmx}

uses
  FMX.ImageSVG
  , System.Generics.Collections
  {$IFDEF FMX_Image32_SVGEngine}
  , Img32.SVG.Core
  {$ENDIF}
  , FMX.SVGIconsUtils
  , FMX.Design.Utils
  {$IFDEF MSWINDOWS}
  , Winapi.shellApi
  , Winapi.Windows
  {$ENDIF}
  ;

resourcestring
  ICONS_NOT_DOWNLOADED = 'Downloaded %d of %d icons.'+sLineBreak+'%s';

var
  SearchSavedBounds: TRect = (Left: 0; Top: 0; Right: 0; Bottom: 0);
  paSelectedGroupWidth: Integer;
  MaxIcons: Integer;


function SearchSVGIconFromWeb(out ASVGText: string;
  const AIconSize: Integer): Boolean;
var
  LForm: TSVGRESTClientSearchForm;
begin
  LForm := TSVGRESTClientSearchForm.Create(nil);
  try
    LForm.SingleIcon := True;
    LForm.IconsSize := AIconSize;
    if paSelectedGroupWidth <> 0 then
      LForm.SearchGroupBox.Width := paSelectedGroupWidth;
    if MaxIcons <> 0 then
      LForm.MaxIconsEdit.Value := MaxIcons;
    Result := LForm.ShowModal = mrOk;
      SearchSavedBounds := LForm.Bounds;
    MaxIcons := Round(LForm.MaxIconsEdit.Value);
    if Result then
      ASVGText := LForm.FSingleSVGText;
  finally
    LForm.Free;
  end;
end;

function SearchSVGIconsFromWeb(var AImageList: TSVGIconImageList): Boolean;
var
  LForm: TSVGRESTClientSearchForm;
begin
  LForm := TSVGRESTClientSearchForm.Create(nil);
  try
    //Screen.Cursor := crHourglass;
    try
      UpdateSVGIconListView(LForm.SearchView);
      if LForm.SearchView.Items.Count > 0 then
        LForm.SearchView.ItemIndex := 0;
    finally
      //Screen.Cursor := crDefault;
    end;
    if paSelectedGroupWidth <> 0 then
      LForm.SearchGroupBox.Width := paSelectedGroupWidth;
    if MaxIcons <> 0 then
      LForm.MaxIconsEdit.Value := MaxIcons;
    Result := LForm.ShowModal = mrOk;
    if Result then
        LForm.AddImagesToSource(AImageList);
    SearchSavedBounds := LForm.Bounds;
    paSelectedGroupWidth := Round(LForm.SelectedGroupBox.Size.Width);
    MaxIcons := Round(LForm.MaxIconsEdit.Value);
  finally
    LForm.Free;
  end;
end;

{ TSVGRESTClientSearchForm }

procedure TSVGRESTClientSearchForm.UpdateGUI;
begin
  OKButton.Enabled := Assigned(FSelectedList) and (FSelectedList.Count > 0);
  SearchView.ItemHeight := FIconsSize;
  SearchButton.Enabled := (SearchEdit.Text <> '') or (CollectionsCombo.ItemIndex > 0);
end;

procedure TSVGRESTClientSearchForm.AddImagesToSource(
  const ASourceList: TSVGIconImageList);
var
  LItem: TSVGIconSourceItem;
  I: Integer;
begin
  for I := 0 to FSelectedList.Source.Count -1 do
  begin
    LItem := FSelectedList.GetIcon(I);
    ASourceList.AddIcon(LItem.SVGText, LItem.Name);
  end;
end;

function TSVGRESTClientSearchForm.GetIconList: TArray<string>;
var
  LSearch: TIconifySearch;
  LCollectionIcons: TIconifyCollectionIcons;
  LPrefix: string;
begin
  Result := [];
  LPrefix := '';
  if CollectionsCombo.ItemIndex > 0 then
    LPrefix := FCollections[CollectionsCombo.ItemIndex - 1].Prefix;

  if SearchEdit.Text <> '' then
  begin
    LSearch := TIconifySearch.Create;
    try
      FIconify.Search(SearchEdit.Text, LPrefix, Round(MaxIconsEdit.Value), LSearch);
      Result := LSearch.Icons;
    finally
      LSearch.Free;
    end;
  end
  else if CollectionsCombo.ItemIndex > 0 then
  begin
    LCollectionIcons := TIconifyCollectionIcons.Create;
    try
      FIconify.Collection(LPrefix, LCollectionIcons);
      Result := LCollectionIcons.Icons;
    finally
      LCollectionIcons.Free;
    end;
  end
end;

procedure TSVGRESTClientSearchForm.SearchButtonClick(Sender: TObject);
var
  LName: string;
  LSvgString: string;
  LCount: Integer;
  LIcons: TArray<string>;
  LSvgIcons: TDictionary<string, string>;
  LError: string;
begin
  LCount := 0;
  LError := '';
  SearchButton.Cursor := crHourGlass;
  try
    FSearchList.ClearIcons;
    LIcons := GetIconList();
    //A search returns at least 32 icons, a collection all of its icons
    if Length(LIcons) > Round(MaxIconsEdit.Value) then
      SetLength(LIcons, Round(MaxIconsEdit.Value));

    LSvgIcons := TDictionary<string, string>.Create;
    try
      //One request for each icon set, not for each icon: the API stops a
      //burst of single downloads after a few tens of icons (HTTP 429)
      LError := FIconify.DownloadIcons(LIcons, LSvgIcons);
      for LName in LIcons do
      begin
        if not LSvgIcons.TryGetValue(LName, LSvgString) then
          Continue;
        FSearchList.AddIcon(LSvgString, LName);
        Inc(LCount);
      end;
    finally
      LSvgIcons.Free;
    end;
    UpdateSVGIconListView(SearchView);
  finally
    SearchButton.Cursor := crDefault;
  end;
  //The icons downloaded are shown anyway
  if LError <> '' then
    ShowMessage(Format(ICONS_NOT_DOWNLOADED, [LCount, Length(LIcons), LError]));
end;

procedure TSVGRESTClientSearchForm.SearchEditTyping(Sender: TObject);
begin
  UpdateGUI;
end;

procedure TSVGRESTClientSearchForm.CollectionsComboChange(Sender: TObject);
begin
  UpdateGUI;
end;

procedure TSVGRESTClientSearchForm.CollectionsComboKeyDown(Sender: TObject;
  var Key: Word; var KeyChar: Char; Shift: TShiftState);
begin
  if (key = VK_BACK) or (key = VK_DELETE) then
    CollectionsCombo.ItemIndex := 0;
end;

constructor TSVGRESTClientSearchForm.Create(AOwner: TComponent);
begin
  inherited;
  FIconify := TIconifyApi.Create;
  FIconsSize := 48;
  FCollections := TIconifyCollections.Create;

  LoadCollections;
end;

destructor TSVGRESTClientSearchForm.Destroy;
begin
  FIconify.Free;
  FCollections.Free;
  inherited;
end;

procedure TSVGRESTClientSearchForm.FormCreate(Sender: TObject);
begin
  UpdateFormStyleFromIDE(Self);
  {$IFDEF D11+}
  Constraints.MinHeight := 500;
  Constraints.MinWidth := 700;
  {$ENDIF}
  FSearchList := TSVGIconImageList.Create(nil);
  FSelectedList := TSVGIconImageList.Create(nil);
  FIconsSize := 48;
  MaxIconsEdit.Value := 100;
  SearchView.Images := FSearchList;
  SelectedView.Images := FSelectedList;
  Caption := Format(Caption, [SVGIconImageListVersion]);
  UpdateGUI;
end;

procedure TSVGRESTClientSearchForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FSearchList);
  FreeAndNil(FSelectedList);
end;

procedure TSVGRESTClientSearchForm.HelpButtonClick(Sender: TObject);
begin
  {$IFDEF MSWINDOWS}
  ShellExecute(0, 'open',
    PChar('https://ethea.it/docs/svgiconimagelist/RESTAPISearch.html'), nil, nil,
    SW_SHOWNORMAL)
  {$ENDIF}
end;

procedure TSVGRESTClientSearchForm.LoadCollections;
var
  LCollection: TIconifyCollection;
begin
  if FCollections.Count = 0 then
  begin
    FCollections.Clear;
    CollectionsCombo.Clear;
    FIconify.Collections(FCollections);
    CollectionsCombo.Items.Add('(All collections)');
    for LCollection in FCollections do
      CollectionsCombo.Items.Add(LCollection.Name);
    CollectionsCombo.ItemIndex := 0;
  end;
end;


procedure TSVGRESTClientSearchForm.SearchViewDblClick(Sender: TObject);
var
  LItem: TSVGIconSourceItem;
  LName: string;
  LPos: Integer;
begin
  LItem := FSearchList.GetIcon(SearchView.ItemIndex);
  LName := LItem.Name;
  if RemovePrefixCheckBox.IsChecked then
  begin
    LPos := Pos(':', LName);
    if LPos > 0 then
      LName := Copy(LName, LPos+1, MaxInt);
  end;
  FSelectedList.AddIcon(LItem.SVGText, LName);
  UpdateSVGIconListView(SelectedView);
  UpdateGUI;
end;

procedure TSVGRESTClientSearchForm.SelectedViewDblClick(Sender: TObject);
begin
  //Delete selected Icon
  FSelectedList.DeleteIcon(SelectedView.ItemIndex);
  UpdateSVGIconListView(SelectedView);
  UpdateGUI;
end;

procedure TSVGRESTClientSearchForm.SetIconsSize(const AValue: Integer);
begin
  if FIconsSize <> AValue then
  begin
    FIconsSize := AValue;
    FSearchList.Size := FIconsSize;
    FSelectedList.Size := FIconsSize;
    if TrackBar.Value <> FIconsSize then
      TrackBar.Value := FIconsSize;
    UpdateGUI;
  end;
end;

procedure TSVGRESTClientSearchForm.SetSingleIcon(const AValue: Boolean);
begin
  FSingleIcon := AValue;
  SelectedGroupBox.Visible := not FSingleIcon;
  SearchView.MultiSelect := not FSingleIcon;
end;

procedure TSVGRESTClientSearchForm.TrackBarTracking(Sender: TObject);
begin
  IconsSize := Round(TrackBar.Value);
end;

end.
