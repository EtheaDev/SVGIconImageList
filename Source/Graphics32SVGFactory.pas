{-----------------------------------------------------------------------------
 Unit Name: Graphics32SVGFactory
 Author:    Carlo Barazzetta
 Purpose:   High-level encapsuation of Svg functionality for Graphics32 Library
 History:
-----------------------------------------------------------------------------}
/// <summary>
///   ISVG implementation based on the native SVG support of the Graphics32
///   library (GR32.SVG units, by Anders Melander), included into the
///   Graphics32 folder.
/// </summary>
unit Graphics32SVGFactory;

interface

Uses
  SVGInterfaces;

resourcestring
  GRAPHICS32_ERROR_PARSING_SVG_TEXT = 'Error parsing SVG with Graphics32 Library';

// Factory Methods
function GetGraphics32SVGFactory: ISVGFactory;

implementation

Uses
  Winapi.Windows,
  System.Types,
  System.UITypes,
  System.SysUtils,
  System.Classes,
  System.Math,
  System.SyncObjs,
  GR32,              //Add this search path to use the Graphics32 engine:
  GR32.SVG.Types,    //- SVGIconImageList\Graphics32\Source
  GR32.SVG.Tree,
  GR32.SVG.Renderer;

var
  //The bitmap where the documents are rendered is shared by all of them:
  //a TBitmap32 holds two GDI objects (a bitmap and a device context) and a
  //process can have 10.000 of them at most, so a bitmap for each document
  //made the painting fail after about 5.000 documents (and kept in memory
  //the pixels of every icon painted). PaintTo uses it inside GBitmapLock
  GBitmap: TBitmap32;
  GBitmapLock: TCriticalSection;

type
  TGraphics32SVG = class(TInterfacedObject, ISVG)
  private
    FRoot: TSvgDocumentNode;
    FRenderer: TSvgRenderer;
    FSource: String;
    FWidth: Single;
    FHeight: Single;
    FFixedColor: TColor;
    FApplyFixedColorToRootOnly: Boolean;
    FGrayScale: Boolean;
    FOpacity: Single;
    //True when the colors of the nodes were changed by "FixedColor to root
    //only": the document must be parsed again before using other colors
    FRootColorApplied: Boolean;
    FRootColor: TColor;
    // property access methods
    function GetWidth: Single;
    function GetHeight: Single;
    function GetOpacity: Single;
    procedure SetOpacity(const Opacity: Single);
    function GetGrayScale: Boolean;
    procedure SetGrayScale(const IsGrayScale: Boolean);
    function GetFixedColor: TColor;
    procedure SetFixedColor(const Color: TColor);
    function GetApplyFixedColorToRootOnly: Boolean;
    procedure SetApplyFixedColorToRootOnly(Value:Boolean);
    function GetSource: string;
    procedure SetSource(const ASource: string);
    // procedures and functions
    function IsEmpty: Boolean;
    procedure Clear;
    procedure SaveToStream(Stream: TStream);
    procedure SaveToFile(const FileName: string);
    procedure LoadFromStream(Stream: TStream);
    procedure LoadFromFile(const FileName: string);
    procedure PaintTo(DC: HDC; R: TRectF; KeepAspectRatio: Boolean = True);
    procedure LoadFromSource;
    procedure SourceFromStream(Stream: TStream);
    procedure UpdateSizeInfo;
    function HasFixedColor: Boolean;
    procedure PrepareRootColor;
    procedure ApplyColorToRoot(const AColor: TColor32);
    function ImageArea(const AAspect: TSvgPreserveAspectRatio): TRect;
    procedure AdjustPixels(const AArea: TRect);
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TGraphics32SVGFactory = class(TInterfacedObject, ISVGFactory)
    function NewSvg: ISVG;
  end;

{ TGraphics32SVG }

procedure TGraphics32SVG.Clear;
begin
  SetSource('');
end;

constructor TGraphics32SVG.Create;
begin
  inherited;
  FRenderer := TSvgRenderer.Create;
  FFixedColor := TColors.SysDefault; // clDefault
  FOpacity := 1.0;
end;

destructor TGraphics32SVG.Destroy;
begin
  FRoot.Free;
  FRenderer.Free;
  inherited;
end;

procedure TGraphics32SVG.LoadFromFile(const FileName: string);
Var
  FileStream: TFileStream;
begin
  FileStream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    LoadFromStream(FileStream);
  finally
    FileStream.Free;
  end;
end;

function TGraphics32SVG.GetApplyFixedColorToRootOnly: Boolean;
begin
  Result := FApplyFixedColorToRootOnly;
end;

function TGraphics32SVG.GetFixedColor: TColor;
begin
  Result := FFixedColor;
end;

function TGraphics32SVG.GetGrayScale: Boolean;
begin
  Result := FGrayScale;
end;

function TGraphics32SVG.GetHeight: Single;
begin
  Result := FHeight;
end;

function TGraphics32SVG.GetOpacity: Single;
begin
  Result := FOpacity;
end;

function TGraphics32SVG.GetSource: string;
begin
  Result := FSource;
end;

function TGraphics32SVG.GetWidth: Single;
begin
  Result := FWidth;
end;

function TGraphics32SVG.HasFixedColor: Boolean;
begin
  Result := (FFixedColor <> TColors.SysDefault) and
    (FFixedColor <> TColors.SysNone);
end;

function TGraphics32SVG.IsEmpty: Boolean;
begin
  Result := (FRoot = nil) or (FRoot.Children.Count = 0);
end;

procedure TGraphics32SVG.UpdateSizeInfo;
var
  LViewBox: TSvgViewBox;

  function SizeOf(const ALength: TSvgLength; const AViewBoxSize: Single): Single;
  begin
    //A size in percentage (the default is 100%) is relative to the target:
    //the size of the document is the one of the viewBox
    if (ALength.UnitType = suPercent) or (ALength.UnitType = suAuto) then
      Result := 0
    else
      Result := ALength.ToPixels;
    if (Result <= 0) and LViewBox.IsValid then
      Result := AViewBoxSize;
    if Result < 0 then
      Result := 0;
  end;

begin
  FWidth := 0;
  FHeight := 0;
  if FRoot = nil then
    Exit;
  LViewBox := FRoot.ViewBox;
  FWidth := SizeOf(FRoot.Width, LViewBox.Width);
  FHeight := SizeOf(FRoot.Height, LViewBox.Height);
end;

procedure TGraphics32SVG.LoadFromSource;
var
  LError: string;
  LRoot: TSvgDocumentNode;
begin
  FreeAndNil(FRoot);
  FRootColorApplied := False;
  FWidth := 0;
  FHeight := 0;
  //An empty Source is an empty document: forget the previous one
  if FSource = '' then
    Exit;

  LError := '';
  try
    LRoot := ParseSvgXml(UTF8String(FSource), LError);
  except
    on E: Exception do
    begin
      LRoot := nil;
      LError := E.Message;
    end;
  end;
  if (LRoot = nil) or (LError <> '') then
  begin
    LRoot.Free;
    if LError <> '' then
      LError := sLineBreak + LError;
    raise ESVGException.Create(GRAPHICS32_ERROR_PARSING_SVG_TEXT + LError);
  end;
  FRoot := LRoot;
  UpdateSizeInfo;
end;

procedure TGraphics32SVG.LoadFromStream(Stream: TStream);
Var
  OldPos : Int64;
begin
  // read and save the Source
  OldPos := Stream.Position;
  SourceFromStream(Stream);
  // Restore Position
  Stream.Position := OldPos;
  // Now create the SVG from the Source just read (raises ESVGException
  // if the stream does not contain a valid SVG)
  LoadFromSource;
end;

procedure TGraphics32SVG.ApplyColorToRoot(const AColor: TColor32);
var
  LFixed: TSvgColor;

  //The colors are inherited when the nodes are created by the parser, so
  //the new color of the root is passed down to the nodes that do not
  //specify a color of their own
  procedure Apply(const ANode: TSvgNode; const AFill, AStroke: Boolean);
  var
    I: Integer;
    LFill: TSvgFill;
    LStroke: TSvgStroke;
    LChild: TSvgNode;
    LChildFill, LChildStroke: Boolean;
  begin
    if AFill then
    begin
      LFill := ANode.Fill;
      LFill.Color := LFixed;
      ANode.Fill := LFill;
    end;
    if AStroke then
    begin
      LStroke := ANode.Stroke;
      LStroke.Color := LFixed;
      ANode.Stroke := LStroke;
    end;
    if not (ANode is TSvgCustomGroupNode) then
      Exit;
    for I := 0 to TSvgCustomGroupNode(ANode).Children.Count - 1 do
    begin
      LChild := TSvgCustomGroupNode(ANode).Children[I];
      LChildFill := AFill and not (fpColor in LChild.Fill.Specified) and
        (LChild.Fill.Url = ANode.Fill.Url);
      LChildStroke := AStroke and not (spColor in LChild.Stroke.Specified) and
        (LChild.Stroke.Url = ANode.Stroke.Url);
      if LChildFill or LChildStroke then
        Apply(LChild, LChildFill, LChildStroke);
    end;
  end;

begin
  LFixed := TSvgColor.Create(AColor);
  //the color inherited by "currentColor"
  FRoot.CurrentColor := LFixed;
  //fill="none" (outline icons) must stay none, and so a stroke not defined
  Apply(FRoot,
    not FRoot.Fill.Color.IsNone and (FRoot.Fill.Url = ''),
    FRoot.Stroke.Color.IsSet and not FRoot.Stroke.Color.IsNone and
      (FRoot.Stroke.Url = ''));
end;

procedure TGraphics32SVG.PrepareRootColor;
var
  LWanted: Boolean;
begin
  LWanted := FApplyFixedColorToRootOnly and not FGrayScale and HasFixedColor;
  //The nodes hold the colors of a previous "root only" FixedColor:
  //the original ones come back by parsing the document again
  if FRootColorApplied and (not LWanted or (FRootColor <> FFixedColor)) then
    LoadFromSource;
  if LWanted and not FRootColorApplied and (FRoot <> nil) then
  begin
    ApplyColorToRoot(Color32(FFixedColor));
    FRootColorApplied := True;
    FRootColor := FFixedColor;
  end;
end;

function TGraphics32SVG.ImageArea(const AAspect: TSvgPreserveAspectRatio): TRect;
var
  LWidth, LHeight, X, Y: Integer;
  LViewBox: TSvgViewBox;
  LScale, LFitWidth, LFitHeight: Single;
  LArea: TRect;
  LPixel: PColor32;

  function IsEmpty(const AFrom: PColor32; const ACount: Integer): Boolean;
  var
    I: Integer;
    P: PColor32;
  begin
    P := AFrom;
    for I := 1 to ACount do
    begin
      if P^ <> 0 then
        Exit(False);
      Inc(P);
    end;
    Result := True;
  end;

begin
  //When the rectangle has not the proportions of the document, the image
  //centered into it leaves two empty bands, that need not be adjusted and
  //blended: the area to paint is the one of the viewBox, rounded to whole
  //pixels (idea of Anders Melander). The bands are skipped only when they
  //are really empty: a document can draw outside its viewBox
  LWidth := GBitmap.Width;
  LHeight := GBitmap.Height;
  Result := Rect(0, 0, LWidth, LHeight);
  LViewBox := FRoot.ViewBox;
  if (AAspect.Align <> saXMidYMid) or (AAspect.MeetOrSlice <> msMeet) or
    not LViewBox.IsValid or (LViewBox.Width <= 0) or (LViewBox.Height <= 0) then
    Exit;
  LScale := Min(LWidth / LViewBox.Width, LHeight / LViewBox.Height);
  LFitWidth := LViewBox.Width * LScale;
  LFitHeight := LViewBox.Height * LScale;
  LArea.Left := Max(0, Floor((LWidth - LFitWidth) / 2));
  LArea.Top := Max(0, Floor((LHeight - LFitHeight) / 2));
  LArea.Right := Min(LWidth, Ceil((LWidth + LFitWidth) / 2));
  LArea.Bottom := Min(LHeight, Ceil((LHeight + LFitHeight) / 2));
  if (LArea.Width <= 0) or (LArea.Height <= 0) or
    ((LArea.Width = LWidth) and (LArea.Height = LHeight)) then
    Exit;

  LPixel := PColor32(GBitmap.Bits);
  for Y := 0 to LHeight - 1 do
  begin
    if (Y < LArea.Top) or (Y >= LArea.Bottom) then
    begin
      if not IsEmpty(LPixel, LWidth) then
        Exit;
    end
    else
    begin
      if not IsEmpty(LPixel, LArea.Left) then
        Exit;
      X := LArea.Right;
      if not IsEmpty(PColor32(PByte(LPixel) + X * SizeOf(TColor32)), LWidth - X) then
        Exit;
    end;
    Inc(LPixel, LWidth);
  end;
  Result := LArea;
end;

procedure TGraphics32SVG.AdjustPixels(const AArea: TRect);
var
  X, Y: Integer;
  LPixel: PColor32Entry;
  LGray, LAlpha: Cardinal;
  LOpacity: Cardinal;
  LFixed: TColor32Entry;
  LUseFixed: Boolean;
begin
  //GrayScale, FixedColor and Opacity are applied to the rendered image,
  //that is then premultiplied as required by AlphaBlend
  LUseFixed := not FGrayScale and HasFixedColor and
    not FApplyFixedColorToRootOnly;
  LFixed := TColor32Entry(Color32(FFixedColor));
  LOpacity := Round(FOpacity * 255);
  for Y := AArea.Top to AArea.Bottom - 1 do
  begin
    LPixel := PColor32Entry(GBitmap.ScanLine[Y]);
    Inc(LPixel, AArea.Left);
    for X := AArea.Left to AArea.Right - 1 do
    begin
      LAlpha := LPixel.A;
      if LAlpha <> 0 then
      begin
        if FGrayScale then
        begin
          LGray := (LPixel.R * 77 + LPixel.G * 151 + LPixel.B * 28) shr 8;
          LPixel.R := LGray;
          LPixel.G := LGray;
          LPixel.B := LGray;
        end
        else if LUseFixed then
        begin
          LPixel.R := LFixed.R;
          LPixel.G := LFixed.G;
          LPixel.B := LFixed.B;
        end;
        if LOpacity <> 255 then
          LAlpha := (LAlpha * LOpacity + 127) div 255;
        if LAlpha <> 255 then
        begin
          LPixel.R := (LPixel.R * LAlpha + 127) div 255;
          LPixel.G := (LPixel.G * LAlpha + 127) div 255;
          LPixel.B := (LPixel.B * LAlpha + 127) div 255;
          LPixel.A := LAlpha;
        end;
      end
      else
        LPixel.ARGB := 0;
      Inc(LPixel);
    end;
  end;
end;

procedure TGraphics32SVG.PaintTo(DC: HDC; R: TRectF; KeepAspectRatio: Boolean);
const
  BLEND: TBlendFunction = (BlendOp: AC_SRC_OVER; BlendFlags: 0;
    SourceConstantAlpha: 255; AlphaFormat: AC_SRC_ALPHA);
var
  LWidth, LHeight: Integer;
  LAspect: TSvgPreserveAspectRatio;
  LArea: TRect;
begin
  LWidth := Round(R.Width);
  LHeight := Round(R.Height);
  if (LWidth <= 0) or (LHeight <= 0) then
    Exit;

  PrepareRootColor;
  if IsEmpty then
    Exit;

  GBitmapLock.Enter;
  try
    if GBitmap = nil then
      GBitmap := TBitmap32.Create;
    GBitmap.SetSize(LWidth, LHeight);
    GBitmap.Clear(0);

    //Without KeepAspectRatio the image fills the whole rectangle; with it
    //the document is scaled and aligned as its preserveAspectRatio says
    //(xMidYMid meet by default). A document that says "none" (e.g. the
    //playing cards) is centered: KeepAspectRatio wins, as for the other engines
    LAspect := FRoot.PreserveAspectRatio;
    if not KeepAspectRatio then
      LAspect.Align := saNone
    else if LAspect.Align = saNone then
      LAspect := TSvgPreserveAspectRatio.Default;
    FRenderer.OverridePreserveAspectRatio := True;
    FRenderer.PreserveAspectRatioOverride := LAspect;
    FRenderer.RenderDocument(GBitmap, FRoot, FloatRect(0, 0, LWidth, LHeight));

    LArea := ImageArea(LAspect);
    AdjustPixels(LArea);

    Winapi.Windows.AlphaBlend(DC, Round(R.Left) + LArea.Left, Round(R.Top) + LArea.Top,
      LArea.Width, LArea.Height, GBitmap.Handle, LArea.Left, LArea.Top,
      LArea.Width, LArea.Height, BLEND);
  finally
    GBitmapLock.Leave;
  end;
end;

procedure TGraphics32SVG.SaveToFile(const FileName: string);
Var
  FileStream: TFileStream;
begin
  FileStream := TFileStream.Create(FileName, fmCreate or fmOpenWrite);
  try
    SaveToStream(FileStream);
  finally
    FileStream.Free;
  end;
end;

procedure TGraphics32SVG.SaveToStream(Stream: TStream);
var
  Buffer: TBytes;
begin
  Buffer := TEncoding.UTF8.GetBytes(FSource);
  Stream.WriteBuffer(Buffer, Length(Buffer))
end;

procedure TGraphics32SVG.SetApplyFixedColorToRootOnly(Value: Boolean);
begin
  //The colors of the nodes are aligned by PrepareRootColor before painting
  FApplyFixedColorToRootOnly := Value;
end;

procedure TGraphics32SVG.SetFixedColor(const Color: TColor);
begin
  if Color = FFixedColor then Exit;
  if Color < 0  then
    FFixedColor := GetSysColor(Color and $000000FF)
  else
    FFixedColor := Color;
  FGrayScale := False;
end;

procedure TGraphics32SVG.SetGrayScale(const IsGrayScale: Boolean);
begin
  if IsGrayScale = FGrayScale then Exit;
  FGrayScale := IsGrayScale;
  FFixedColor := TColors.SysDefault;
end;

procedure TGraphics32SVG.SetOpacity(const Opacity: Single);
begin
  FOpacity := EnsureRange(Opacity, 0, 1);
end;

procedure TGraphics32SVG.SetSource(const ASource: string);
begin
  if FSource <> ASource then
  begin
    FSource := ASource;
    LoadFromSource;
  end;
end;

procedure TGraphics32SVG.SourceFromStream(Stream: TStream);
var
  LStream: TStringStream;
begin
  LStream := TStringStream.Create('', TEncoding.UTF8);
  try
    Stream.Position := 0;
    LStream.LoadFromStream(Stream);
    FSource := LStream.DataString;
  finally
    LStream.Free;
  end;
end;

{ TGraphics32SVGFactory }

function TGraphics32SVGFactory.NewSvg: ISVG;
begin
  Result := TGraphics32SVG.Create;
end;

// Factory methods
function GetGraphics32SVGFactory: ISVGFactory;
begin
  Result := TGraphics32SVGFactory.Create;
end;

initialization
  GBitmapLock := TCriticalSection.Create;

finalization
  FreeAndNil(GBitmap);
  FreeAndNil(GBitmapLock);

end.
