unit Graphics32SVGFactory;

(* ***** BEGIN LICENSE BLOCK *****
 * Version: MPL 1.1 or LGPL 2.1 with linking exception
 *
 * The contents of this file are subject to the Mozilla Public License Version
 * 1.1 (the "License"); you may not use this file except in compliance with
 * the License. You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/
 *
 * Software distributed under the License is distributed on an "AS IS" basis,
 * WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License
 * for the specific language governing rights and limitations under the
 * License.
 *
 * Alternatively, the contents of this file may be used under the terms of the
 * Free Pascal modified version of the GNU Lesser General Public License
 * Version 2.1 (the "FPC modified LGPL License"), in which case the provisions
 * of this license are applicable instead of those above.
 * Please see the file LICENSE.txt for additional information concerning this
 * license.
 *
 * The Original Code is Graphics32 adapter for SVGIconImageList
 *
 * The Initial Developer of the Original Code is
 * Anders Melander <anders@melander.dk>
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * ***** END LICENSE BLOCK ***** *)

interface

{$include GR32.inc}

{$define USE_ALPHABLEND}

uses
  SVGInterfaces;

function GetGraphics32SVGFactory: ISVGFactory;


//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

implementation

uses
  System.Classes,
  System.UITypes,
  System.Types,
  System.SysUtils,
  System.Math,
  Winapi.Windows,
  GR32,
  GR32_Blend,
  GR32_Backends_Generic,
  GR32_LowLevel,
  GR32_Filters,
  GR32.SVG,
  GR32.SVG.Types,
  GR32.SVG.Renderer;

//------------------------------------------------------------------------------
//
//      TGraphics32SVG
//
//------------------------------------------------------------------------------
// Implements the ISVG interface
//------------------------------------------------------------------------------
type
  TGraphics32SVG = class(TInterfacedObject, ISVG)
  private
    FDocument: TSvgDocument;
    FRenderer: TSvgRenderer;
    FBitmap: TBitmap32;
{$if not defined(USE_ALPHABLEND)}
    FBackground: TBitmap32;
{$ifend}
    FSource: string;
    FClearDeferred: boolean;
    FFixedColor: TColor;
    FApplyFixedColorToRootOnly: Boolean;
    FGrayScale: Boolean;
    FOpacity: Single;
    FTransparent: boolean;
  private
    procedure Finalize;
  private
    // ISVG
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

    function IsEmpty: Boolean;
    procedure Clear;
    procedure SaveToStream(Stream: TStream);
    procedure SaveToFile(const FileName: string);
    procedure LoadFromStream(Stream: TStream);
    procedure LoadFromFile(const FileName: string);
    procedure PaintTo(DC: HDC; R: TRectF; KeepAspectRatio: Boolean = True);
  public
    constructor Create;
    destructor Destroy; override;
  end;

//------------------------------------------------------------------------------

constructor TGraphics32SVG.Create;
begin
  inherited;
  FBitmap := TBitmap32.Create;
  FBitmap.DrawMode := dmBlend;
  FBitmap.CombineMode := cmBlend;
  FDocument := TSvgDocument.Create;
  FRenderer := TSvgRenderer.Create;
  FFixedColor := TColors.SysDefault;
  FOpacity := 1.0;
  FTransparent := True;
end;

destructor TGraphics32SVG.Destroy;
begin
  Finalize;
  FDocument.Free;
  FBitmap.Free;
{$if not defined(USE_ALPHABLEND)}
  FBackground.Free;
{$ifend}
  FRenderer.Free;
  inherited;
end;

//------------------------------------------------------------------------------

procedure TGraphics32SVG.Clear;
begin
  Finalize;
  FSource := '';
end;

procedure TGraphics32SVG.Finalize;
begin
  FClearDeferred := False;
  FDocument.Clear;
end;

procedure TGraphics32SVG.LoadFromFile(const FileName: string);
begin
  Finalize;
  FDocument.LoadFromFile(FileName);
end;

function TGraphics32SVG.GetApplyFixedColorToRootOnly: Boolean;
begin
  Result := False;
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
  Result := FDocument.Height.ToPixels;
end;

function TGraphics32SVG.GetOpacity: Single;
begin
  Result := FOpacity;
end;

function TGraphics32SVG.GetSource: string;
begin
  if (FClearDeferred) then
    Result := ''
  else
    Result := FSource;
end;

function TGraphics32SVG.GetWidth: Single;
begin
  Result := FDocument.Width.ToPixels;
end;

function TGraphics32SVG.IsEmpty: Boolean;
begin
  Result := (FDocument.Root = nil) or (FDocument.Root.Children.Count = 0) or (FClearDeferred);
end;

procedure TGraphics32SVG.LoadFromStream(Stream: TStream);
begin
  Finalize;
  FDocument.LoadFromStream(Stream);
end;

procedure TGraphics32SVG.PaintTo(DC: HDC; R: TRectF; KeepAspectRatio: Boolean);
var
  DestRect: TRect;
  SvgW, SvgH, Scale: Single;
  FitW, FitH: Integer;
{$if defined(USE_ALPHABLEND)}
  BlendFunc: TBlendFunction;
{$ifend}
const
  AspectNone: TSvgPreserveAspectRatio = (Align: saNone; MeetOrSlice: msMeet);
begin
  if IsEmpty then
    Exit;

  DestRect := MakeRect(r);
  if (DestRect.Width <= 0) or (DestRect.Height <= 0) then
    Exit;

  // When keeping aspect ratio with default centered "meet" alignment, shrink
  // the offscreen bitmap to the fitted SVG dimensions so we don't allocate,
  // clear, grayscale, premultiply, or AlphaBlend empty letterboxing pixels.
  if KeepAspectRatio and
     (FDocument.Root.PreserveAspectRatio.Align = saXMidYMid) and
     (FDocument.Root.PreserveAspectRatio.MeetOrSlice = msMeet) then
  begin
    if FDocument.Root.ViewBox.IsValid then
    begin
      SvgW := FDocument.Root.ViewBox.Width;
      SvgH := FDocument.Root.ViewBox.Height;
    end else
    begin
      SvgW := FDocument.Width.ToPixels;
      SvgH := FDocument.Height.ToPixels;
    end;

    if (SvgW > 0) and (SvgH > 0) then
    begin
      Scale := Min(DestRect.Width / SvgW, DestRect.Height / SvgH);
      FitW := Max(1, Round(SvgW * Scale));
      FitH := Max(1, Round(SvgH * Scale));
      if (FitW < DestRect.Width) or (FitH < DestRect.Height) then
      begin
        DestRect.Left := DestRect.Left + (DestRect.Width - FitW) div 2;
        DestRect.Top := DestRect.Top + (DestRect.Height - FitH) div 2;
        DestRect.Right := DestRect.Left + FitW;
        DestRect.Bottom := DestRect.Top + FitH;
      end;
    end;
  end;

  if (DestRect.Width <= 0) or (DestRect.Height <= 0) then
    Exit;

  FBitmap.SetSize(DestRect.Width, DestRect.Height);

  if (KeepAspectRatio) then
    FRenderer.OverridePreserveAspectRatio := False
  else
  begin
    FRenderer.OverridePreserveAspectRatio := True;
    FRenderer.PreserveAspectRatioOverride := AspectNone;
  end;

  FRenderer.RenderDocument(FBitmap, FDocument.Root);

  if FGrayScale then
    ColorToGrayscale(FBitmap, True);

{$if not defined(USE_ALPHABLEND)}
  FBitmap.MasterAlpha := Round(255 * FOpacity);
{$ifend}

  if FTransparent then
  begin
    (*
    ** Transparency:
    **
    ** Normally we would implement transparency by:
    **   1. BitBlt from the target DC to a bitmap.
    **   2. Draw on the bitmap.
    **   3. BitBlt the bitmap to the target DC.
    **
    ** However, when the target DC is a screen DC, #1 actually reads pixels
    ** back from the DWM screen DC, which stalls the compositor and incurs
    ** an enormous performance penalty.
    **
    ** In order to avoid this, we instead:
    **   1. Draw onto a bitmap.
    **   2. Premultiply the bitmap.
    **   3. Use the AlphaBlend API to draw directly onto the DWM compositor
    **      backbuffer.
    *)
{$if defined(USE_ALPHABLEND)}

    PremultiplyMem(PColor32(FBitmap.Bits), FBitmap.PixelCount);

    BlendFunc.BlendOp := AC_SRC_OVER;
    BlendFunc.BlendFlags := 0;
    BlendFunc.SourceConstantAlpha := Round(255 * FOpacity);
    BlendFunc.AlphaFormat := AC_SRC_ALPHA;

    Winapi.Windows.AlphaBlend(DC, DestRect.Left, DestRect.Top, DestRect.Width, DestRect.Height,
      FBitmap.Handle, 0, 0, FBitmap.Width, FBitmap.Height, BlendFunc);

{$else}

    // TODO : When FGrayScale=False and FOpacity=1.0, we could optimize this by
    //        rendering the svg directly onto the background buffer.

    if (FBackground = nil) then
      FBackground := TBitmap32.Create;

    FBackground.SetSize(DestRect.Width, DestRect.Height, False);

    // Copy from destination to FBackground buffer
    if (not BitBlt(FBackground.Handle, 0, 0, DestRect.Width, DestRect.Height, DC, DestRect.Left, DestRect.Top, SRCCOPY)) then
      RaiseLastOSError;

    // Blend onto FBackground buffer
    FBitmap.DrawTo(FBackground);

    // Draw FBackground buffer to destination
    BitBlt(DC, DestRect.Left, DestRect.Top, DestRect.Width, DestRect.Height, FBackground.Handle, 0, 0, SRCCOPY);

{$ifend}
  end else
    FBitmap.DrawTo(DC, DestRect, FBitmap.BoundsRect);
end;

procedure TGraphics32SVG.SaveToFile(const FileName: string);
begin
end;

procedure TGraphics32SVG.SaveToStream(Stream: TStream);
begin
end;

procedure TGraphics32SVG.SetApplyFixedColorToRootOnly(Value: Boolean);
begin
  if FApplyFixedColorToRootOnly <> Value then
    FApplyFixedColorToRootOnly := Value;
end;

procedure TGraphics32SVG.SetFixedColor(const Color: TColor);
begin
  if Color = FFixedColor then
    Exit;

  FFixedColor := Color;
  if (Color = TColors.SysDefault) then
    FRenderer.ClearThemeColors
  else
    FRenderer.CurrentColor32 := Color32(Color);

  FGrayScale := False;
end;

procedure TGraphics32SVG.SetGrayScale(const IsGrayScale: Boolean);
begin
  if IsGrayScale = FGrayScale then
    Exit;
  FGrayScale := IsGrayScale;
  FFixedColor := TColors.SysDefault;
end;

procedure TGraphics32SVG.SetOpacity(const Opacity: Single);
begin
  FOpacity := Constrain(Opacity, 0.0, 1.0);
end;

procedure TGraphics32SVG.SetSource(const ASource: string);
begin
  if (FSource = ASource) then
    exit;

  if (ASource = '') then
  begin
    FClearDeferred := True;
    exit;
  end;

  Finalize;
  FSource := ASource;
  FDocument.LoadFromText(FSource);
end;

//------------------------------------------------------------------------------
//
//      TGraphics32SVGFactory
//
//------------------------------------------------------------------------------
type
  TGraphics32SVGFactory = class(TInterfacedObject, ISVGFactory)
    function NewSvg: ISVG;
  end;

function TGraphics32SVGFactory.NewSvg: ISVG;
begin
  Result := TGraphics32SVG.Create;
end;

//------------------------------------------------------------------------------
//
//      GetGraphics32SVGFactory
//
//------------------------------------------------------------------------------
function GetGraphics32SVGFactory: ISVGFactory;
begin
  Result := TGraphics32SVGFactory.Create;
end;

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

end.
