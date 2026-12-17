{******************************************************************************}
{                                                                              }
{       BenchmarkConsole: speed of the SVG engines of SVGIconImageList,        }
{       measured without any GUI                                               }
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
program BenchmarkConsole;

{$APPTYPE CONSOLE}

{
  Usage:
    BenchmarkConsole <file.svg | folder> [-loops N] [-size N[,N...]] [-runs N] [-engines list] [-isolated]

    <file.svg | folder>  one SVG file, or a folder: every *.svg in it is used
    -loops N             how many times every file is loaded and drawn (default 50)
    -size N[,N...]       side in pixels of the square the SVG is drawn into (default 128):
                         with a list (e.g. 16,24,32,48) the benchmark is repeated for every size
    -runs N              the measure is repeated N times and the best time of every
                         step is kept, to reduce the noise of the system (default 3)
    -engines list        comma separated list of the engines to measure, among
                         Image32, Graphics32, Skia, Direct2D, SVGMagic (default: all)
    -isolated            every engine is measured in a process of its own (the program
                         starts itself once for every engine), so that an engine cannot
                         influence the times of the ones measured after it, through the
                         memory it leaves fragmented or the threads it starts
                         (suggested by Anders Melander)

  For every engine the steps are the ones of the ISVG interface, timed with a
  high resolution timer:
    Load   a new ISVG is created and its Source is set (the SVG is parsed)
    Draw   PaintTo on a 32 bit memory bitmap
    Gray   GrayScale is set to True, followed by a second Draw
    Fixed  FixedColor is set, followed by a third Draw
  Nothing is shown on screen while measuring, so the times do not depend on
  the refresh of a window. The Skia engine needs sk4d.dll next to the program.
}

uses
  Winapi.Windows,
  Winapi.ActiveX,
  System.SysUtils,
  System.Classes,
  System.Types,
  System.UITypes,
  System.IOUtils,
  System.StrUtils,
  System.Diagnostics,
  System.Generics.Collections,
  Vcl.Graphics,
  SVGInterfaces,
  Image32SVGFactory,
  Graphics32SVGFactory,
  {$IFDEF SKIA}SkiaSVGFactory,{$ENDIF}
  D2DSVGFactory,
  SVGMagicFactory;

type
  TEngine = record
    Name: string;
    Factory: ISVGFactory;
  end;

  TStep = (stLoad, stDraw, stGray, stDrawGray, stFixed, stDrawFixed);

const
  STEP_TITLES: array[TStep] of string = ('Load', 'Draw', 'Gray', 'Draw', 'Fixed', 'Draw');
  NAME_WIDTH = 12;
  COL_WIDTH = 9;

var
  GLoops: Integer = 50;
  GSize: Integer = 128;
  GRuns: Integer = 3;
  GSizes: TArray<Integer>;
  GEngineFilter: string = '';
  GIsolated: Boolean = False;
  //internal: the process started by -isolated writes only the line of its engine
  GRowOnly: Boolean = False;
  GSources: TList<string>;
  GFileCount: Integer;

function Engines: TArray<TEngine>;

  procedure Add(const AName: string; const AFactory: ISVGFactory);
  var
    LFilter: string;
  begin
    LFilter := ',' + LowerCase(GEngineFilter) + ',';
    if (GEngineFilter <> '') and (Pos(',' + LowerCase(AName) + ',', LFilter) = 0) then
      Exit;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)].Name := AName;
    Result[High(Result)].Factory := AFactory;
  end;

begin
  Result := nil;
  Add('Image32', GetImage32SVGFactory);
  Add('Graphics32', GetGraphics32SVGFactory);
  {$IFDEF SKIA}
  Add('Skia', GetSkiaSVGFactory);
  {$ENDIF}
  if WinSvgSupported then
    Add('Direct2D', GetD2DSVGFactory);
  Add('SVGMagic', GetSVGMagicFactory);
end;

procedure LoadSources(const APath: string);
var
  LFile: string;
begin
  if TDirectory.Exists(APath) then
  begin
    for LFile in TDirectory.GetFiles(APath, '*.svg') do
      GSources.Add(TFile.ReadAllText(LFile, TEncoding.UTF8));
  end
  else if TFile.Exists(APath) then
    GSources.Add(TFile.ReadAllText(APath, TEncoding.UTF8))
  else
    raise Exception.CreateFmt('File or folder not found: %s', [APath]);
  if GSources.Count = 0 then
    raise Exception.CreateFmt('No SVG files in %s', [APath]);
  GFileCount := GSources.Count;
end;

procedure Measure(const AEngine: TEngine);
var
  LTimes: array[TStep] of Int64;
  LItems: TList<ISVG>;
  LBitmap: TBitmap;
  LRect: TRectF;
  LErrors: Integer;
  LStep: TStep;
  LLine: string;
  LTotal: Int64;
  LDrawAll: TProc;
  LRun: Integer;

  procedure Timed(const AStep: TStep; const AProc: TProc);
  var
    LWatch: TStopwatch;
    LElapsed: Int64;
  begin
    LWatch := TStopwatch.StartNew;
    AProc;
    LElapsed := LWatch.ElapsedTicks;
    if (LRun = 1) or (LElapsed < LTimes[AStep]) then
      LTimes[AStep] := LElapsed;
  end;

begin
  LErrors := 0;
  LDrawAll :=
    procedure
    var
      I: Integer;
    begin
      for I := 0 to LItems.Count - 1 do
        try
          LItems[I].PaintTo(LBitmap.Canvas.Handle, LRect, True);
        except
          Inc(LErrors);
        end;
      //the drawing commands still queued by GDI belong to this step
      GdiFlush;
    end;
  LRect := TRectF.Create(0, 0, GSize, GSize);
  LItems := TList<ISVG>.Create;
  LBitmap := TBitmap.Create;
  try
    LBitmap.PixelFormat := pf32bit;
    LBitmap.SetSize(GSize, GSize);
    LBitmap.Canvas.Brush.Color := TColors.White;
    LBitmap.Canvas.FillRect(Rect(0, 0, GSize, GSize));

    for LRun := 1 to GRuns do
    begin
      LItems.Clear;
      LErrors := 0;
      Timed(stLoad,
        procedure
        var
          I, J: Integer;
          LSvg: ISVG;
        begin
          for I := 1 to GLoops do
            for J := 0 to GSources.Count - 1 do
              try
                LSvg := AEngine.Factory.NewSvg;
                LSvg.Source := GSources[J];
                LItems.Add(LSvg);
              except
                Inc(LErrors);
              end;
        end);
      Timed(stDraw, LDrawAll);
      Timed(stGray,
        procedure
        var
          I: Integer;
        begin
          for I := 0 to LItems.Count - 1 do
            LItems[I].GrayScale := True;
        end);
      Timed(stDrawGray, LDrawAll);
      Timed(stFixed,
        procedure
        var
          I: Integer;
        begin
          for I := 0 to LItems.Count - 1 do
            LItems[I].FixedColor := TColors.Lime;
        end);
      Timed(stDrawFixed, LDrawAll);
    end;

    LLine := Format('%-*s', [NAME_WIDTH, AEngine.Name]);
    LTotal := 0;
    for LStep := Low(TStep) to High(TStep) do
    begin
      LLine := LLine + Format(' |%*.1f', [COL_WIDTH - 2, LTimes[LStep] / TStopwatch.Frequency * 1000]);
      Inc(LTotal, LTimes[LStep]);
    end;
    LLine := LLine + Format(' |%*.1f', [COL_WIDTH - 2, LTotal / TStopwatch.Frequency * 1000]);
    if LErrors > 0 then
      LLine := LLine + Format('  (%d errors)', [LErrors]);
    Writeln(LLine);
  finally
    LItems.Free;
    LBitmap.Free;
  end;
end;

procedure ParseParams(out APath: string);
var
  I: Integer;
  LParam, LSize: string;
begin
  APath := '';
  GSizes := [128];
  I := 1;
  while I <= ParamCount do
  begin
    LParam := ParamStr(I);
    if SameText(LParam, '-loops') then
    begin
      Inc(I);
      GLoops := StrToInt(ParamStr(I));
    end
    else if SameText(LParam, '-size') then
    begin
      Inc(I);
      GSizes := nil;
      for LSize in ParamStr(I).Split([',']) do
      begin
        SetLength(GSizes, Length(GSizes) + 1);
        GSizes[High(GSizes)] := StrToInt(Trim(LSize));
        if GSizes[High(GSizes)] < 1 then
          raise Exception.Create('-size must be greater than zero');
      end;
    end
    else if SameText(LParam, '-runs') then
    begin
      Inc(I);
      GRuns := StrToInt(ParamStr(I));
    end
    else if SameText(LParam, '-engines') then
    begin
      Inc(I);
      GEngineFilter := ParamStr(I);
    end
    else if SameText(LParam, '-isolated') then
      GIsolated := True
    else if SameText(LParam, '-row') then
      GRowOnly := True
    else
      APath := LParam;
    Inc(I);
  end;
  if (GLoops < 1) or (GRuns < 1) then
    raise Exception.Create('-loops and -runs must be greater than zero');
end;

/// <summary>
///  Measures AEngine in a new process of this program, that writes the line
///  of the engine on the same console
/// </summary>
procedure MeasureIsolated(const AEngine: TEngine; const APath: string);
var
  LCommand: string;
  LStartup: TStartupInfo;
  LProcess: TProcessInformation;
begin
  LCommand := Format('"%s" "%s" -loops %d -size %d -runs %d -engines %s -row',
    [ParamStr(0), ExcludeTrailingPathDelimiter(APath), GLoops, GSize, GRuns, AEngine.Name]);
  UniqueString(LCommand);
  Flush(Output);
  FillChar(LStartup, SizeOf(LStartup), 0);
  LStartup.cb := SizeOf(LStartup);
  if not CreateProcess(nil, PChar(LCommand), nil, nil, True, 0, nil, nil,
    LStartup, LProcess) then
    RaiseLastOSError;
  try
    WaitForSingleObject(LProcess.hProcess, INFINITE);
  finally
    CloseHandle(LProcess.hThread);
    CloseHandle(LProcess.hProcess);
  end;
end;

procedure Run;
var
  LPath, LHeader: string;
  LEngine: TEngine;
  LStep: TStep;
  LSizeIndex: Integer;
begin
  ParseParams(LPath);
  if LPath = '' then
  begin
    Writeln('Usage: BenchmarkConsole <file.svg | folder> [-loops N] [-size N[,N...]] [-runs N] [-engines list] [-isolated]');
    Writeln('  -loops N       times every file is loaded and drawn (default 50)');
    Writeln('  -size N[,N...] side in pixels of the drawing (default 128), also a list: 16,24,32');
    Writeln('  -runs N        repetitions of the measure, the best time is kept (default 3)');
    Writeln('  -engines list  comma separated: Image32,Graphics32,Skia,Direct2D,SVGMagic');
    Writeln('  -isolated      every engine is measured in a process of its own');
    ExitCode := 2;
    Exit;
  end;
  LoadSources(LPath);

  if GRowOnly then
  begin
    GSize := GSizes[0];
    for LEngine in Engines do
      Measure(LEngine);
    Exit;
  end;

  for LSizeIndex := 0 to High(GSizes) do
  begin
    GSize := GSizes[LSizeIndex];
    if LSizeIndex > 0 then
      Writeln;
    Writeln(Format('%s: %d file(s), %d loops, %dx%d pixels, best of %d runs, %s%s. Times in milliseconds.',
      [ExtractFileName(ExcludeTrailingPathDelimiter(LPath)), GFileCount, GLoops,
       GSize, GSize, GRuns, {$IFDEF WIN64}'Win64'{$ELSE}'Win32'{$ENDIF},
       IfThen(GIsolated, ', a process for every engine')]));
    LHeader := Format('%-*s', [NAME_WIDTH, 'Engine']);
    for LStep := Low(TStep) to High(TStep) do
      LHeader := LHeader + Format(' |%*s', [COL_WIDTH - 2, STEP_TITLES[LStep]]);
    LHeader := LHeader + Format(' |%*s', [COL_WIDTH - 2, 'Total']);
    Writeln(LHeader);
    Writeln(StringOfChar('-', Length(LHeader)));
    for LEngine in Engines do
      if GIsolated then
        MeasureIsolated(LEngine, LPath)
      else
        Measure(LEngine);
  end;
end;

begin
  CoInitialize(nil);
  GSources := TList<string>.Create;
  try
    try
      Run;
    except
      on E: Exception do
      begin
        Writeln(E.ClassName, ': ', E.Message);
        ExitCode := 1;
      end;
    end;
  finally
    GSources.Free;
    CoUninitialize;
  end;
end.
