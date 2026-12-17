# SVGIconImageList

<!-- badges -->
[![License: Apache](https://img.shields.io/badge/License-Apache%202.0-green.svg)](LICENSE)
[![Latest release](https://img.shields.io/github/v/release/EtheaDev/SvgIconImageList?label=release&color=blue)](https://github.com/EtheaDev/SvgIconImageList/releases)
[![Delphi XE3+](https://img.shields.io/badge/Delphi-XE3%2B-e62329.svg)](https://www.embarcadero.com/products/delphi)
[![Platform: VCL and FMX](https://img.shields.io/badge/Platform-VCL%20%7C%20FMX-8a2be2.svg)](https://docwiki.embarcadero.com/RADStudio/en/Main_Page)

## Five engines to render SVG (Delphi Image32, Graphics32, SVGMagic, Skia4Delphi, Direct2D wrapper) and four components to simplify use of SVG images (resize, fixedcolor, grayscale...)

| Component | Description |
| - | - |
| ![SVGIconImageCollectionComponentIcon.png](./Packages/SVGIconImageCollectionComponentIcon.png) | **TSVGIconImageCollection** is collection of SVG Images for Delphi to provide a centralized list of images for SVGIconVirtualImageLists (only for VCL) |
| ![SVGIconVirtualImageListComponentIcon.png](./Packages/SVGIconVirtualImageListComponentIcon.png) | **TSVGIconVirtualImageList** is a special "virtual" ImageList for Delphi linked to an SVGIconImageCollection (only for VCL) to simplify use of SVG Icons (resize, opacity, grayscale and more...) |
| ![SVGIconImageComponentIcon.png](./Packages/SVGIconImageComponentIcon.png) | **TSVGIconImage** is an extended Image component for Delphi (VCL+FMX) to show any SVG image directly or included into a an SVGIconImageList with all functionality (stretch, opacity, grayscale and more...) |
| ![SVGIconImageListComponentIcon.png](./Packages/SVGIconImageListComponentIcon.png) | **TSVGIconImageList** is an extended ImageList for Delphi (VCL+FMX) with an embedded SVG image collection. Use this component to simplify replace of ImageList for older Delphi Apps and obtain auto-scaling of Icons! |

## New Setup for automatic installation of components

An "Installer" read-to-use is located in the Release area: [Download the Installer](https://github.com/EtheaDev/SVGIconImageList/releases/latest/download/SVGIconImageList_Setup.exe).

The Installer automatically detect your Delphi versions, install sources, build and install packages and add source paths.

![Setup](./Demo/Images/Setup.png)

## Documentation

Follow the [Project Site](https://ethea.it/docs/svgiconimagelist/) to known how to use those components to modernize your Delphi VCL or FMX applications with scalable, colored and beautiful icons.

## Important notice

From version 4.9.0 a new SVG engine is available for VCL: **Graphics32** (from Delphi 10.2). **Image32** remains the default engine, for VCL and FMX, also at design-time in the IDE: nothing changes in your projects if you do not select the new engine.

To use Graphics32 enable `{$DEFINE Graphics32_SVGEngine}` (in place of Image32_SVGEngine) in SVGIconImageList.inc and rebuild the packages. The two engines can draw some SVG files in a slightly different way, because Graphics32 follows the SVG specification as the browsers do. It is planned to become the default engine in a future version.

If the Graphics32 library is already installed in your IDE, the Setup leaves its packages (GR32_R and GR32_D) as they are and builds the SVGIconImageList packages on them.

## Need SVG animation?
Starting with version 4.6.0, a new Delphi/Native library has been added to the project.

This library contains a unique feature: the ability to **display animated SVG files**. In the current implementation, the library is used as a new available rendering engine for the standard SvgIconImageList components, but other components are available for displaying animated SVGs, as shown in the SVGMagic-specific demo.

## Automated Test Suite

From version 4.8.0 the project includes a Test Suite (DUnitX, Delphi 13) in the Test folder: the ISVG contract is checked against every rendering engine (Image32, SVGMagic, Skia4Delphi, Direct2D, Graphics32) and the VCL and FMX components are tested too, rendering the icons and checking the pixels. Run `Test\run_tests.cmd [Win32|Win64] [Debug|Release]` to build and execute all the tests.

## You can search and download Icons directly from the WEB!

From version 4.3 an integrated service is now available in the component editor to download SVG icons from the WEB, via the API provided by [iconify.design](https://iconify.design/).

Now you can select "Add from WEB" in the Component Editor: a new form to search and Download from the WEB is available for both VCL and FMX Platforms.

![SVG_REST_Client_Search](./Demo/Images/SVG_REST_Client_Search.jpg)

Read [this page](https://ethea.it/docs/svgiconimagelist/RESTAPISearch.html) to understand how to easily download SVG icons from the WEB and include them in the SVGIconImageList or SVGIconImageCollection.


## Differences in Delphi versions

The components follow the evolution of the VCL, so some things change with the Delphi version in use:

- **From Delphi 10.3** (introduction of TVirtualImageList and TImageCollection): **TSVGIconVirtualImageList** inherits from **TVirtualImageList**, so it can use and create only a subset of the images of the collection. In the previous Delphi versions it inherits from TSVGIconImageListBase.
- **FixedColor, GrayScale, ApplyToRootOnly and Opacity** are available both in TSVGIconImageCollection and in TSVGIconVirtualImageList: set at collection level they change all the linked VirtualImageLists, set at VirtualImageList level they let you share the same collection with different settings (see the SVGIconVirtualImageListDemo).
- **From Delphi 10.4**: **TSVGIconImageCollection** inherits from TCustomImageCollection, so it works also with TVirtualImage and with the icons of a TControlList, as explained [here...](https://ethea.it/docs/svgiconimagelist/TControlList-with-SVGIconImageCollection.html)

From Delphi 10.3 the recommended combination is **TSVGIconImageCollection + TSVGIconVirtualImageList**. With a large collection linked to many Actions remember to set PreserveItems to True: without it, every time you add or remove an icon you have to check the ImageIndex of all the Actions.

## Choose your preferred SVG engine!

There are five implementations for VCL (two for FMX):

- **Native Delphi Graphics32** (VCL, from Delphi 10.2), uses the SVG support of the [Graphics32](https://github.com/graphics32/graphics32) library, included into the Graphics32 folder: its rendering matches the one of the browsers (VCL only)

- **Native Delphi Image32** (default), uses [Image32](https://github.com/AngusJohnson/Image32) library by Angus Johnson (VCL + FMX)

- **SVGMagic**, advanced SVG engine by Ursa Minor Ltd. with **unique support for animated SVG files** (VCL only)

- Using **Skia4Delphi** library, a cross-platform 2D graphics API based on Google's Skia Graphics Library (VCL + FMX)

- A wrapper to the native Windows **Direct2D** implementation (VCL only): **deprecated**, it is the engine with the poorest SVG support (no text, no blur) and it will be removed in a future version

To choose your preferred Engine, you must edit SVGIconImageList.inc in the correct section:

 for VCL, enabling: `{$DEFINE Image32_SVGEngine}`, `{$DEFINE SVGMagic_Engine}`, `{$DEFINE Skia_SVGEngine}` or `{$DEFINE Graphics32_SVGEngine}`

 for FMX, enabling: `{$DEFINE FMX_Image32_SVGEngine}` or `{$DEFINE FMX_Skia_SVGEngine}`

By Default Image32_SVGEngine is enabled for VCL and FMX_Image32_SVGEngine for FMX.

**Note:** SVGMagic is the only engine that fully supports animated SVG files, making it the ideal choice for applications requiring SVG animations.

## Performance comparison

These tables show the time needed to load and draw once every icon of a set, measured with the BenchmarkConsole demo (`Demo\BenchmarkConsole`), that uses the engines without any GUI: every SVG is parsed and then painted on a 32 bit memory bitmap, as the components do. Times in milliseconds (best of five runs, Win64, Delphi 13), lower is better.

**Icons of 32x32 pixels**

Count | Icon set          | Image32 | Graphics32 | Skia4Delphi | D2D | SVGMagic |
  --: | :--               |     --: |        --: |         --: | --: |      --: |
 336  | Flat-Color-Icons  |    40ms |       28ms |        51ms | 156ms |  272ms |
 655  | Papirus           |   307ms |      235ms |       679ms | 437ms<sup>(1)</sup> | 1711ms |
  56  | Playing-Cards     |    47ms |       31ms | n/a<sup>(2)</sup> | 26ms | n/a<sup>(2)</sup> |
  45  | Samples (svg_examples) |   230ms |      137ms |       207ms | 254ms | 1200ms |

**Icons of 128x128 pixels**

Count | Icon set          | Image32 | Graphics32 | Skia4Delphi | D2D | SVGMagic |
  --: | :--               |     --: |        --: |         --: | --: |      --: |
 336  | Flat-Color-Icons  |    89ms |       67ms |        81ms | 195ms |  352ms |
 655  | Papirus           |   832ms |      954ms |      3007ms | 554ms<sup>(1)</sup> | 1966ms |
  56  | Playing-Cards     |    71ms |       80ms | n/a<sup>(2)</sup> | 30ms | n/a<sup>(2)</sup> |
  45  | Samples (svg_examples) |   253ms |      176ms |       295ms | 290ms | 1266ms |

As you can see, the engines perform differently depending on the icons and their complexity. The two native Delphi engines, Image32 and Graphics32, are the fastest on average at the typical sizes of the icons: Graphics32 is the fastest in most of the cases, Image32 is faster to draw the most complex icons at the bigger sizes. Changing the FixedColor or the GrayScale of an icon already loaded costs nothing with Graphics32, while Image32 has to parse the SVG again.

<sup>(1)</sup>Notice that Direct2D does not render the blur effect (that is always slow to calculate) contained in many Papirus icons: this is the reason of its "fast" performance at the bigger sizes.

<sup>(2)</sup>Skia4Delphi and SVGMagic do not draw the playing cards at all, so their times are not comparable.

You can repeat the measure on your icons, at the sizes you need: `BenchmarkConsole <file.svg | folder> -size 16,24,32,48,64,128`. With `-isolated` every engine is measured in a process of its own, so that it cannot influence the times of the others.

**Sample image of VCL version**

![Sample.jpg](./Demo/Images/Sample.jpg)

**Sample image of FMX (Windows) version**

![SampleFMX.jpg](./Demo/Images/SampleFMX.jpg)

**Sample images of the VCL SVGText-property editor (VCL and FMX)**

![SVGTextPropertyEditor.jpg](./Demo/Images/SVGTextPropertyEditor.jpg)

![SVGTextPropertyEditorFMX.jpg](./Demo/Images/SVGTextPropertyEditorFMX.jpg)

### UTILITIES

The [SVG Viewer Demo](https://ethea.it/docs/svgiconimagelist/SVG-Viewer-(VCL).html) is useful to check the rendering quality of the engines available, including the new Graphics32 engine (that has taken the place of the deprecated Direct2D one).

The [SVG Icon Explorer utility](https://ethea.it/docs/svgiconimagelist/SVGIconExplorer.html) utility is useful to explore and preview your svg image collections.

**All demo applications have been updated to support and test the new SVGMagic engine**, including its unique capability to render animated SVG files.

### Animated SVG

The **SVGMagic Demo** located in **Demo\SVGMagic** folder showcases the SVGMagic library components with a comprehensive demonstration for animated SVG including:
- TWSVGImage, TWSVGImageButton, TWSVGImageList components
- Styled checkboxes and radio buttons with SVG graphics
- SVG browser with animation support and real-time control
- Real-world UI examples (banking and payment forms)
- Full demonstration of animated SVG rendering capabilities
Notice that those components are "specific" of SVGMagic Library, because they manage SVG animations.

### SVG Shell Extensions Project

You can use [SVG Shell Extensions](https://github.com/EtheaDev/SVGShellExtensions) if you want to see your icons directly into Windows Explorer or you want to edit them using a powerful **SVG Text Editor**.

### Other similar library

A similar project made by Ethea for Icon Fonts: [https://github.com/EtheaDev/IconFontsImageList](https://github.com/EtheaDev/IconFontsImageList)

### Available from Delphi XE3 to Delphi 13 (VCL and FMX Platforms)

![Delphi 13 Support](./Demo/Images/SupportingDelphi.jpg)

Related links: [embarcadero.com](https://www.embarcadero.com) - [learndelphi.org](https://learndelphi.org)

### RELEASE NOTES
17 Dec 2026 - version 4.9.2
- Aligned to Graphics32 of 16 Dec 2026: better SVG support for text (text-decoration, rotated glyphs), CSS (comments, more than one style block), fill and stroke "inherit", clipping of markers
- BenchmarkConsole demo: new "-isolated" option, that measures every engine in a process of its own, so that an engine cannot influence the times of the others (suggested by Anders Melander)

14 Dec 2026 - version 4.9.1
- Fixed SVGMagic engine: the icons were drawn on a white background instead of a transparent one (issue #368)
- Fixed SVGMagic engine: the drawing was shifted by half a pixel to the right and to the bottom, with blurred edges
- Fixed SVGMagic engine: half-transparent fills and anti-aliased edges were darker than they should be
- Aligned to Graphics32 of 14 Dec 2026: faster SVG rendering, and the fixes made here for Delphi 10.3 and 10.4 are now in the official sources (thanks to Anders Melander)
- Fixed Graphics32 engine: with more than about 5000 icons painted the drawing failed, because every icon kept its own bitmap and the GDI objects of the process ran out; now a single bitmap is shared, with less memory used
- Graphics32 engine: faster drawing of an icon into a rectangle with different proportions (the empty sides are no more processed)
- Performance comparison tables updated with the new measures of the engines
- Benchmark demo: fixed the stutter that penalized the engines executed after the first seconds (thanks to Anders Melander, PR #370)
- Fixed FMX demos that could not be built from the command line (msbuild)
- Added tests to the Test Suite for the SVGMagic fixes and the Graphics32 engine

13 Dec 2026 - version 4.9.0
- Added new SVG engine for VCL: Graphics32, the native Delphi library that from version 4.0 has its own SVG support (issue #362). The sources of the library are included into the Graphics32 folder together with its official packages (GR32_R and GR32_D, from Delphi 10.2 to Delphi 13)
- Graphics32 is available from Delphi 10.2 (the minimum version supported by the library): its rendering matches the one of the browsers and it is the fastest engine on average at the typical sizes of the icons. Image32 remains the default engine: to use Graphics32 enable `{$DEFINE Graphics32_SVGEngine}` in SVGIconImageList.inc
- The Setup builds and installs also the Graphics32 packages: if the library is already installed in the IDE, its packages are left as they are
- Direct2D engine (PreferNativeSvgSupport) is deprecated: it has the poorest SVG support (no text, no blur) and it will be removed in a future version
- SVGViewer and SVGExplorer demos: Graphics32 has taken the place of Direct2D
- Benchmark demo updated with the Graphics32 engine and new BenchmarkConsole demo, to measure the engines without any GUI
- Fixed "Search icons from WEB": prefix and names of the icons URL-encoded, a wrong "rotate" or a tiny "height" in the data of an icon no more break the search or the icon (thanks to ijbranch, PR #363, #364, #365)
- Fixed FMX component editor that did not compile with Delphi 10.3
- Test Suite extended to the Graphics32 engine

10 Dec 2026 - version 4.8.3
- Added GrayIfDisabled property to TSVGIconImage (VCL): the icon is drawn in grayscale when the control is disabled, GrayScale and FixedColor are not changed (thanks to jrathlev, PR #361)
- Fixed "Search icons from WEB" (issue #360): the icons found are downloaded in a few requests (icon data of every icon set) instead of one request per icon, which was stopped by the rate limit of the iconify.design API (HTTP 429); backup hosts of the API used when the main one does not answer; the icons downloaded are shown also when some of them fail
- Fixed SVGMagic engine: stroke of `<rect>` centred on the edge of the shape, as for the other shapes (thanks to ijbranch, PR #359)
- Fixed SVGMagic engine: linear and radial gradients without coordinates (x1, y1, x2, y2, cx, cy, r) use the default values of the SVG specification, also when they are inherited from a linked gradient (href)
- Aligned to Image32 ver. 4.9 of 10 Dec 2026 (compatibility fixes for older Delphi versions and non-Windows platforms)
- Added tests to the Test Suite for the new property, the web search and the SVGMagic fixes

11 Nov 2026 - version 4.8.2
- Compatibility with Delphi 13.2

02 Nov 2026 - version 4.8.1
- Fixed "Search icons from WEB": icons downloaded as prefix/name.svg (the iconify.design API no longer accepts prefix:name.svg), search query and prefix URL-encoded
- Fixed ImageList Editor (VCL and FMX): the maximized state of the window is restored when the editor is reopened
- Added "Export all" button to FMX ImageList Editor: saves every icon as [index].[name].svg into the selected folder
- Setup: ReadMe added to the Start menu group
- New product logo and setup wizard images

28 Sep 2026 - version 4.8.0
- Complete code review of the library, with a new automated Test Suite (DUnitX, Delphi 13) in the Test folder: the ISVG contract is checked against every engine (Image32, SVGMagic, Skia, Direct2D), together with the VCL and FMX components (run Test\run_tests.cmd)
- Fixed FixedColor ignored when creating disabled icons with TSVGIconVirtualImageList (also with AutoFill, a single icon changed and DisabledOpacity/DisabledGrayScale changed)
- Fixed stack overflow / random access violation of SVGMagic engine reloading an SVG with nested ids used by `<use>` (e.g. svg-logo-v.svg)
- Fixed PreferNativeSvgSupport (Direct2D) configuration: now it compiles and uses the selected engine as fallback
- Fixed outline icons (fill="none") filled by FixedColor (SVGMagic, Direct2D and "ApplyFixedColorToRootOnly" for all engines)
- Fixed Skia engine: root color forced to black without FixedColor, Source/SVGText rewritten, wrong Width/Height
- Fixed Direct2D engine: icon still gray after GrayScale removed, size inherited from the previous SVG
- Fixed FixedColor = clNone painting icons white (Image32, Direct2D)
- Fixed Image32 engine: access violation loading an invalid SVG, Clear not clearing the image
- Fixed TSVGIconImageList: category lost by Add, SaveToFile, ApplyFixedColorToRootOnly not stored into dfm
- Fixed TSVGIconImage: access violation with a not SVG ImageList, Clear emptying the icon of the ImageList, Assign sharing the SVG
- Fixed FMX TSVGIconImageList: duplicated icon names, inherited FixedColor/Opacity/GrayScale stored into icons, ApplyFixedColorToRootOnly, Zoom less than 100, LoadFromFiles stopped by a bad file
- SVGMagic diagnostic log (OutputDebugString) active only with SVGMAGIC_LOG define
- Delphi 13 projects updated to Delphi 13.2

03 Sep 2026 - version 4.7.6
- Added 18 and 24 pixel options to Export Png dialog
- Fixed Delphi 12 Packages
- Fixed VirtualImageList attributes (FixedColor, GrayScale, Opacity, ApplyFixedColorToRootOnly, AntiAliasColor) when multiple TSVGIconVirtualImageList share the same TSVGIconImageCollection (Delphi 10.3+)

03 Sep 2026 - version 4.7.5
- Wrong Release (deprecated)

16 Jun 2026 - version 4.7.4
- Removed Build for Windows ARM Platform by Installer
- Fixed "DisableOpacity" value in Icons with TToolBar/DisabledImageList

11 Apr 2026 - version 4.7.3
- Aligned to Image32 ver. 4.9 of 8 April 2026

20 Mar 2026 - version 4.7.2
- Added support for ARM Platform in Delphi 13.1
- Fixed registration of Env Variable SVGICONDIR for 64-bit IDE

02 Mar 2026 - version 4.7.1
- Fixed Setup for Delphi 13.0 and 13.1

27 Feb 2026 - version 4.7.0
- Optimized drawing of icons in FMX
- Fixed FMX SvgIconImagelist Insert Icon check dup names
- Fixed Clear Icon-Set Drop Down in Download from web Form
- Added supporto for Delphi 13.1
- Fixed Rendering Symbol fonts with Image32
- Aligned to Image32 ver.4.9 of 20 Dec 2025

29 Nov 2025 - version 4.6.2
- Fixed Component Editor for older Delphi versions

28 Nov 2025 - version 4.6.1
- Added SkiaSVGUtils.pas to fix Skia rendering
- Fixed Range Check error for SVGMagic engine
- Fixed Setup for D10_4 to DXE3
- Reformat Packages for Build with Android and iOS platforms
- Reformat Packages for Build with MacOSX platform

16 Nov 2025 - version 4.6.0
- Added SVGMagic engine support for VCL applications
- Full support for animated SVG files (available only with SVGMagic Library)
- Created Packages of SVGMagic for all Delphi versions
- Added SVGMagic Demo showcasing animated SVG capabilities
- Updated all demo applications to support and test SVGMagic engine

04 Nov 2025 - version 4.5.3
- Fixed Delphi 12 Packages for Setup
- Separated defines for VCL Apps and FMX Apps

31 Oct 2025 - version 4.5.2
- Aligned to Image32 ver.4.9 of 08 October
- Added support for Dark-Lite FMX Component Editor

17 Oct 2025 - version 4.5.1
- Aligned to Image32 ver.4.9 of 28 September

07 Sep 2025 - version 4.5.0
- Aligned to Image32 ver.4.9 to fix some bugs

23 Aug 2025 - version 4.4.8
- Aligned to Image32 ver.4.9 to fix a serious bug

18 Aug 2025 - version 4.4.7
- Added support for Delphi 13 - 32 and 64 bit IDE
- Aligned to Image32: ver. 4.9 to fix some bugs in TSvgReader
- Updated Setup for Delphi 13

7 Jul 2025 - Version 4.4.6
- Aligned to Image32 4.6 Relesed on 6 Jul 2025
- Fixed FMX Component Editor AV when empty
- Fixed rendering issue with image32 when changing the image size
- Fixed Linux compatibiliy wuth Image32
- Fixed Inverted Color in Android

10 May 2025 - Version 4.4.5
- Aligned to Image32 4.6 Released on 10 May 2025

08 May 2025 - Version 4.4.4
- Aligned to Image32 4.6 Released on 16 Apr 2025

12 Mar 2025 - Version 4.4.3
- Added support for Delphi 12 64bit IDE

26 Feb 2025: version 4.4.2 (VCL+FMX)
- Added option to filter Icons from web by "Collection"
- Aligned to Image32 4.6 Released on 25 Feb 2025

06 Jan 2025: version 4.4.1 (VCL+FMX)
- Aligned to Image32 4.6 Released on 6 Jan 2025
- Added Setup for Delphi XE7, XE8, 10.1, 10.2
- Fixed Setup for Delphi 10
- Updated copyrights 2025

30 Dec 2024: version 4.4.0 (VCL+FMX)
- New [Project Site](https://ethea.it/docs/svgiconimagelist/)
- New Setup for automatic Installation of Components
- Aligned to Image32 4.6 Released 26 Dec 2024 (more text/font support)
- Changed LibSuffix for Packages (eg. from D10_3 to 260)

26 Nov 2024: version 4.3.0 (VCL+FMX)
- Updated to Image32 4.6 Released on 26 Nov 2024 to fix issue drawing text inside SVG
- NameSpace added to all uses
- Added SVGIconImageListRestClient package
- New Option in Component Editor to select Icons from WEB (VCL and FMX)
- Demos updated

17 Oct 2024: version 4.2.1 (VCL+FMX)
- Updated to Image32 4.6 Released on 16 Oct 2024 to fix some drawing issue

12 Oct 2024: versione 4.2.0 (VCL+FMX)
- Updated to Image32 4.6 Released on 12 Oct 2024 to fix some drawing issue
- Added components info into About and Splash Screen

14 Sep 2024: version 4.1.9 (VCL+FMX)
- Aligned to Image32 4.5 Version of 14 September 2024
- Fixed Range Error rendering some icons (Image32 engine)
- Fixed Rename Icon in FireMonkey ImageList Editor
- Update packages for Delphi 12.2

27 Aug 2024: version 4.1.8 (VCL+FMX)
- Aligned to Image32 4.5 Version of 18 August 2024
- Fixed rendering with Opacity for Skia4Delphi and D2D Engines

13 Aug 2024: version 4.1.7 (VCL+FMX)
- Updated packages for compilation with Skia4Delphi (defined by SVGIconImageList.inc)
- Fixed uses for skia unit
- Aligned to Image32 4.5 Version of 11 August 2024

18 Jul 2024: version 4.1.6 (VCL+FMX)
- Aligned to Image32 4.5 Version of 17 July 2024
- Fixed color of icons in Android
- Added define to use old OpenPicture Dialog into component editor.

22 May 2024: version 4.1.5 (VCL+FMX)
- Fixed TSVGIconImageListBase.Assign
- Fixed TSVGIconImageCollection registration for FMX projects
- Aligned to Image32 version of 14 May 2024

05 May 2024: version 4.1.4 (VCL+FMX)
- Aligned To latest Image32 ver. 4.4

19 Apr 2024: version 4.1.3 (VCL+FMX)
- Aligned To latest Image32
- Fixed compilation with MacOSX
- Added support for Delphi 12.1

08 Jan 2024: version 4.1.2 (VCL+FMX)
- Aligned To latest Image32
- Added copy SVG to Clipboard into "Export to png" dialog
- Updated Copyrights

09 Nov 2023: version 4.1.1 (VCL+FMX)
- Aligned To Skia4Delphi 6.0.0
- Added FMX Components to all platform
- Fixed Demos for Delphi 12
- Added SvgDisableEngineHint option

03 Sep 2023: version 4.1.0 (VCL+FMX)
- Aligned Image32 Library released on 03/09/2023
- Fixed demo (removed "obsolete" SVGColor uses)
- Added support for Delphi 12.1

24 Aug 2023: version 4.0.0 (VCL+FMX)
- Removed old "native" engine TSVG
- Updated to Skia4Delphi ver. 6.0.0
- TSVGIconVirtualImageList inherits from TVirtualImageList (from D10.3 to actual version).
- Added SVGIconVirtualImageListDemo to test multiple TSVGIconVirtualImageList in same form
- Added support for Delphi 12

28 Feb 2023: version 3.9.6 (VCL+FMX)
- Updated to Image32 ver. 4.4 (30 Jan 2023)
- Updated to Skia4Delphi ver. 4.1.1 (26 Feb 2023)

13 Jan 2023: version 3.9.5 (VCL+FMX)
- Updated Copyright 2023
- Updated to Image32 ver. 4.3 (27 Sep 2022)
- Updated to Skia4Delphi ver. 4.0.2

23 Oct 2022: version 3.9.4 (VCL+FMX)
- FMX Component editor: changed selection for fixed color
- Updated to Image32 ver. 4.3 (27 Sep 2022)

15 Sep 2022: version 3.9.3 (VCL+FMX)
- Removed W11 Styles from Demo (available in Delphi only by Get-it)
- Updated D11 packages to Delphi 11.2

28 Aug 2022: version 3.9.2 (VCL+FMX)
- Fixed #240 TSVGGraphic.Assign
- Updated to Image32 ver. 4.2 (28 July 2022)
- Updated to Skia4Delphi 3.4.1 library
- Fixed #241 Alignment from Source and Destination Items (FMX)

21 Jun 2022: version 3.9.1 (VCL+FMX)
- Added support for other Delphi versions (VCL): D10 Seattle

08 May 2022: version 3.8.3 (VCL+FMX)
- Updated to Skia4Delphi 3.4.0 library
- SVGExplorer example moved under "Demo" folder

10 Apr 2022: version 3.8.2 (VCL+FMX)
- Updated to Skia4Delphi 3.3.1 llibrary
- Updated to Image32 4.11 library

29 Mar 2022: version 3.8.1 (VCL+FMX)
- Fixed Aspect-Ratio for Skia engine
- Updated SVGViewer
- Updated Demos
- Alignment to latest Skia4Delphi version

17 Mar 2022: version 3.8.0 (VCL+FMX)
- Support for Delphi 11.1
- Updated Library suffix for Delphi 10.4 and 11 to (auto)

09 Mar 2022: version 3.7.0 (VCL+FMX)
- Support for Skia4Delphi 3.2.0 completed
- Removed support for Cairo Engine
- Fixed rendering with Image32

28 Feb 2022: version 3.6.0 (VCL + FMX)
- Support for Skia4Delphi also in FMX platforms

26 Feb 2022: version 3.5.2 (VCL+FMX)
- Fixed rendering with FMX-Image32

23 Feb 2022: version 3.5.1 (VCL+FMX)
- Updated Image32 Library to 4.1.0 version
- Updated support to Skia4Delphi 3.1.0

19 Feb 2022: version 3.5.0 (VCL+FMX)
- Updated Image32 Library to 4.0.2 version
- Updated support to Skia4Delphi 3.0.3
- Fixed SVGText Editor
- Fixed some Skia4Delphi SVG rendering

14 Feb 2022: version 3.4.0 (VCL+FMX)
- Updated Image32 Library to 4.0.1 version
- Added support to Skia4Delphi 3.0
- Fixed some Image32 drawing problem

13 Jan 2022: version 3.3.0 (VCL+FMX)
- Updated Image32 library to 4.0.0 version
- Added a set of playing cards svg examples
- Fixed Image32 drawing problem with "playing cards"

24 Nov 2021: version 3.2.0 (VCL+FMX)
- Component Editors uses IDE themes (light, dark...) and style
- Fixed available components into palette when working with mobile platforms

05 Nov 2021: version 3.1.1 (VCL+FMX)
- Fixed Image32 drawing problem in FMX
- Added Export to multiple png files to Component Editor

31 Oct 2021: version 3.1.0 (VCL+FMX)
- Updated Image32 library to 3.4.1 version
- Added Skia4Delphi engine (not complete)

28 Aug 2021: version 3.0.0 (VCL+FMX)
- Updated Packages for Delphi 11
- Updated some documentation (Images and Wiki)

24 Aug 2021: version 2.5.0 (VCL+FMX)
- Aligned to Image32 library ver.3.1

22 Jul 2021: version 2.4.0 (VCL+FMX)
- Updated and aligned to Image32 ver.3 library
- Added packages for Delphi 11 Alexandria

18 Jul 2021: version 2.3.1 (VCL+FMX)
- Fixed rendering files with color defined by 8 digits

17 Jul 2021: version 2.3.0 (VCL+FMX)
- Added new engine: Image32 library by Angus Johnson (VCL+FMX)
- Image32 is now the default native Delphi engine
- Added support for Android and iOS platforms (by Image32 engine)
- Added support for backward Delphi versions (from XE3)
- Added demo to compare the four engines (SVGViewer)
- Fixed rendering "centered" in SVGIconImage for Cairo engine.
- Warning: changed TSVGIconImage component ancestor from TCustomControl to TGraphicControl

18 Apr 2021: version 2.2.6 (VCL+FMX)
- Added new ApplyFixedColorToRootOnly property
- Added demo for new TControlList component (only for D10.4.2)

22 Feb 2021: version 2.2.5 (VCL+FMX)
- Added export to PNG option into Component editor

23 Jan 2021: version 2.2.4 (VCL+FMX)
- Fixed #156 Stretch for SVGIconImage
- Fixed #157 SVGIconImage gets correct image from VirtualImageList

17 Jan 2021: version 2.2.3 (VCL+FMX)
- Fixed #151 Antialiasing problems
- Fixed settings of different Width and Height into editor
- Fixed preview of icon with different Height and Width into editor

24 Dec 2020: version 2.2.2 (VCL+FMX)
- Added Width, Height and Zoom property for FMX components
- Redesigned FMX component editor
- Fixed VCL component editor

08 Dec 2020: version 2.2.1 (VCL+FMX)
- Added 64bit platforms for packages
- Minor fixes (empty except blocks)
- Fixed TSVGIconImage inherited color
- Fixed repaint for FMX version

23 Sep 2020: version 2.2.0 (VCL+FMX)
- Added "Cairo" SVG Engine
- Added AntialiasColor to perfect antialias effect
- Added ImageIndex property editor for SVGIconImage
- Added FixedColor and GrayScale to TSVGIconImage component

16 Sep 2020: version 2.1.1 (VCL) 2.1.0 (FMX)

- Fixed issues (#110, #111, #113)
- Editing SVG text in editor shows errors without losing content

04 Sep 2020: version 2.1.0 (VCL) 1.5.1 (FMX)

- Added preview for icons when loading svg files
- Fixed many issue (#81, #86, #87, #88, #91, #94, #103...)
- Refactoring parsing XML to increase performances (using XmlLite)

26 Aug 2020: version 2.0 (VCL) 1.5.0 (FMX)

- Added factory to choose engine
- Added interface to use alternative Third-party SVG engine
- Redesigned component editor to support Categories for icons
- New support for native VirtualImageList (from D10.3)
- StoreAsText icons to dfm by default (and unique mode)
- Fixed many issues (from #35 to #72)
Take care of TSVGIconVirtualImageList.Collection renamed to SVGIconVirtualImageList.ImageCollection.

17 Aug 2020: version 1.9 (VCL+FMX)

- FixedColor changed from TSVGColor to TColor
- Fixed assign FixedColor to icon in component editor
- Updated component editor to use TColorBox

13 Aug 2020: version 1.8 (VCL+FMX)

- Complete refactoring for full support of High-DPI
- New SVGIconImageCollection component
- New SVGIconVirtualImageList component
- Redesign of SVGIconImageList component and Component Editor
- Demo updated to test multi-monitor with different DPI
- Fixed issue #20: Coordinates in double (PaintTo methods)
- Fixed issue #25: Transform matrix is wrongly parsed
- Fixed issue #26: Error in CalcMartrix
- Fixed issue #27: TSVGRadialGradient.ReadIn does not read the gradientTransform matrix
- Fixed issue #28: Colors should be reversed in TSVGRadialGradient
- Fixed issue #29: Scaling should be based on ViewBox width/height
- Fixed issue #31: Empty svg properties cause exceptions
- Fixed issue #33: "fill-rule' presentation attribute is not processed
- Fixed issue #34: Exception text elements cause exceptions

05 Aug 2020: version 1.7 (VCL+FMX)

- Added DPIChanged method
- Enhanced SVGExplorer
- Fixed issue #20: replaced Double with Single
- Fixed issue #19 and 18#: Load/SaveToStream inefficient and encoding inconsistency
- Fixed issue #17: Wrong conversion from pt to px
- Fixed issue #14: scaling problem
- Fixed issue #11: Incompatible with Drag-Drop of TImageList
- Fixed issue #6: Rendering of some SVG images is incorrect

15 July 2020: version 1.6 (VCL+FMX)

- Fixed rendering on TButton! (VCL)
- Fixed "Apply" into ImageEditor (VCL)
- Added reformat XML to ImageEditor (VCL)
- Added utility to explore icons into disk/folder (SVGExplorer)
- Fixed inherited color drawing (SVG)
- Fixed storing properties into dfm in binary mode (VCL)
- Fixed storing for some properties (don't store default values)

13 June 2020: versione 1.5 (VCL+FMX)

- Added support for DisabledGrayScale and DisabledOpacity as in VirtualImageList
- Fixed drawing disabled icons also with VCLStyles active

09 June 2020: versione 1.4 (VCL+FMX)

- Added GrayScale and FixedColor to ImageList for every Icons
- Added GrayScale and FixedColor for single Icon
- Added some complex svg demo images
- Updated demos

06 June 2020: version 1.3 (VCL+FMX)

- Added property editor for TSVGIconImage.SVGText and TSVGIconItem.SVGText
- Fixed some drawing problems with transform attribute
- Fixed rescaling icons when monitor DPI changes

28 May 2020: version 1.2 (VCL+FMX)

- Complete support of Delphi 10.4
- Added support for other Delphi versions (VCL): DXE6, DXE8, D10.1
- Added position memory of component editor
- Fixed Issue: Icon Editor not keeping added icons
- Fixed Issue: SVG with exponent notation does not parse correctly and affects image display

25 May 2020: version 1.1 (VCL+FMX)

- Added the component TSVGIconImageListFMX with advanced component editor.
- Added the component TSVGIconImageFMX to show SVG into a TImage.
- Demos to show how they works.
- Very high performance for building hundreds of icons.

24 May 2020: first version 1.0 (VCL)

- Added the component TSVGIconImageList with advanced component editor.
- Added the component TSVGIconImage to show SVG into a TImage.
- Demos to show how they works.
- Very high performance for building hundreds of icons.
- Support from Delphi 10.2 to 10.4 Sydney (other Delphi versions coming soon)

### THANKS TO

These components uses the following libraries:

- Image32 library by [Angus Johnson](https://angusj.com/image32/Docs/_Body.htm)

  These files are included in the Image32/Source folders

  Copyright [Boost Software License Version 1](https://www.boost.org/LICENSE_1_0.txt)

- SVGMagic library by Ursa Minor Ltd.

  These files are included in the SVGMagic/source folder

  Advanced SVG 1.1 rendering engine with full support for animated SVG files

- Skia4Delphi Library by [the authors](https://skia4delphi.org/)

  Copyright [MIT-License](https://github.com/skia4delphi/skia4delphi?tab=MIT-1-ov-file)

Many thanks to **Vincent Parrett** and **Kiriakos Vlahos** for their great contribution.

Thanks to George Birbilis for Package updates, build and test with Android, iOS and OSX platform

## License

Copyright (c) 2019-2026 Ethea S.r.l.

Licensed under the [Apache License, Version 2.0](LICENSE) (the "License"): you may not use this software except in compliance with the License. Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the License for the specific language governing permissions and limitations under the License.
