{-# LANGUAGE OverloadedStrings #-}

module HROOT.Data.Core.Class where

import FFICXX.Generate.Code.Primitive
  ( bool,
    bool_,
    charpp,
    cppclass,
    cppclass_,
    cppclasscopy_,
    cstar_,
    cstring,
    cstring_,
    double,
    double_,
    float,
    float_,
    int,
    int_,
    intp,
    self_,
    short,
    short_,
    uint,
    uint_,
    void_,
  )
import FFICXX.Generate.Type.Cabal (BuildType (..), Cabal (..), CabalName (..))
import FFICXX.Generate.Type.Class
  ( Arg (..),
    CPPTypes (CPTClassRef),
    CTypes (CTDouble, CTShort, CTUShort),
    Class (..),
    Function (..),
    IsConst (..),
    ProtectedMethod (..),
    TLOrdinary (..),
    TopLevel (..),
    Types (..),
    Variable (..),
  )
import FFICXX.Generate.Type.Config
  ( ModuleUnit (..),
    ModuleUnitImports (..),
    modImports,
  )
import FFICXX.Runtime.Types (FFISafety (..))

------------------------
-- import from stdcxx --
------------------------

stdcxx_cabal :: Cabal
stdcxx_cabal =
  Cabal
    { cabal_pkgname = CabalName "stdcxx",
      cabal_version = "0.6",
      cabal_cheaderprefix = "STD",
      cabal_moduleprefix = "STD",
      cabal_additional_c_incs = [],
      cabal_additional_c_srcs = [],
      cabal_additional_pkgdeps = [],
      cabal_license = Nothing,
      cabal_licensefile = Nothing,
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Simple
    }

deletable :: Class
deletable =
  AbstractClass
    { class_cabal = stdcxx_cabal,
      class_name = "Deletable",
      class_parents = [],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = [Destructor Nothing],
      class_vars = [],
      class_tmpl_funcs = []
    }

----------------------
-- start HROOT-core --
----------------------

corecabal :: Cabal
corecabal =
  Cabal
    { cabal_pkgname = CabalName "HROOT-core",
      cabal_version = "0.10.0.3",
      cabal_cheaderprefix = "HROOTCore",
      cabal_moduleprefix = "HROOT.Core",
      cabal_additional_c_incs = [],
      cabal_additional_c_srcs = [],
      cabal_additional_pkgdeps = [CabalName "stdcxx"],
      cabal_license = Nothing,
      cabal_licensefile = Nothing,
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Custom [CabalName "Cabal", CabalName "base", CabalName "process"]
    }

coreclass :: String -> [Class] -> [Function] -> Class
coreclass n ps fs =
  Class
    { class_cabal = corecabal,
      class_name = n,
      class_parents = ps,
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = fs,
      class_vars = [],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

----------------
-- pod struct --
----------------
-- This part should be reimplemented as Haskell Storable as fficxx will support.
-- For now, these are implemented as "classes"

rectangle_t :: Class
rectangle_t =
  Class
    { class_cabal = corecabal,
      class_name = "Rectangle_t",
      class_parents = [deletable],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = [],
      class_vars =
        [ Variable (Arg (CT CTUShort NoConst) "fHeight"),
          Variable (Arg (CT CTUShort NoConst) "fWidth"),
          Variable (Arg (CT CTShort NoConst) "fX"),
          Variable (Arg (CT CTShort NoConst) "fY")
        ],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

----------------
-- starting A --
----------------

tApplication :: Class
tApplication =
  coreclass
    "TApplication"
    [tObject, tQObject]
    [ Constructor [cstring "appClassName", intp "argc", charpp "argv"] Nothing,
      Virtual FFIInterruptible void_ "Run" [bool "retrn"] Nothing
    ]

tArray :: Class
tArray =
  coreclass
    "TArray"
    [deletable]
    [ Virtual FFIInterruptible double_ "GetAt" [int "i"] Nothing,
      NonVirtual FFIInterruptible int_ "GetSize" [] Nothing,
      Virtual FFIInterruptible void_ "Set" [int "n"] (Just "SetArray"),
      Virtual FFIInterruptible void_ "SetAt" [double "v", int "i"] Nothing
    ]

tArrayC :: Class
tArrayC =
  coreclass
    "TArrayC"
    [tArray]
    []

tArrayD :: Class
tArrayD =
  coreclass
    "TArrayD"
    [tArray]
    [ NonVirtual FFIInterruptible double_ "At" [int "i"] Nothing,
      NonVirtual FFIInterruptible (cstar_ CTDouble) "GetArray" [] Nothing
    ]

tArrayF :: Class
tArrayF =
  coreclass
    "TArrayF"
    [tArray]
    []

tArrayI :: Class
tArrayI =
  coreclass
    "TArrayI"
    [tArray]
    []

tArrayL :: Class
tArrayL =
  coreclass
    "TArrayL"
    [tArray]
    []

tArrayL64 :: Class
tArrayL64 =
  coreclass
    "TArrayL64"
    [tArray]
    []

tArrayS :: Class
tArrayS =
  coreclass
    "TArrayS"
    [tArray]
    []

tAtt3D :: Class
tAtt3D =
  coreclass
    "TAtt3D"
    [deletable]
    []

tAttAxis :: Class
tAttAxis =
  coreclass
    "TAttAxis"
    [deletable]
    [ Constructor [] Nothing,
      Virtual FFIInterruptible int_ "GetNdivisions" [] Nothing,
      Virtual FFIInterruptible short_ "GetAxisColor" [] Nothing,
      Virtual FFIInterruptible short_ "GetLabelColor" [] Nothing,
      Virtual FFIInterruptible short_ "GetLabelFont" [] Nothing,
      Virtual FFIInterruptible float_ "GetLabelOffset" [] Nothing,
      Virtual FFIInterruptible float_ "GetLabelSize" [] Nothing,
      Virtual FFIInterruptible float_ "GetTitleOffset" [] Nothing,
      Virtual FFIInterruptible float_ "GetTitleSize" [] Nothing,
      Virtual FFIInterruptible float_ "GetTickLength" [] Nothing,
      Virtual FFIInterruptible short_ "GetTitleFont" [] Nothing,
      -- omit..
      Virtual FFIInterruptible void_ "SetNdivisions" [int "n", bool "optim"] Nothing,
      Virtual FFIInterruptible void_ "SetAxisColor" [short "color"] Nothing,
      Virtual FFIInterruptible void_ "SetLabelColor" [short "color"] Nothing,
      Virtual FFIInterruptible void_ "SetLabelFont" [short "font"] Nothing,
      Virtual FFIInterruptible void_ "SetLabelOffset" [float "offset"] Nothing,
      Virtual FFIInterruptible void_ "SetLabelSize" [float "size"] Nothing,
      Virtual FFIInterruptible void_ "SetTickLength" [float "length"] Nothing,
      Virtual FFIInterruptible void_ "SetTitleOffset" [float "offset"] Nothing,
      Virtual FFIInterruptible void_ "SetTitleSize" [float "size"] Nothing,
      Virtual FFIInterruptible void_ "SetTitleColor" [short "color"] Nothing,
      Virtual FFIInterruptible void_ "SetTitleFont" [short "font"] Nothing
    ]

tAttBBox :: Class
tAttBBox =
  coreclass
    "TAttBBox"
    [deletable]
    []

tAttBBox2D :: Class
tAttBBox2D =
  AbstractClass
    { class_cabal = corecabal,
      class_name = "TAttBBox2D",
      class_parents = [deletable],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs =
        [ Virtual FFIInterruptible (cppclasscopy_ rectangle_t) "GetBBox" [] Nothing,
          Virtual FFIInterruptible void_ "SetBBoxX1" [int "x"] Nothing,
          Virtual FFIInterruptible void_ "SetBBoxX2" [int "x"] Nothing,
          Virtual FFIInterruptible void_ "SetBBoxY1" [int "y"] Nothing,
          Virtual FFIInterruptible void_ "SetBBoxY2" [int "y"] Nothing
        ],
      class_vars = [],
      class_tmpl_funcs = []
    }

tAttCanvas :: Class
tAttCanvas =
  coreclass
    "TAttCanvas"
    [deletable]
    [ Constructor [] Nothing
    ]

tAttFill :: Class
tAttFill =
  coreclass
    "TAttFill"
    [deletable]
    [ Constructor [short "fcolor", short "fstyle"] Nothing,
      Virtual FFIInterruptible void_ "SetFillColor" [int "color"] Nothing,
      Virtual FFIInterruptible void_ "SetFillStyle" [int "style"] Nothing
    ]

tAttLine :: Class
tAttLine =
  coreclass
    "TAttLine"
    [deletable]
    [ Constructor [short "lcolor", short "lstyle", short "lwidth"] Nothing,
      NonVirtual FFIInterruptible int_ "DistancetoLine" [int "px", int "py", double "xp1", double "yp1", double "xp2", double "yp2"] Nothing,
      Virtual FFIInterruptible short_ "GetLineColor" [] Nothing,
      Virtual FFIInterruptible short_ "GetLineStyle" [] Nothing,
      Virtual FFIInterruptible short_ "GetLineWidth" [] Nothing,
      --   , Virtual FFIInterruptible void_ "Modify" []
      Virtual FFIInterruptible void_ "ResetAttLine" [cstring "option"] Nothing,
      -- SaveLineAttributes
      Virtual FFIInterruptible void_ "SetLineAttributes" [] Nothing,
      Virtual FFIInterruptible void_ "SetLineColor" [short "lcolor"] Nothing,
      Virtual FFIInterruptible void_ "SetLineStyle" [short "lstyle"] Nothing,
      Virtual FFIInterruptible void_ "SetLineWidth" [short "lwidth"] Nothing
    ]

tAttMarker :: Class
tAttMarker =
  coreclass
    "TAttMarker"
    [deletable]
    [ Constructor [short "color", short "style", short "msize"] Nothing,
      Virtual FFIInterruptible short_ "GetMarkerColor" [] Nothing,
      Virtual FFIInterruptible short_ "GetMarkerStyle" [] Nothing,
      Virtual FFIInterruptible float_ "GetMarkerSize" [] Nothing,
      -- Modify
      Virtual FFIInterruptible void_ "ResetAttMarker" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "SetMarkerAttributes" [] Nothing,
      Virtual FFIInterruptible void_ "SetMarkerColor" [short "tcolor"] Nothing,
      Virtual FFIInterruptible void_ "SetMarkerStyle" [short "mstyle"] Nothing,
      Virtual FFIInterruptible void_ "SetMarkerSize" [short "msize"] Nothing
    ]

tAttPad :: Class
tAttPad =
  coreclass
    "TAttPad"
    [deletable]
    [ Constructor [] Nothing,
      NonVirtual FFIInterruptible float_ "GetBottomMargin" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetLeftMargin" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetRightMargin" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetTopMargin" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetAfile" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetXfile" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetYfile" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetAstat" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetXstat" [] Nothing,
      NonVirtual FFIInterruptible float_ "GetYstat" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameFillColor" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameLineColor" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameFillStyle" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameLineStyle" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameLineWidth" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameBorderSize" [] Nothing,
      NonVirtual FFIInterruptible short_ "GetFrameBorderMode" [] Nothing,
      Virtual FFIInterruptible void_ "ResetAttPad" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "SetBottomMargin" [float "bottommargin"] Nothing,
      Virtual FFIInterruptible void_ "SetLeftMargin" [float "leftmargin"] Nothing,
      Virtual FFIInterruptible void_ "SetRightMargin" [float "rightmargin"] Nothing,
      Virtual FFIInterruptible void_ "SetTopMargin" [float "topmargin"] Nothing,
      Virtual FFIInterruptible void_ "SetMargin" [float "left", float "right", float "bottom", float "top"] Nothing,
      Virtual FFIInterruptible void_ "SetAfile" [float "afile"] Nothing,
      Virtual FFIInterruptible void_ "SetXfile" [float "xfile"] Nothing,
      Virtual FFIInterruptible void_ "SetYfile" [float "yfile"] Nothing,
      Virtual FFIInterruptible void_ "SetAstat" [float "astat"] Nothing,
      Virtual FFIInterruptible void_ "SetXstat" [float "xstat"] Nothing,
      Virtual FFIInterruptible void_ "SetYstat" [float "ystat"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameFillColor" [short "color"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameLineColor" [short "color"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameFillStyle" [short "styl"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameLineStyle" [short "styl"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameLineWidth" [short "width"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameBorderSize" [short "size"] Nothing,
      NonVirtual FFIInterruptible void_ "SetFrameBorderMode" [int "mode"] Nothing
    ]

{-
tAttParticle :: Class
tAttParticle = coreclass "TAttParticle" [tNamed]
               []
-}

tAttText :: Class
tAttText =
  coreclass
    "TAttText"
    [deletable]
    [ Constructor [int "align", float "angle", short "color", short "font", float "tsize"] Nothing,
      Virtual FFIInterruptible short_ "GetTextAlign" [] Nothing,
      Virtual FFIInterruptible float_ "GetTextAngle" [] Nothing,
      Virtual FFIInterruptible short_ "GetTextColor" [] Nothing,
      Virtual FFIInterruptible short_ "GetTextFont" [] Nothing,
      Virtual FFIInterruptible float_ "GetTextSize" [] Nothing,
      Virtual FFIInterruptible void_ "ResetAttText" [cstring "toption"] Nothing,
      -- SaveTextAttributes
      Virtual FFIInterruptible void_ "SetTextAttributes" [] Nothing,
      Virtual FFIInterruptible void_ "SetTextAlign" [short "align"] Nothing,
      Virtual FFIInterruptible void_ "SetTextAngle" [float "tangle"] Nothing,
      Virtual FFIInterruptible void_ "SetTextColor" [int "tcolor"] Nothing,
      Virtual FFIInterruptible void_ "SetTextFont" [short "tfont"] Nothing,
      Virtual FFIInterruptible void_ "SetTextSize" [float "tsize"] Nothing,
      Virtual FFIInterruptible void_ "SetTextSizePixels" [int "npixels"] Nothing
    ]

----------------
-- starting C --
----------------

tClass :: Class
tClass =
  coreclass
    "TClass"
    [tDictionary]
    []

tCollection :: Class
tCollection =
  coreclass
    "TCollection"
    [tObject]
    []

tColor :: Class
tColor =
  coreclass
    "TColor"
    [tNamed]
    [ Constructor [] (Just "newTColor_"),
      Constructor [float "r", float "g", float "b", float "a"] Nothing,
      Static FFIInterruptible (CPT (CPTClassRef tArrayI) Const) "GetPalette" [] Nothing
    ]

----------------
-- starting D --
----------------

tDatime :: Class
tDatime =
  coreclass
    "TDatime"
    [deletable]
    [ Constructor [int "year", int "month", int "day", int "hour", int "min", int "sec"] Nothing,
      Virtual FFIInterruptible uint_ "Convert" [bool "toGMT"] Nothing,
      NonVirtual FFIInterruptible int_ "GetDay" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetHour" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetMinute" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetSecond" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetYear" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetMonth" [] Nothing,
      Virtual FFIInterruptible void_ "Set" [uint "tloc"] (Just "setTDatime")
    ]

tDictionary :: Class
tDictionary =
  AbstractClass
    { class_cabal = corecabal,
      class_name = "TDictionary",
      class_parents = [tNamed],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = [],
      class_vars = [],
      class_tmpl_funcs = []
    }

tDirectory :: Class
tDirectory =
  coreclass
    "TDirectory"
    [tNamed]
    [ Static FFIInterruptible void_ "AddDirectory" [bool "add"] Nothing,
      Static FFIInterruptible bool_ "AddDirectoryStatus" [] Nothing,
      Virtual FFIInterruptible void_ "Append" [cppclass tObject "obj", bool "replace"] Nothing,
      Virtual FFIInterruptible void_ "Add" [cppclass tObject "obj", bool "replace"] (Just "addD"),
      Virtual FFIInterruptible int_ "AppendKey" [cppclass tKey "key"] Nothing,
      Virtual FFIInterruptible void_ "Close" [cstring "option"] Nothing,
      Virtual FFIInterruptible (cppclass_ tObject) "Get" [cstring "namecycle"] Nothing,
      Virtual FFIInterruptible bool_ "cd" [cstring "path"] (Just "cd_TDirectory")
    ]

----------------
-- starting G --
----------------

tGlobal :: Class
tGlobal =
  coreclass
    "TGlobal"
    [tDictionary]
    []

----------------
-- starting K --
----------------

tKey :: Class
tKey =
  coreclass
    "TKey"
    [tNamed]
    [ Constructor
        [ cstring "name",
          cstring "title",
          cppclass tClass "cl",
          int "nbytes",
          cppclass tDirectory "motherDir"
        ]
        Nothing
    ]

----------------
-- starting M --
----------------

tMutex :: Class
tMutex =
  coreclass
    "TMutex"
    [tVirtualMutex]
    [ Constructor [bool "recursive"] Nothing
    ]

----------------
-- starting N --
----------------

tNamed :: Class
tNamed =
  coreclass
    "TNamed"
    [tObject]
    [ Constructor [cstring "name", cstring "title"] Nothing,
      Virtual FFIInterruptible void_ "SetName" [cstring "name"] Nothing,
      Virtual FFIInterruptible void_ "SetNameTitle" [cstring "name", cstring "title"] Nothing,
      Virtual FFIInterruptible void_ "SetTitle" [cstring "name"] Nothing
    ]

----------------
-- starting O --
----------------

tObjArray :: Class
tObjArray =
  coreclass
    "TObjArray"
    [tSeqCollection]
    []

tObject :: Class
tObject =
  coreclass
    "TObject"
    [deletable]
    [ Constructor [] Nothing,
      Virtual FFIInterruptible void_ "Clear" [cstring "option"] Nothing,
      -- , Virtual FFIInterruptible int_ "DistancetoPrimitive" [int "px", int "py"]
      Virtual FFIInterruptible void_ "Draw" [cstring "option"] Nothing,
      -- , Virtual FFIInterruptible void_ "ExecuteEvent" [int "event", int "px", int "py"]
      Virtual FFIInterruptible (cppclass_ tObject) "FindObject" [cstring "name"] Nothing,
      Virtual FFIInterruptible cstring_ "GetName" [] Nothing,
      Virtual FFIInterruptible (cppclass_ tClass) "IsA" [] Nothing,
      Virtual FFIInterruptible void_ "Paint" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "Print" [cstring "option"] (Just "printObj"),
      Virtual FFIInterruptible void_ "SaveAs" [cstring "filename", cstring "option"] Nothing,
      Virtual FFIInterruptible int_ "Write" [cstring "name", int "option", int "bufsize"] Nothing,
      Virtual FFIInterruptible int_ "Write" [] (Just "Write_"),
      Static FFIInterruptible bool_ "GetObjectStat" [] Nothing
    ]

----------------
-- starting Q --
----------------

tQObject :: Class
tQObject =
  coreclass
    "TQObject"
    [deletable]
    []

----------------
-- starting R --
----------------

tROOT :: Class
tROOT =
  coreclass
    "TROOT"
    [tDirectory]
    [ NonVirtual FFIInterruptible (cppclass_ tGlobal) "GetGlobal" [cstring "name", bool "load"] Nothing,
      Static FFIInterruptible bool_ "Initialized" [] Nothing
    ]

----------------
-- starting S --
----------------

tSeqCollection :: Class
tSeqCollection =
  coreclass
    "TSeqCollection"
    [tCollection]
    []

tString :: Class
tString =
  coreclass
    "TString"
    []
    [ Constructor [cstring "s"] Nothing
    ]

tStyle :: Class
tStyle =
  coreclass
    "TStyle"
    [tNamed, tAttLine, tAttFill, tAttMarker, tAttText]
    [ NonVirtual FFIInterruptible void_ "SetCanvasPreferGL" [bool "prefer"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptDate" [int "optdate"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptFile" [int "file"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptFit" [int "mode"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptLogx" [int "logx"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptLogy" [int "logy"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptLogz" [int "logz"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptStat" [int "mode"] Nothing,
      NonVirtual FFIInterruptible void_ "SetOptTitle" [int "tit"] Nothing,
      NonVirtual FFIInterruptible void_ "SetPalette" [int "ncolors"] Nothing
    ]

tSystem :: Class
tSystem =
  coreclass
    "TSystem"
    [tNamed]
    [ Virtual FFIInterruptible bool_ "ProcessEvents" [] Nothing
    ]

----------------
-- starting V --
----------------

tVirtualMutex :: Class
tVirtualMutex =
  AbstractClass
    { class_cabal = corecabal,
      class_name = "TVirtualMutex",
      class_parents = [deletable],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs =
        [ Virtual FFIInterruptible int_ "CleanUp" [] Nothing,
          Virtual FFIInterruptible self_ "Factory" [bool "recursive"] Nothing,
          Virtual FFIInterruptible int_ "Lock" [] Nothing,
          Virtual FFIInterruptible int_ "TryLock" [] Nothing,
          Virtual FFIInterruptible int_ "UnLock" [] Nothing
        ],
      class_vars = [],
      class_tmpl_funcs = []
    }

tVirtualPad :: Class
tVirtualPad =
  coreclass
    "TVirtualPad"
    [tObject, tAttLine, tAttFill, tAttPad, tQObject]
    [ Virtual FFIInterruptible self_ "cd" [int "subpadnumber"] Nothing,
      Virtual FFIInterruptible void_ "Divide" [int "nx", int "ny", float "xmargin", float "ymargin", int "color"] (Just "divide_tvirtualpad"),
      Virtual FFIInterruptible void_ "Modified" [bool "flag"] Nothing,
      Virtual FFIInterruptible void_ "Range" [double "x1", double "y1", double "x2", double "y2"] Nothing,
      Virtual FFIInterruptible void_ "SetLogx" [int "value"] Nothing,
      Virtual FFIInterruptible void_ "SetLogy" [int "value"] Nothing,
      Virtual FFIInterruptible void_ "SetLogz" [int "value"] Nothing,
      Virtual FFIInterruptible void_ "Update" [] Nothing
    ]

core_classes :: [Class]
core_classes =
  [ rectangle_t,
    tApplication,
    tArray,
    tArrayC,
    tArrayD,
    tArrayF,
    tArrayI,
    tArrayL,
    tArrayL64,
    tArrayS,
    tAtt3D,
    tAttAxis,
    tAttBBox,
    tAttBBox2D,
    tAttCanvas,
    tAttFill,
    tAttLine,
    tAttMarker,
    tAttPad,
    tAttText,
    tClass,
    tCollection,
    tColor,
    tDatime,
    tDictionary,
    tDirectory,
    tGlobal,
    tKey,
    tMutex,
    tNamed,
    tObjArray,
    tObject,
    tQObject,
    tROOT,
    tSeqCollection,
    tStyle,
    tSystem,
    tVirtualMutex,
    tVirtualPad
  ]

core_topfunctions :: [TopLevel]
core_topfunctions =
  [ TLOrdinary (TopLevelFunction FFIInterruptible (cppclass_ tROOT) "GetROOT" [] Nothing),
    TLOrdinary (TopLevelVariable (cppclass_ tROOT) "gROOT" Nothing),
    TLOrdinary (TopLevelVariable (cppclass_ tSystem) "gSystem" Nothing),
    TLOrdinary (TopLevelVariable (cppclass_ tStyle) "gStyle" Nothing)
  ]

core_headers :: [(ModuleUnit, ModuleUnitImports)]
core_headers =
  [ modImports "Rectangle_t" [] ["GuiTypes.h"],
    modImports "TApplication" ["ROOT"] ["TApplication.h"],
    modImports "TArray" ["ROOT"] ["TArray.h"],
    modImports "TArrayC" ["ROOT"] ["TArrayC.h"],
    modImports "TArrayD" ["ROOT"] ["TArrayD.h"],
    modImports "TArrayF" ["ROOT"] ["TArrayF.h"],
    modImports "TArrayI" ["ROOT"] ["TArrayI.h"],
    modImports "TArrayL" ["ROOT"] ["TArrayL.h"],
    modImports "TArrayL64" ["ROOT"] ["TArrayL64.h"],
    modImports "TArrayS" ["ROOT"] ["TArrayS.h"],
    modImports "TAtt3D" ["ROOT"] ["TAtt3D.h"],
    modImports "TAttAxis" ["ROOT"] ["TAttAxis.h"],
    modImports "TAttBBox" ["ROOT"] ["TAttBBox.h"],
    modImports "TAttBBox2D" ["ROOT"] ["TAttBBox2D.h"],
    modImports "TAttCanvas" ["ROOT"] ["TAttCanvas.h"],
    modImports "TAttFill" ["ROOT"] ["TAttFill.h"],
    modImports "TAttLine" ["ROOT"] ["TAttLine.h"],
    modImports "TAttMarker" ["ROOT"] ["TAttMarker.h"],
    modImports "TAttPad" ["ROOT"] ["TAttPad.h"],
    modImports "TAttText" ["ROOT"] ["TAttText.h"],
    modImports "TClass" ["ROOT"] ["TClass.h"],
    modImports "TCollection" ["ROOT"] ["TCollection.h"],
    modImports "TColor" ["ROOT"] ["TColor.h"],
    modImports "TDatime" ["ROOT"] ["TDatime.h"],
    modImports "TDictionary" ["ROOT"] ["TDictionary.h"],
    modImports "TDirectory" ["ROOT"] ["TDirectory.h"],
    modImports "TGlobal" ["ROOT"] ["TGlobal.h"],
    modImports "TKey" ["ROOT"] ["TKey.h"],
    modImports "TMutex" ["ROOT"] ["TMutex.h"],
    modImports "TNamed" ["ROOT"] ["TNamed.h"],
    modImports "TObjArray" ["ROOT"] ["TObjArray.h"],
    modImports "TObject" ["ROOT"] ["TObject.h"],
    modImports "TQObject" ["ROOT"] ["TQObject.h"],
    modImports "TROOT" ["ROOT"] ["TROOT.h"],
    modImports "TSeqCollection" ["ROOT"] ["TSeqCollection.h"],
    modImports "TStyle" ["ROOT"] ["TStyle.h"],
    modImports "TSystem" ["ROOT"] ["TSystem.h"],
    modImports "TVirtualMutex" ["ROOT"] ["TVirtualMutex.h"],
    modImports "TVirtualPad" ["ROOT"] ["TVirtualPad.h"]
  ]

core_extraLib :: [String]
core_extraLib = []

core_extraDep :: [(String, [String])]
core_extraDep = []
