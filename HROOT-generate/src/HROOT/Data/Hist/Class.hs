{-# LANGUAGE OverloadedStrings #-}

module HROOT.Data.Hist.Class where

import FFICXX.Generate.Code.Primitive
  ( bool,
    bool_,
    cppclass,
    cppclass_,
    cstring,
    double,
    double_,
    doublep,
    float,
    float_,
    int,
    int_,
    self_,
    short,
    short_,
    void_,
  )
import FFICXX.Generate.Type.Cabal (BuildType (..), Cabal (..), CabalName (..))
import FFICXX.Generate.Type.Class
  ( Class (..),
    Function (..),
    ProtectedMethod (..),
    TopLevel (..),
  )
import FFICXX.Generate.Type.Config
  ( ModuleUnit (..),
    ModuleUnitImports (..),
    modImports,
  )
import FFICXX.Runtime.Types (FFISafety (..))
import HROOT.Data.Core.Class
  ( tArrayC,
    tArrayD,
    tArrayF,
    tArrayI,
    tArrayS,
    tAtt3D,
    tAttAxis,
    tAttFill,
    tAttLine,
    tAttMarker,
    tDirectory,
    tNamed,
    tObjArray,
    tObject,
  )

histcabal :: Cabal
histcabal =
  Cabal
    { cabal_pkgname = CabalName "HROOT-hist",
      cabal_version = "0.10.0.3",
      cabal_cheaderprefix = "HROOTHist",
      cabal_moduleprefix = "HROOT.Hist",
      cabal_additional_c_incs = [],
      cabal_additional_c_srcs = [],
      cabal_additional_pkgdeps = [CabalName "stdcxx", CabalName "HROOT-core"],
      cabal_license = Nothing,
      cabal_licensefile = Nothing,
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Custom [CabalName "Cabal", CabalName "base", CabalName "process"]
    }

histclass :: String -> [Class] -> ProtectedMethod -> [Function] -> Class
histclass n ps protect fs =
  Class
    { class_cabal = histcabal,
      class_name = n,
      class_parents = ps,
      class_protected = protect,
      class_alias = Nothing,
      class_funcs = fs,
      class_vars = [],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

----------------
-- starting A --
----------------

tAxis :: Class
tAxis =
  histclass
    "TAxis"
    [tNamed, tAttAxis]
    (Protected [])
    [ Constructor [int "nbins", double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible int_ "FindBin" [double "x"] (Just "findBinTAxis"),
      Virtual FFIInterruptible int_ "FindFixBin" [double "x"] (Just "findFixBinTAxis"),
      Virtual FFIInterruptible double_ "GetBinCenter" [int "bin"] (Just "getBinCenterTAxis"),
      Virtual FFIInterruptible double_ "GetBinCenterLog" [int "bin"] Nothing,
      -- , Virtual FFIInterruptible double_ "GetBinLabel" [int "bin"] Nothing
      Virtual FFIInterruptible double_ "GetBinUpEdge" [int "bin"] Nothing,
      -- GetCenter
      NonVirtual FFIInterruptible bool_ "GetCenterLabels" [] Nothing,
      NonVirtual FFIInterruptible bool_ "GetCenterTitle" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetFirst" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetLast" [] Nothing,
      -- GetLowEdge
      NonVirtual FFIInterruptible int_ "GetNbins" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tArrayD) "GetXbins" [] Nothing,
      NonVirtual FFIInterruptible double_ "GetXmax" [] Nothing,
      NonVirtual FFIInterruptible double_ "GetXmin" [] Nothing,
      Virtual FFIInterruptible void_ "SetLimits" [double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible void_ "SetTimeDisplay" [int "value"] Nothing,
      Virtual FFIInterruptible void_ "SetTimeFormat" [cstring "format"] Nothing,
      Virtual FFIInterruptible void_ "SetTimeOffset" [double "toffset", cstring "option"] Nothing
    ]

----------------
-- starting F --
----------------

{-
tF1 :: Class
tF1 =
  histclass "TF1" [tAttLine, tAttFill, tAttMarker] mempty
  [ Constructor [cstring "name",cstring "formula",double "xmin",double "xmax"] Nothing
  ]
-}

tF1 :: Class
tF1 =
  histclass
    "TF1"
    [tAttLine, tAttFill, tAttMarker]
    (Protected [])
    [ Constructor [cstring "name", cstring "formula", double "xmin", double "xmax"] Nothing,
      -- Browse
      Virtual FFIInterruptible double_ "Derivative" [double "x", doublep "params", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "Derivative2" [double "x", doublep "params", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "Derivative3" [double "x", doublep "params", double "epsilon"] Nothing,
      Static FFIInterruptible double_ "DerivativeError" [] Nothing,
      -- DerivativeError
      Virtual FFIInterruptible self_ "DrawCopy" [cstring "option"] (Just "drawCopyTF1"),
      Virtual FFIInterruptible (cppclass_ tObject) "DrawDerivative" [cstring "option"] Nothing,
      Virtual FFIInterruptible (cppclass_ tObject) "DrawIntegral" [cstring "option"] Nothing,
      -- , Virtual FFIInterruptible void_ "DrawF1" [cstring "formula", double "xmin", double "xmax", cstring "option"] Nothing
      Virtual FFIInterruptible void_ "FixParameter" [int "ipar", double "value"] Nothing,
      NonVirtual FFIInterruptible double_ "GetChisquare" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1) "GetHistogram" [] Nothing,
      Virtual FFIInterruptible double_ "GetMaximum" [double "xmin", double "xmax", double "epsilon", double "maxiter", bool "logx"] (Just "getMaximumTF1"),
      Virtual FFIInterruptible double_ "GetMinimum" [double "xmin", double "xmax", double "epsilon", double "maxiter", bool "logx"] (Just "getMinimumTF1"),
      Virtual FFIInterruptible double_ "GetMaximumX" [double "xmin", double "xmax", double "epsilon", double "maxiter", bool "logx"] Nothing,
      Virtual FFIInterruptible double_ "GetMinimumX" [double "xmin", double "xmax", double "epsilon", double "maxiter", bool "logx"] Nothing,
      Virtual FFIInterruptible int_ "GetNDF" [] Nothing,
      Virtual FFIInterruptible int_ "GetNpx" [] Nothing,
      -- GetMethodCall
      Virtual FFIInterruptible int_ "GetNumberFreeParameters" [] Nothing,
      Virtual FFIInterruptible int_ "GetNumberFitPoints" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tObject) "GetParent" [] Nothing,
      Virtual FFIInterruptible double_ "GetParError" [int "ipar"] Nothing,
      -- GetParErrors
      -- GetParLiits
      Virtual FFIInterruptible double_ "GetProb" [] Nothing,
      Virtual FFIInterruptible int_ "GetQuantiles" [int "nprobSum", doublep "q", doublep "probSum"] (Just "getQuantilesTF1"),
      Virtual FFIInterruptible double_ "GetRandom" [double "xmin", double "xmax"] (Just "getRandomTF1"),
      -- GetRange
      Virtual FFIInterruptible double_ "GetSave" [doublep "x"] Nothing,
      Virtual FFIInterruptible double_ "GetX" [double "y", double "xmin", double "xmax", double "epsilon", int "maxiter"] Nothing,
      Virtual FFIInterruptible double_ "GetXmin" [] Nothing,
      Virtual FFIInterruptible double_ "GetXmax" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetXaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetYaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetZaxis" [] Nothing,
      Virtual FFIInterruptible double_ "GradientPar" [int "ipar", doublep "x", double "eps"] Nothing,
      Virtual FFIInterruptible void_ "InitArgs" [doublep "x", doublep "params"] Nothing,
      Static FFIInterruptible void_ "InitStandardFunctions" [] Nothing,
      Virtual FFIInterruptible double_ "Integral" [double "a", double "b", double "epsilon"] (Just "IntegralTF1"),
      Virtual FFIInterruptible double_ "IntegralError" [double "a", double "b", doublep "params", doublep "covmat", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "IntegralFast" [int "num", doublep "x", doublep "w", double "a", double "b", doublep "params", double "epsilon"] Nothing,
      -- IntegralMultiple
      Virtual FFIInterruptible bool_ "IsInside" [doublep "x"] Nothing,
      Virtual FFIInterruptible void_ "ReleaseParameter" [int "ipar"] Nothing,
      Virtual FFIInterruptible void_ "SetChisquare" [double "chi2"] Nothing,
      -- SetFitResult
      Virtual FFIInterruptible void_ "SetMaximum" [double "maximum"] (Just "setMaximumTF1"),
      Virtual FFIInterruptible void_ "SetMinimum" [double "minimum"] (Just "setMinimumTF1"),
      Virtual FFIInterruptible void_ "SetNDF" [int "ndf"] Nothing,
      Virtual FFIInterruptible void_ "SetNumberFitPoints" [int "npfits"] Nothing,
      Virtual FFIInterruptible void_ "SetNpx" [int "npx"] Nothing,
      Virtual FFIInterruptible void_ "SetParError" [int "ipar", double "error"] Nothing,
      Virtual FFIInterruptible void_ "SetParErrors" [doublep "errors"] Nothing,
      Virtual FFIInterruptible void_ "SetParLimits" [int "ipar", double "parmin", double "parmax"] Nothing,
      Virtual FFIInterruptible void_ "SetParent" [cppclass tObject "parent"] Nothing,
      Virtual FFIInterruptible void_ "SetRange" [double "xmin", double "xmax"] (Just "setRange1"),
      Virtual FFIInterruptible void_ "SetRange" [double "xmin", double "xmax", double "ymin", double "ymax"] (Just "setRange2"),
      Virtual FFIInterruptible void_ "SetRange" [double "xmin", double "xmax", double "ymin", double "ymax", double "zmin", double "zmax"] (Just "setRange3"),
      Virtual FFIInterruptible void_ "SetSavedPoint" [int "point", double "value"] Nothing,
      Static FFIInterruptible (cppclass_ tF1) "GetCurrent" [] Nothing,
      Static FFIInterruptible void_ "AbsValue" [bool "reject"] Nothing,
      Static FFIInterruptible void_ "RejectPoint" [bool "reject"] Nothing,
      Static FFIInterruptible bool_ "RejectedPoint" [] Nothing,
      Static FFIInterruptible void_ "SetCurrent" [cppclass tF1 "f1"] Nothing,
      -- RejectPoint
      -- RejectedPoint
      -- SetCurrent
      Virtual FFIInterruptible double_ "Moment" [double "n", double "a", double "b", doublep "params", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "CentralMoment" [double "n", double "a", double "b", doublep "params", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "Mean" [double "a", double "b", doublep "params", double "epsilon"] Nothing,
      Virtual FFIInterruptible double_ "Variance" [double "a", double "b", doublep "params", double "epsilon"] Nothing,
      Static FFIInterruptible void_ "CalcGaussLegendreSamplingPoints" [int "num", doublep "x", doublep "w", double "eps"] Nothing
    ]

tFitResult :: Class
tFitResult =
  histclass
    "TFitResult"
    [tNamed]
    (Protected []) -- rootFitFitResult
    []

tFitResultPtr :: Class
tFitResultPtr =
  histclass
    "TFitResultPtr"
    []
    (Protected [])
    [ NonVirtual FFIInterruptible (cppclass_ tFitResult) "Get" [] Nothing
    ]

{-
tFormula :: Class
tFormula = histclass "TFormula" [tNamed] mempty
           [ Constructor [cstring "name", cstring "formula"] Nothing
           , NonVirtual FFIInterruptible void_ "Optimize" [] Nothing
           -- Analyze
           -- AnalyzeFunction
           -- , Virtual FFIInterruptible int_ "Compile" [cstring "expression"] Nothing
           , Virtual FFIInterruptible void_ "Clear" [cstring "option"] Nothing
           -- DefinedString
           , Virtual FFIInterruptible double_ "DefinedValue" [int "code"] Nothing
           -- DefinedVariable
           , Virtual FFIInterruptible double_ "Eval" [double "x", double "y", double "z", double "t"] Nothing
           -- , Virtual FFIInterruptible double_ "EvalParOld" [doublep "x", doublep "params"] Nothing
           , Virtual FFIInterruptible double_ "EvalPar" [doublep "x", doublep "params"] Nothing
           -- GetLinearPart
           , Virtual FFIInterruptible int_ "GetNdim" [] Nothing
           , Virtual FFIInterruptible int_ "GetNpar" [] Nothing
           , Virtual FFIInterruptible int_ "GetNumber" [] Nothing
           -- GetExpFormula
           , NonVirtual FFIInterruptible double_ "GetParameter"    [cstring "name" ] Nothing
           -- GetParameters
           -- GetParName
           , Virtual FFIInterruptible int_   "GetParNumber" [cstring "name"] Nothing
           , Virtual FFIInterruptible bool_  "IsLinear" [] Nothing
           -- , Virtual FFIInterruptible bool_  "IsNormalized" [] Nothing
           -- ProcessLinear
           -- , Virtual FFIInterruptible void_  "SetNumber" [int "number"] Nothing
           , Virtual FFIInterruptible void_  "SetParameter" [cstring "name", double "parvalue"] Nothing
           , Virtual FFIInterruptible void_  "SetParameters" [doublep "params"] Nothing
           , Virtual FFIInterruptible void_  "SetParName"  [int "ipar", cstring "name"] Nothing
           , Virtual FFIInterruptible void_  "SetParNames" [cstring "name0", cstring "name1", cstring "name2"
                                          ,cstring "name3", cstring "name4", cstring "name5"
                                          ,cstring "name6", cstring "name7", cstring "name8"
                                          ,cstring "name9", cstring "name10" ] Nothing
           , Virtual FFIInterruptible void_  "Update" [] Nothing
           -- SetMaxima
           ]

-}

----------------
-- starting G --
----------------

tGraph :: Class
tGraph =
  histclass
    "TGraph"
    [tNamed, tAttLine, tAttFill, tAttMarker]
    (Protected [])
    [ Constructor [int "n", doublep "x", doublep "y"] Nothing,
      Virtual FFIInterruptible void_ "Apply" [cppclass tF1 "f"] Nothing,
      Virtual FFIInterruptible double_ "Chisquare" [cppclass tF1 "f1"] Nothing,
      -- CompareArg
      -- CompareX
      -- CompareY
      -- CompareRadius
      -- ComputeRange
      Virtual FFIInterruptible void_ "DrawGraph" [int "n", doublep "x", doublep "y", cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "DrawPanel" [] (Just "drawPanelTGraph"),
      -- Eval
      Virtual FFIInterruptible void_ "Expand" [int "newsize", int "step"] Nothing,
      -- Fit
      Virtual FFIInterruptible void_ "FitPanel" [] (Just "FitPanelTGraph"),
      NonVirtual FFIInterruptible bool_ "GetEditable" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tF1) "GetFunction" [cstring "name"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1F) "GetHistogram" [] Nothing,
      -- , NonVirtual FFIInterruptible (cppclass_ "TList") "GetListOfFunctions" []
      Virtual FFIInterruptible double_ "GetCorrelationFactor" [] (Just "getCorrelationFactorTGraph"),
      Virtual FFIInterruptible double_ "GetCovariance" [] (Just "getCovarianceTGraph"),
      Virtual FFIInterruptible double_ "GetMean" [int "axis"] (Just "getMeanTGraph"),
      Virtual FFIInterruptible double_ "GetRMS" [int "axis"] (Just "getRMSTGraph"),
      NonVirtual FFIInterruptible int_ "GetMaxSize" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetN" [] Nothing,
      Virtual FFIInterruptible double_ "GetErrorX" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetErrorY" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetErrorXhigh" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetErrorXlow" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetErrorYhigh" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetErrorYlow" [int "bin"] Nothing,
      -- GetX
      -- GetY
      -- GetEX
      -- GetEY
      -- omit..
      NonVirtual FFIInterruptible double_ "GetMaximum" [] Nothing,
      NonVirtual FFIInterruptible double_ "GetMinimum" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetXaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetYaxis" [] Nothing,
      -- GetPoint
      Virtual FFIInterruptible void_ "InitExpo" [double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible void_ "InitGaus" [double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible void_ "InitPolynom" [double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible int_ "InsertPoint" [] Nothing,
      Virtual FFIInterruptible double_ "Integral" [int "first", int "last"] (Just "integralTGraph"),
      Virtual FFIInterruptible bool_ "IsEditable" [] Nothing,
      Virtual FFIInterruptible int_ "IsInside" [double "x", double "y"] (Just "isInsideTGraph"),
      Virtual FFIInterruptible void_ "LeastSquareFit" [int "m", doublep "a", double "xmin", double "xmax"] Nothing,
      -- LeastSquareLinearFit
      NonVirtual FFIInterruptible void_ "PaintGraph" [int "npoints", doublep "x", doublep "y", cstring "chopt"] Nothing,
      NonVirtual FFIInterruptible void_ "PaintGrapHist" [int "npoints", doublep "x", doublep "y", cstring "chopt"] Nothing,
      Virtual FFIInterruptible void_ "PaintStats" [cppclass tF1 "fit"] Nothing,
      Virtual FFIInterruptible int_ "RemovePoint" [int "ipoint"] Nothing,
      Virtual FFIInterruptible void_ "SetEditable" [bool "editable"] Nothing,
      Virtual FFIInterruptible void_ "SetHistogram" [cppclass tH1F "h"] Nothing,
      Virtual FFIInterruptible void_ "SetMaximum" [double "maximum"] (Just "setMaximumTGraph"),
      Virtual FFIInterruptible void_ "SetMinimum" [double "minimum"] (Just "setMinimumTGraph"),
      Virtual FFIInterruptible void_ "Set" [int "n"] Nothing,
      Virtual FFIInterruptible void_ "SetPoint" [int "i", double "x", double "y"] Nothing
      -- Zero
    ]

tGraph2D :: Class
tGraph2D =
  histclass
    "TGraph2D"
    [tNamed, tAttLine, tAttFill, tAttMarker]
    (Protected [])
    [ Constructor [] (Just "newTGraph2D_"),
      Constructor [int "n", doublep "x", doublep "y", doublep "z"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetXaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetYaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetZaxis" [] Nothing,
      Virtual FFIInterruptible void_ "Set" [int "n"] (Just "SetN"),
      NonVirtual FFIInterruptible void_ "SetMaximum" [double "x"] Nothing,
      NonVirtual FFIInterruptible void_ "SetMinimum" [double "x"] Nothing,
      Virtual FFIInterruptible void_ "SetPoint" [int "i", double "x", double "y", double "z"] (Just "SetPointXYZ")
    ]

tGraphAsymmErrors :: Class
tGraphAsymmErrors =
  histclass
    "TGraphAsymmErrors"
    [tGraph]
    (Protected [])
    [ Constructor [int "n", doublep "x", doublep "y", doublep "exl", doublep "exh", doublep "eyl", doublep "eyh"] Nothing,
      Virtual FFIInterruptible void_ "SetPointError" [int "i", double "exl", double "exh", double "eyl", double "eyh"] (Just "SetPointErrorA")
    ]

tGraphBentErrors :: Class
tGraphBentErrors =
  histclass
    "TGraphBentErrors"
    [tGraph]
    (Protected [])
    [ Constructor [int "n", doublep "x", doublep "y", doublep "exl", doublep "exh", doublep "eyl", doublep "eyh", doublep "exld", doublep "exhd", doublep "eyld", doublep "eyhd"] Nothing
    ]

tGraphErrors :: Class
tGraphErrors =
  histclass
    "TGraphErrors"
    [tGraph]
    (Protected [])
    [ Constructor [int "n", doublep "x", doublep "y", doublep "ex", doublep "ey"] Nothing,
      Virtual FFIInterruptible void_ "SetPointError" [int "i", double "ex", double "ey"] Nothing
    ]

----------------
-- starting H --
----------------

tH1 :: Class
tH1 =
  histclass
    "TH1"
    [tNamed, tAttLine, tAttFill, tAttMarker]
    (Protected [])
    [ Virtual FFIInterruptible void_ "Add" [cppclass tH1 "h1", double "c1"] Nothing,
      Virtual FFIInterruptible void_ "AddBinContent" [int "bin", double "w"] Nothing,
      Virtual FFIInterruptible double_ "Chi2Test" [cppclass tH1 "h2", cstring "option", doublep "res"] Nothing,
      -- , Virtual FFIInterruptible double_ "ComputeIntegral" [] Nothing
      Virtual FFIInterruptible void_ "DirectoryAutoAdd" [cppclass tDirectory "dir"] Nothing,
      Virtual FFIInterruptible void_ "Divide" [cppclass tH1 "h1", cppclass tH1 "h2", double "c1", double "c2", cstring "option"] Nothing,
      Virtual FFIInterruptible self_ "DrawCopy" [cstring "option"] (Just "drawCopyTH1"),
      Virtual FFIInterruptible (cppclass_ tH1) "DrawNormalized" [cstring "option", double "norm"] Nothing,
      Virtual FFIInterruptible void_ "DrawPanel" [] (Just "drawPanelTH1"),
      Virtual FFIInterruptible int_ "BufferEmpty" [int "action"] Nothing,
      Virtual FFIInterruptible void_ "Eval" [cppclass tF1 "f1", cstring "option"] (Just "evalF"),
      Virtual FFIInterruptible (cppclass_ tH1) "FFT" [cppclass tH1 "h_output", cstring "option"] Nothing,
      Virtual FFIInterruptible int_ "Fill" [double "x"] (Just "fill1"),
      Virtual FFIInterruptible int_ "Fill" [double "x", double "w"] (Just "fill1w"),
      Virtual FFIInterruptible void_ "FillN" [int "ntimes", doublep "x", doublep "w", int "stride"] (Just "fillN1"),
      Virtual FFIInterruptible void_ "FillRandom" [cppclass tH1 "h", int "ntimes"] Nothing,
      Virtual FFIInterruptible int_ "FindBin" [double "x", double "y", double "z"] Nothing,
      Virtual FFIInterruptible int_ "FindFixBin" [double "x", double "y", double "z"] Nothing,
      Virtual FFIInterruptible int_ "FindFirstBinAbove" [double "threshold", int "axis"] Nothing,
      Virtual FFIInterruptible int_ "FindLastBinAbove" [double "threshold", int "axis"] Nothing,
      -- Fit
      Virtual FFIInterruptible void_ {- (cppclass_ tFitResultPtr) -} "Fit" [cppclass tF1 "f1", cstring "option", cstring "goption", double "xmin", double "xmax"] Nothing,
      Virtual FFIInterruptible void_ "FitPanel" [] (Just "FitPanelTH1"),
      NonVirtual FFIInterruptible self_ "GetAsymmetry" [cppclass tH1 "h2", double "c2", double "dc2"] Nothing,
      NonVirtual FFIInterruptible int_ "GetBufferLength" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetBufferSize" [] Nothing,
      -- GetBuffer
      Static FFIInterruptible int_ "GetDefaultBufferSize" [] Nothing,
      -- GetIntegral
      -- GetListOfFunctions
      Virtual FFIInterruptible int_ "GetNdivisions" [cstring "axis"] (Just "getNdivisionA"),
      Virtual FFIInterruptible short_ "GetAxisColor" [cstring "axis"] (Just "getAxisColorA"),
      Virtual FFIInterruptible short_ "GetLabelColor" [cstring "axis"] (Just "getLabelColorA"),
      Virtual FFIInterruptible short_ "GetLabelFont" [cstring "axis"] (Just "getLabelFontA"),
      Virtual FFIInterruptible float_ "GetLabelOffset" [cstring "axis"] (Just "getLabelOffsetA"),
      Virtual FFIInterruptible float_ "GetLabelSize" [cstring "axis"] (Just "getLabelSizeA"),
      Virtual FFIInterruptible short_ "GetTitleFont" [cstring "axis"] (Just "getTitleFontA"),
      Virtual FFIInterruptible float_ "GetTitleOffset" [cstring "axis"] (Just "getTitleOffsetA"),
      Virtual FFIInterruptible float_ "GetTitleSize" [cstring "axis"] (Just "getTitleSizeA"),
      Virtual FFIInterruptible float_ "GetTickLength" [cstring "axis"] (Just "getTickLengthA"),
      Virtual FFIInterruptible float_ "GetBarOffset" [] Nothing,
      Virtual FFIInterruptible float_ "GetBarWidth" [] Nothing,
      Virtual FFIInterruptible int_ "GetContour" [doublep "levels"] Nothing,
      Virtual FFIInterruptible double_ "GetContourLevel" [int "level"] Nothing,
      Virtual FFIInterruptible double_ "GetContourLevelPad" [int "level"] Nothing,
      Virtual FFIInterruptible int_ "GetBin" [int "binx", int "biny", int "binz"] Nothing,
      -- GetBinXYZ
      Virtual FFIInterruptible double_ "GetBinCenter" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetBinContent" [int "binx"] (Just "GetBinContent1"),
      Virtual FFIInterruptible double_ "GetBinContent" [int "binx", int "biny"] (Just "GetBinContent2"),
      Virtual FFIInterruptible double_ "GetBinContent" [int "binx", int "biny", int "binz"] (Just "GetBinContent3"),
      Virtual FFIInterruptible double_ "GetBinError" [int "binx"] (Just "GetBinError1"),
      Virtual FFIInterruptible double_ "GetBinError" [int "binx", int "biny"] (Just "GetBinError2"),
      Virtual FFIInterruptible double_ "GetBinError" [int "binx", int "biny", int "binz"] (Just "GetBinError3"),
      Virtual FFIInterruptible double_ "GetBinLowEdge" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "GetBinWidth" [int "bin"] Nothing,
      -- GetBinWidthContent
      Virtual FFIInterruptible double_ "GetCellContent" [int "binx", int "biny"] Nothing,
      Virtual FFIInterruptible double_ "GetCellError" [int "binx", int "biny"] Nothing,
      -- GetCenter
      Static FFIInterruptible bool_ "GetDefaultSumw2" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tDirectory) "GetDirectory" [] Nothing,
      Virtual FFIInterruptible double_ "GetEntries" [] Nothing,
      Virtual FFIInterruptible double_ "GetEffectiveEntries" [] Nothing,
      Virtual FFIInterruptible (cppclass_ tF1) "GetFunction" [cstring "name"] Nothing,
      Virtual FFIInterruptible int_ "GetDimension" [] Nothing,
      Virtual FFIInterruptible double_ "GetKurtosis" [int "axis"] Nothing,
      Virtual FFIInterruptible void_ "GetLowEdge" [doublep "edge"] Nothing,
      Virtual FFIInterruptible double_ "GetMaximum" [double "maxval"] (Just "getMaximumTH1"),
      Virtual FFIInterruptible int_ "GetMaximumBin" [] Nothing,
      Virtual FFIInterruptible double_ "GetMaximumStored" [] Nothing,
      Virtual FFIInterruptible double_ "GetMinimum" [double "minval"] (Just "getMinimumTH1"),
      Virtual FFIInterruptible int_ "GetMinimumBin" [] Nothing,
      Virtual FFIInterruptible double_ "GetMinimumStored" [] Nothing,
      Virtual FFIInterruptible double_ "GetMean" [int "axis"] Nothing,
      Virtual FFIInterruptible double_ "GetMeanError" [int "axis"] Nothing,
      Virtual FFIInterruptible double_ "GetNbinsX" [] Nothing,
      Virtual FFIInterruptible double_ "GetNbinsY" [] Nothing,
      Virtual FFIInterruptible double_ "GetNbinsZ" [] Nothing,
      -- GetObjectInfo
      -- GetOption
      -- , Virtual FFIInterruptible (cppclass_ "TVirtualHistPainter") "GetPainter" [cstring "option"]
      Virtual FFIInterruptible int_ "GetQuantiles" [int "nprobSum", doublep "q", doublep "pbSum"] (Just "getQuantilesTH1"),
      Virtual FFIInterruptible double_ "GetRandom" [] Nothing,
      Virtual FFIInterruptible void_ "GetStats" [doublep "stats"] Nothing,
      Virtual FFIInterruptible double_ "GetSumOfWeights" [] Nothing,
      Virtual FFIInterruptible (cppclass_ tArrayD) "GetSumw2" [] Nothing,
      Virtual FFIInterruptible int_ "GetSumw2N" [] Nothing,
      Virtual FFIInterruptible double_ "GetRMS" [int "axis"] Nothing,
      Virtual FFIInterruptible double_ "GetRMSError" [int "axis"] Nothing,
      Virtual FFIInterruptible double_ "GetSkewness" [int "axis"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetXaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetYaxis" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tAxis) "GetZaxis" [] Nothing,
      -- , Virtual FFIInterruptible double_ "Integral" [int "binx1", int "binx2", cstring "option"] (Just "integral1")
      -- IntegralAndError
      -- , Virtual FFIInterruptible double_ "Interpolate" [double "x"] (Just "interpolate1")
      -- , Virtual FFIInterruptible double_ "Interpolate" [double "x", double "y"] (Just "interpolate2")
      Virtual FFIInterruptible double_ "Interpolate" [double "x", double "y", double "z"] (Just "interpolate3"),
      NonVirtual FFIInterruptible bool_ "IsBinOverflow" [int "bin"] Nothing,
      NonVirtual FFIInterruptible bool_ "IsBinUnderflow" [int "bin"] Nothing,
      Virtual FFIInterruptible double_ "KolmogorovTest" [cppclass tH1 "h2", cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "LabelsDeflate" [cstring "axis"] Nothing,
      Virtual FFIInterruptible void_ "LabelsInflate" [cstring "axis"] Nothing,
      Virtual FFIInterruptible void_ "LabelsOption" [cstring "option", cstring "axis"] Nothing,
      Virtual FFIInterruptible void_ "Multiply" [cppclass tF1 "h1", double "c1"] (Just "multiflyF"),
      Virtual FFIInterruptible void_ "Multiply" [cppclass tH1 "h1", cppclass tH1 "h2", double "c1", double "c2", cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "PutStats" [doublep "stats"] Nothing,
      Virtual FFIInterruptible (cppclass_ tH1) "Rebin" [int "ngroup", cstring "newname", doublep "xbins"] Nothing,
      Virtual FFIInterruptible void_ "RebinAxis" [double "x", cppclass tAxis "axis"] Nothing,
      Virtual FFIInterruptible void_ "Rebuild" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "RecursiveRemove" [cppclass tObject "obj"] Nothing,
      Virtual FFIInterruptible void_ "Reset" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "ResetStats" [] Nothing,
      Virtual FFIInterruptible void_ "Scale" [double "c1", cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "SetAxisColor" [short "color", cstring "axis"] (Just "setAxisColorA"),
      Virtual FFIInterruptible void_ "SetAxisRange" [double "xmin", double "xmax", cstring "axis"] Nothing,
      Virtual FFIInterruptible void_ "SetBarOffset" [float "offset"] Nothing,
      Virtual FFIInterruptible void_ "SetBarWidth" [float "width"] Nothing,
      Virtual FFIInterruptible void_ "SetBinContent" [int "bin", double "content"] (Just "setBinContent1"),
      Virtual FFIInterruptible void_ "SetBinContent" [int "binx", int "biny", double "content"] (Just "setBinContent2"),
      Virtual FFIInterruptible void_ "SetBinContent" [int "binx", int "biny", int "binz", double "content"] (Just "setBinContent3"),
      Virtual FFIInterruptible void_ "SetBinError" [int "bin", double "error"] (Just "setBinError1"),
      Virtual FFIInterruptible void_ "SetBinError" [int "binx", int "biny", double "error"] (Just "setBinError2"),
      Virtual FFIInterruptible void_ "SetBinError" [int "binx", int "biny", int "binz", double "error"] (Just "setBinError3"),
      Virtual FFIInterruptible void_ "SetBins" [int "nx", doublep "xBins"] (Just "setBins1"),
      Virtual FFIInterruptible void_ "SetBins" [int "nx", doublep "xBins", int "ny", doublep "yBins"] (Just "setBins2"),
      Virtual FFIInterruptible void_ "SetBins" [int "nx", doublep "xBins", int "ny", doublep "yBins", int "nz", doublep "zBins"] (Just "setBins3"),
      Virtual FFIInterruptible void_ "SetBinsLength" [int "bin"] Nothing,
      Virtual FFIInterruptible void_ "SetBuffer" [int "buffersize", cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "SetCellContent" [int "binx", int "biny", double "content"] Nothing,
      Virtual FFIInterruptible void_ "SetContent" [doublep "content"] Nothing,
      Virtual FFIInterruptible void_ "SetContour" [int "nlevels", doublep "levels"] Nothing,
      Virtual FFIInterruptible void_ "SetContourLevel" [int "level", double "value"] Nothing,
      Static FFIInterruptible void_ "SetDefaultBufferSize" [int "buffersize"] Nothing,
      Static FFIInterruptible void_ "SetDefaultSumw2" [bool "sumw2"] Nothing,
      -- SetDefaultSumw2
      Virtual FFIInterruptible void_ "SetDirectory" [cppclass tDirectory "dir"] Nothing,
      Virtual FFIInterruptible void_ "SetEntries" [double "n"] Nothing,
      Virtual FFIInterruptible void_ "SetError" [doublep "error"] Nothing,
      Virtual FFIInterruptible void_ "SetLabelColor" [short "color", cstring "axis"] (Just "setLabelColorA"),
      Virtual FFIInterruptible void_ "SetLabelSize" [float "size", cstring "axis"] (Just "setLabelSizeA"),
      Virtual FFIInterruptible void_ "SetLabelFont" [short "font", cstring "axis"] (Just "setLabelFontA"),
      Virtual FFIInterruptible void_ "SetLabelOffset" [float "offset", cstring "axis"] (Just "setLabelOffsetA"),
      Virtual FFIInterruptible void_ "SetMaximum" [double "maximum"] Nothing,
      Virtual FFIInterruptible void_ "SetMinimum" [double "minimum"] Nothing,
      Virtual FFIInterruptible void_ "SetNormFactor" [double "factor"] Nothing,
      Virtual FFIInterruptible void_ "SetStats" [bool "stats"] Nothing,
      Virtual FFIInterruptible void_ "SetOption" [cstring "option"] Nothing,
      Virtual FFIInterruptible void_ "SetXTitle" [cstring "title"] Nothing,
      Virtual FFIInterruptible void_ "SetYTitle" [cstring "title"] Nothing,
      Virtual FFIInterruptible void_ "SetZTitle" [cstring "title"] Nothing,
      Virtual FFIInterruptible (cppclass_ tH1) "ShowBackground" [int "niter", cstring "option"] Nothing,
      Virtual FFIInterruptible int_ "ShowPeaks" [double "sigma", cstring "option", double "threshold"] Nothing,
      Virtual FFIInterruptible void_ "Smooth" [int "ntimes", cstring "option"] Nothing,
      Static FFIInterruptible void_ "SmoothArray" [int "NN", doublep "XX", int "ntimes"] Nothing,
      Static FFIInterruptible void_ "StatOverflows" [bool "flag"] Nothing,
      Virtual FFIInterruptible void_ "Sumw2" [] Nothing,
      NonVirtual FFIInterruptible void_ "UseCurrentStyle" [] Nothing
      -- TransformHisto
    ]

tH1C :: Class
tH1C =
  histclass
    "TH1C"
    [tH1, tArrayC]
    (Protected [])
    []

tH1D :: Class
tH1D =
  histclass
    "TH1D"
    [tH1, tArrayD]
    (Protected [])
    [ Constructor [cstring "name", cstring "title", int "nbinsx", double "xlow", double "xup"] Nothing
    ]

tH1F :: Class
tH1F =
  histclass
    "TH1F"
    [tH1, tArrayF]
    (Protected [])
    [ Constructor [cstring "name", cstring "title", int "nbinsx", double "xlow", double "xup"] Nothing
    ]

tH1I :: Class
tH1I =
  histclass
    "TH1I"
    [tH1, tArrayI]
    (Protected [])
    []

tH1K :: Class
tH1K =
  histclass
    "TH1K"
    [tH1, tArrayF]
    (Protected [])
    []

tH1S :: Class
tH1S =
  histclass
    "TH1S"
    [tH1, tArrayS]
    (Protected [])
    []

tH2 :: Class
tH2 =
  histclass
    "TH2"
    [tH1]
    (Protected ["fill1"])
    [ Virtual FFIInterruptible int_ "Fill" [double "x", double "y"] (Just "fill2"),
      Virtual FFIInterruptible int_ "Fill" [double "x", double "y", double "w"] (Just "fill2w"),
      Virtual FFIInterruptible void_ "FillN" [int "ntimes", doublep "x", doublep "y", doublep "w", int "stride"] (Just "fillN2"),
      Virtual FFIInterruptible void_ "FillRandom" [cppclass tH1 "h", int "ntimes"] (Just "fillRandom2"),
      Virtual FFIInterruptible int_ "FindFirstBinAbove" [double "threshold", int "axis"] (Just "findFirstBinAbove2"),
      Virtual FFIInterruptible int_ "FindLastBinAbove" [double "threshold", int "axis"] (Just "findLastBinAbove2"),
      Virtual FFIInterruptible void_ "FitSlicesX" [cppclass tF1 "f1", int "firstybin", int "lastybin", int "cut", cstring "option", cppclass tObjArray "arr"] Nothing,
      Virtual FFIInterruptible void_ "FitSlicesY" [cppclass tF1 "f1", int "firstxbin", int "lastxbin", int "cut", cstring "option", cppclass tObjArray "arr"] Nothing,
      -- GetBinWithContent2
      Virtual FFIInterruptible double_ "GetCorrelationFactor" [int "axis1", int "axis2"] (Just "getCorrelationFactor2"),
      Virtual FFIInterruptible double_ "GetCovariance" [int "axis1", int "axis2"] (Just "getCovariance2"),
      -- GetRandom2
      Virtual FFIInterruptible double_ "Integral" [int "binx1", int "binx2", int "biny1", int "biny2", cstring "option"] (Just "integral2"),
      NonVirtual FFIInterruptible (cppclass_ tH1D) "ProjectionX" [cstring "name", int "firstybin", int "lastybin", cstring "option"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1D) "ProjectionY" [cstring "name", int "firstxbin", int "lastxbin", cstring "option"] Nothing,
      Virtual FFIInterruptible (cppclass_ tH2) "RebinX" [int "ngroup", cstring "newname"] (Just "rebinX2"),
      Virtual FFIInterruptible (cppclass_ tH2) "RebinY" [int "ngroup", cstring "newname"] (Just "rebinY2"),
      Virtual FFIInterruptible (cppclass_ tH2) "Rebin2D" [int "nxgroup", int "nygroup", cstring "newname"] Nothing,
      Virtual FFIInterruptible void_ "SetShowProjectionX" [int "nbins"] Nothing,
      Virtual FFIInterruptible void_ "SetShowProjectionY" [int "nbins"] Nothing
    ]

tH2C :: Class
tH2C =
  histclass
    "TH2C"
    [tH2, tArrayC]
    (Protected ["fill1"])
    []

tH2D :: Class
tH2D =
  histclass
    "TH2D"
    [tH2, tArrayD]
    (Protected ["fill1"])
    [ Constructor
        [ cstring "name",
          cstring "title",
          int "nbinsx",
          double "xlow",
          double "xup",
          int "nbinsy",
          double "ylow",
          double "yup"
        ]
        Nothing
    ]

tH2F :: Class
tH2F =
  histclass
    "TH2F"
    [tH2, tArrayF]
    (Protected ["fill1"])
    [ Constructor
        [ cstring "name",
          cstring "title",
          int "nbinsx",
          double "xlow",
          double "xup",
          int "nbinsy",
          double "ylow",
          double "yup"
        ]
        Nothing
    ]

tH2I :: Class
tH2I =
  histclass
    "TH2I"
    [tH2, tArrayI]
    (Protected ["fill1"])
    []

tH2Poly :: Class
tH2Poly =
  histclass
    "TH2Poly"
    [tH2]
    ( Protected
        [ "fill1",
          "fillN1",
          "GetBinContent2",
          "GetBinContent3",
          "GetBinError2",
          "GetBinError3",
          "integral1",
          "integral2",
          "setBinContent2",
          "setBinContent3",
          "setBinError2",
          "setBinError3"
        ]
    )
    [ Constructor [cstring "name", cstring "title", double "xlow", double "xup", double "ylow", double "yup"] Nothing,
      Virtual FFIInterruptible int_ "AddBin" [cppclass tObject "poly"] Nothing,
      Virtual FFIInterruptible int_ "Fill" [cstring "name", double "w"] (Just "FillS")
    ]

tH2S :: Class
tH2S =
  histclass
    "TH2S"
    [tH2, tArrayS]
    (Protected ["fill1"])
    []

tH3 :: Class
tH3 =
  histclass
    "TH3"
    [tH1, tAtt3D]
    (Protected ["fill1", "fill1w"])
    [ Virtual FFIInterruptible int_ "Fill" [double "x", double "y", double "z"] (Just "fill3"),
      Virtual FFIInterruptible int_ "Fill" [double "x", double "y", double "z", double "w"] (Just "fill3w"),
      Virtual FFIInterruptible void_ "FitSlicesZ" [cppclass tF1 "f1", int "binminx", int "binmaxx", int "binminy", int "binmaxy", int "cut", cstring "option"] Nothing,
      -- GetBinWithContent3
      Virtual FFIInterruptible double_ "GetCorrelationFactor" [int "axis1", int "axis2"] (Just "getCorrelationFactor3"),
      Virtual FFIInterruptible double_ "GetCovariance" [int "axis1", int "axis2"] (Just "getCovariance3"),
      -- GetRandom3
      NonVirtual FFIInterruptible (cppclass_ tH1D) "ProjectionX" [cstring "name", int "firstybin", int "lastybin", int "firstzbin", int "lastzbin", cstring "option"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1D) "ProjectionY" [cstring "name", int "firstxbin", int "lastxbin", int "firstzbin", int "lastzbin", cstring "option"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1D) "ProjectionZ" [cstring "name", int "firstxbin", int "lastxbin", int "firstybin", int "lastybin", cstring "option"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ tH1) "Project3D" [cstring "option"] Nothing,
      -- Project3DProfile
      Virtual FFIInterruptible (cppclass_ tH3) "RebinX" [int "ngroup", cstring "newname"] (Just "rebinX3"),
      Virtual FFIInterruptible (cppclass_ tH3) "RebinY" [int "ngroup", cstring "newname"] (Just "rebinY3"),
      Virtual FFIInterruptible (cppclass_ tH3) "RebinZ" [int "ngroup", cstring "newname"] (Just "rebinZ3"),
      Virtual FFIInterruptible (cppclass_ tH3) "Rebin3D" [int "nxgroup", int "nygroup", int "nzgroup", cstring "newname"] Nothing
    ]

tH3C :: Class
tH3C =
  histclass
    "TH3C"
    [tH3, tArrayC]
    (Protected ["fill1", "fill1w"])
    []

tH3D :: Class
tH3D =
  histclass
    "TH3D"
    [tH3, tArrayD]
    (Protected ["fill1", "fill1w"])
    []

tH3F :: Class
tH3F =
  histclass
    "TH3F"
    [tH3, tArrayF]
    (Protected ["fill1", "fill1w"])
    []

tH3I :: Class
tH3I =
  histclass
    "TH3I"
    [tH3, tArrayI]
    (Protected ["fill1", "fill1w"])
    []

tH3S :: Class
tH3S =
  histclass
    "TH3S"
    [tH3, tArrayS]
    (Protected ["fill1", "fill1w"])
    []

tHStack :: Class
tHStack =
  histclass
    "THStack"
    [tNamed]
    (Protected [])
    [ Constructor [cstring "name", cstring "title"] Nothing
    ]

----------------
-- starting M --
----------------

tMultiGraph :: Class
tMultiGraph =
  histclass
    "TMultiGraph"
    [tNamed]
    (Protected [])
    [ Constructor [cstring "name", cstring "title"] Nothing,
      Virtual FFIInterruptible void_ "Add" [cppclass tGraph "graph", cstring "chopt"] (Just "AddG")
    ]

hist_classes :: [Class]
hist_classes =
  [ tAxis,
    tF1,
    tFitResult,
    tFitResultPtr, -- , tFormula
    tGraph,
    tGraph2D,
    tGraphAsymmErrors,
    tGraphBentErrors,
    tGraphErrors,
    tH1,
    tH1C,
    tH1D,
    tH1F,
    tH1I,
    tH1K,
    tH1S,
    tH2,
    tH2C,
    tH2D,
    tH2F,
    tH2I,
    tH2Poly,
    tH2S,
    tH3,
    tH3C,
    tH3D,
    tH3F,
    tH3I,
    tH3S,
    tHStack,
    tMultiGraph
  ]

hist_topfunctions :: [TopLevel]
hist_topfunctions = []

hist_headers :: [(ModuleUnit, ModuleUnitImports)]
hist_headers =
  [ modImports "TAxis" ["ROOT"] ["TAxis.h"],
    modImports "TF1" ["ROOT"] ["TF1.h"],
    modImports "TFitResult" ["ROOT"] ["TFitResult.h"],
    modImports "TFitResultPtr" ["ROOT"] ["TFitResultPtr.h"],
    modImports "TGraph" ["ROOT"] ["TGraph.h"],
    modImports "TGraph2D" ["ROOT"] ["TGraph2D.h"],
    modImports "TGraphAsymmErrors" ["ROOT"] ["TGraphAsymmErrors.h"],
    modImports "TGraphBentErrors" ["ROOT"] ["TGraphBentErrors.h"],
    modImports "TGraphErrors" ["ROOT"] ["TGraphErrors.h"],
    modImports "TH1" ["ROOT"] ["TH1.h"],
    modImports "TH1C" ["ROOT"] ["TH1C.h"],
    modImports "TH1D" ["ROOT"] ["TH1D.h"],
    modImports "TH1F" ["ROOT"] ["TH1F.h"],
    modImports "TH1I" ["ROOT"] ["TH1I.h"],
    modImports "TH1K" ["ROOT"] ["TH1K.h"],
    modImports "TH1S" ["ROOT"] ["TH1S.h"],
    modImports "TH2" ["ROOT"] ["TH2.h"],
    modImports "TH2C" ["ROOT"] ["TH2C.h"],
    modImports "TH2D" ["ROOT"] ["TH2D.h"],
    modImports "TH2F" ["ROOT"] ["TH2F.h"],
    modImports "TH2I" ["ROOT"] ["TH2I.h"],
    modImports "TH2Poly" ["ROOT"] ["TH2Poly.h"],
    modImports "TH2S" ["ROOT"] ["TH2S.h"],
    modImports "TH3" ["ROOT"] ["TH3.h"],
    modImports "TH3C" ["ROOT"] ["TH3C.h"],
    modImports "TH3D" ["ROOT"] ["TH3D.h"],
    modImports "TH3F" ["ROOT"] ["TH3F.h"],
    modImports "TH3I" ["ROOT"] ["TH3I.h"],
    modImports "TH3S" ["ROOT"] ["TH3S.h"],
    modImports "THStack" ["ROOT"] ["THStack.h"],
    modImports "TMultiGraph" ["ROOT"] ["TMultiGraph.h"]
  ]

hist_extraLib :: [String]
hist_extraLib = []

hist_extraDep :: [(String, [String])]
hist_extraDep = []
