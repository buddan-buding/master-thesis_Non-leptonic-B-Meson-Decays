(* Content-type: application/vnd.wolfram.mathematica *)

(*** Wolfram Notebook File ***)
(* http://www.wolfram.com/nb *)

(* CreatedBy='Wolfram 14.3' *)

(*CacheID: 234*)
(* Internal cache information:
NotebookFileLineBreakTest
NotebookFileLineBreakTest
NotebookDataPosition[       154,          7]
NotebookDataLength[      5349,        162]
NotebookOptionsPosition[      4850,        144]
NotebookOutlinePosition[      5264,        161]
CellTagsIndexPosition[      5221,        158]
WindowFrame->Normal*)

(* Beginning of Notebook Content *)
Notebook[{

Cell[CellGroupData[{
Cell[BoxData[{
 RowBox[{
  RowBox[{
   RowBox[{"ClearAll", "[", "\"\<Global`*\>\"", "]"}], ";"}], 
  "\[IndentingNewLine]"}], "\n", 
 RowBox[{
  RowBox[{
   RowBox[{"baseDir", "=", 
    RowBox[{"ParentDirectory", "@", 
     RowBox[{"NotebookDirectory", "[", "]"}]}]}], ";"}], 
  "\[IndentingNewLine]"}], "\n", 
 RowBox[{
  RowBox[{"Get", "@", 
   RowBox[{"FileNameJoin", "[", 
    RowBox[{"{", 
     RowBox[{"baseDir", ",", "\"\<inputs.wl\>\""}], "}"}], "]"}]}], ";"}], "\n", 
 RowBox[{
  RowBox[{
   RowBox[{"Get", "@", 
    RowBox[{"FileNameJoin", "[", 
     RowBox[{"{", 
      RowBox[{"baseDir", ",", "\"\<parameters.wl\>\""}], "}"}], "]"}]}], 
   ";"}], "\[IndentingNewLine]", "\[IndentingNewLine]", "\n", 
  RowBox[{"(*", 
   RowBox[{
    RowBox[{"--", 
     RowBox[{"--", 
      RowBox[{"--", 
       RowBox[{"--", " ", "Calculate"}]}]}]}], " ", "the", " ", "Center", " ", 
    RowBox[{
     RowBox[{
      RowBox[{
       RowBox[{"Value", " ", "--"}], "--"}], "--"}], "--"}]}], "*)"}]}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{"phiratio", "=", 
   RowBox[{
    RowBox[{"Phi", "[", 
     RowBox[{
      RowBox[{"Mpip0", "/", "MBd0"}], ",", 
      RowBox[{"Mpip0", "/", "MBd0"}]}], "]"}], "/", 
    RowBox[{"Phi", "[", 
     RowBox[{
      RowBox[{"Mpi00", "/", "MBd0"}], ",", 
      RowBox[{"Mpi00", "/", "MBd0"}]}], "]"}]}]}], ";"}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{
   RowBox[{"R000", "=", 
    RowBox[{"2", "*", "phiratio", "*", 
     RowBox[{"(", 
      RowBox[{"BrB0pi0pi00", "/", "BrB0pippim0"}], ")"}]}]}], ";"}], 
  "\[IndentingNewLine]", "\[IndentingNewLine]", 
  RowBox[{"(*", 
   RowBox[{
    RowBox[{"--", 
     RowBox[{"--", 
      RowBox[{"--", 
       RowBox[{"--", " ", "Uncertainty"}]}]}]}], " ", 
    RowBox[{
     RowBox[{
      RowBox[{
       RowBox[{"Propogation", " ", "--"}], "--"}], "--"}], "--"}]}], 
   "*)"}]}], "\n", 
 RowBox[{
  RowBox[{"dRdB00", "=", 
   RowBox[{"2", "*", 
    RowBox[{"phiratio", "/", "BrB0pippim0"}]}]}], ";"}], "\n", 
 RowBox[{
  RowBox[{
   RowBox[{"dRdBpm", "=", 
    RowBox[{
     RowBox[{"-", "2"}], "*", "phiratio", "*", 
     RowBox[{"BrB0pi0pi00", "/", 
      RowBox[{"(", 
       RowBox[{"BrB0pippim0", "^", "2"}], ")"}]}]}]}], ";"}], "\n"}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{"R00Err", "=", 
   RowBox[{"Sqrt", "[", 
    RowBox[{
     RowBox[{
      RowBox[{"(", 
       RowBox[{"dRdB00", "*", "BrB0pi0pi0Err"}], ")"}], "^", "2"}], "+", 
     RowBox[{
      RowBox[{"(", 
       RowBox[{"dRdBpm", "*", "BrB0pippimErr"}], ")"}], "^", "2"}]}], "]"}]}],
   ";"}], "\[IndentingNewLine]", 
 RowBox[{"print", "[", 
  RowBox[{"R000", ",", " ", "R00Err"}], "]"}], "\n", 
 RowBox[{
  RowBox[{"Export", "[", 
   RowBox[{
    RowBox[{"FileNameJoin", "[", 
     RowBox[{"{", 
      RowBox[{
       RowBox[{"NotebookDirectory", "[", "]"}], ",", "\"\<R00.mx\>\""}], 
      "}"}], "]"}], ",", 
    RowBox[{"{", 
     RowBox[{"R000", ",", "R00Err"}], "}"}]}], "]"}], ";"}]}], "Input",
 CellChangeTimes->{{3.972451610823653*^9, 3.972451970578177*^9}, {
   3.9724520061746407`*^9, 3.972452130969201*^9}, {3.972452173719857*^9, 
   3.972452339668441*^9}, {3.9724523914924*^9, 3.972452414978047*^9}, 
   3.973844301505188*^9, {3.973844590565419*^9, 3.9738445946343946`*^9}, {
   3.973845110374558*^9, 3.97384511164703*^9}, {3.9738466272853603`*^9, 
   3.973846660983013*^9}, {3.9738466927857237`*^9, 3.973846724021714*^9}, {
   3.973846900506939*^9, 3.9738469175312443`*^9}, 3.9738471580870028`*^9, {
   3.973847278631031*^9, 3.9738472968957367`*^9}, {3.9738473639551973`*^9, 
   3.9738473796298847`*^9}, 3.973847492335062*^9, {3.9738480180612593`*^9, 
   3.973848031813417*^9}, {3.97384836556736*^9, 3.973848375290564*^9}, 
   3.9786830190519943`*^9, 3.9786831022234173`*^9, {3.9787600211015034`*^9, 
   3.978760040718479*^9}, {3.9787605150926037`*^9, 3.9787605168467503`*^9}, {
   3.97936535977746*^9, 3.9793653835580597`*^9}},
 CellLabel->
  "In[409]:=",ExpressionUUID->"b7bd517c-6ce6-4148-92d2-6c97fcc7c337"],

Cell[BoxData[
 RowBox[{"print", "[", 
  RowBox[{"0.5772288171216672`", ",", "0.06685956438024501`"}], 
  "]"}]], "Output",
 CellChangeTimes->{3.979365385547352*^9, 3.981260168333309*^9},
 CellLabel->
  "Out[418]=",ExpressionUUID->"74684188-9d13-c443-b19a-b46c2727b566"]
}, Open  ]]
},
WindowSize->{1141.2, 640.8},
WindowMargins->{{0, Automatic}, {Automatic, 0}},
FrontEndVersion->"14.3 for Microsoft Windows (64-bit) (2025\:5e747\:67088\
\:65e5)",
StyleDefinitions->"Default.nb",
ExpressionUUID->"01bdfa61-a9cb-48f8-8527-43048103e71e"
]
(* End of Notebook Content *)

(* Internal cache information *)
(*CellTagsOutline
CellTagsIndex->{}
*)
(*CellTagsIndex
CellTagsIndex->{}
*)
(*NotebookFileOutline
Notebook[{
Cell[CellGroupData[{
Cell[576, 22, 3986, 111, 466, "Input",ExpressionUUID->"b7bd517c-6ce6-4148-92d2-6c97fcc7c337"],
Cell[4565, 135, 269, 6, 51, "Output",ExpressionUUID->"74684188-9d13-c443-b19a-b46c2727b566"]
}, Open  ]]
}
]
*)

