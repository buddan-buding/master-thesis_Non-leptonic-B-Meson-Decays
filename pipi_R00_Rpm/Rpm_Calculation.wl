(* Content-type: application/vnd.wolfram.mathematica *)

(*** Wolfram Notebook File ***)
(* http://www.wolfram.com/nb *)

(* CreatedBy='Wolfram 14.3' *)

(*CacheID: 234*)
(* Internal cache information:
NotebookFileLineBreakTest
NotebookFileLineBreakTest
NotebookDataPosition[       154,          7]
NotebookDataLength[      5313,        164]
NotebookOptionsPosition[      4814,        146]
NotebookOutlinePosition[      5228,        163]
CellTagsIndexPosition[      5185,        160]
WindowFrame->Normal*)

(* Beginning of Notebook Content *)
Notebook[{

Cell[CellGroupData[{
Cell[BoxData[{
 RowBox[{
  RowBox[{
   RowBox[{"ClearAll", "[", "\"\<Global`*\>\"", "]"}], ";"}], 
  "\[IndentingNewLine]"}], "\[IndentingNewLine]", 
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
   ";"}], "\n", "\[IndentingNewLine]", 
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
      RowBox[{"Mpi00", "/", "MBp0"}], ",", 
      RowBox[{"Mpip0", "/", "MBp0"}]}], "]"}]}]}], ";"}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{
   RowBox[{"Rpm0", "=", 
    RowBox[{"2", "*", 
     RowBox[{"MBd0", "/", "MBp0"}], "*", "phiratio", "*", 
     RowBox[{"(", 
      RowBox[{"BrBppippi00", "/", "BrB0pippim0"}], ")"}], "*", 
     RowBox[{"TBd0", "/", "TBp0"}]}]}], ";"}], "\[IndentingNewLine]", "\n", 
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
   "*)"}]}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{"dRdBp", "=", 
   RowBox[{"2", "*", 
    RowBox[{"MBd0", "/", "MBp0"}], "*", 
    RowBox[{"phiratio", "/", "BrB0pippim0"}], "*", 
    RowBox[{"TBd0", "/", "TBp0"}]}]}], ";"}], "\n", 
 RowBox[{
  RowBox[{
   RowBox[{"dRdB0", "=", 
    RowBox[{
     RowBox[{"-", "2"}], "*", 
     RowBox[{"MBd0", "/", "MBp0"}], "*", "phiratio", "*", 
     RowBox[{"BrBppippi00", "/", 
      RowBox[{"(", 
       RowBox[{"BrB0pippim0", "^", "2"}], ")"}]}], "*", 
     RowBox[{"TBd0", "/", "TBp0"}]}]}], ";"}], 
  "\[IndentingNewLine]"}], "\n", 
 RowBox[{
  RowBox[{"RpmErr", "=", 
   RowBox[{"Sqrt", "[", 
    RowBox[{
     RowBox[{
      RowBox[{"(", 
       RowBox[{"dRdB0", "*", "BrB0pippimErr"}], ")"}], "^", "2"}], "+", 
     RowBox[{
      RowBox[{"(", 
       RowBox[{"dRdBp", "*", "BrBppippi0Err"}], ")"}], "^", "2"}]}], "]"}]}], 
  ";"}], "\n", 
 RowBox[{"print", "[", 
  RowBox[{"Rpm0", ",", " ", "RpmErr"}], "]"}], "\[IndentingNewLine]", 
 RowBox[{
  RowBox[{"Export", "[", 
   RowBox[{
    RowBox[{"FileNameJoin", "[", 
     RowBox[{"{", 
      RowBox[{
       RowBox[{"NotebookDirectory", "[", "]"}], ",", "\"\<Rpm.mx\>\""}], 
      "}"}], "]"}], ",", 
    RowBox[{"{", 
     RowBox[{"Rpm0", ",", "RpmErr"}], "}"}]}], "]"}], ";"}], "\n"}], "Input",
 CellChangeTimes->{{3.972459453708473*^9, 3.972459518000606*^9}, {
   3.972459550301339*^9, 3.972459554928595*^9}, {3.9724595911018953`*^9, 
   3.97245970095885*^9}, {3.972459746500679*^9, 3.97246004838898*^9}, {
   3.973846817031582*^9, 3.973846885108877*^9}, 3.9738471720655327`*^9, {
   3.973847391232624*^9, 3.973847414260539*^9}, 3.97384748538476*^9, {
   3.973848396094821*^9, 3.9738484276557617`*^9}, {3.9786831530724163`*^9, 
   3.9786831963380585`*^9}, {3.9787599350211487`*^9, 3.97875998849045*^9}, {
   3.9787605834468937`*^9, 3.978760594184334*^9}, {3.978760976526575*^9, 
   3.9787609818440514`*^9}, {3.979365428474922*^9, 3.97936544406789*^9}},
 CellLabel->
  "In[420]:=",ExpressionUUID->"5453e99a-c95e-4fc2-a98d-a67017f50a48"],

Cell[BoxData[
 RowBox[{"print", "[", 
  RowBox[{"1.8315879632521281`", ",", "0.11267774245505592`"}], 
  "]"}]], "Output",
 CellChangeTimes->{3.979365446273138*^9, 3.981260175360035*^9},
 CellLabel->
  "Out[429]=",ExpressionUUID->"24fc2971-2e24-a84b-82a4-cd6bb71ba116"]
}, Open  ]]
},
WindowSize->{1141.2, 640.8},
WindowMargins->{{0, Automatic}, {Automatic, 0}},
FrontEndVersion->"14.3 for Microsoft Windows (64-bit) (2025\:5e747\:67088\
\:65e5)",
StyleDefinitions->"Default.nb",
ExpressionUUID->"2b7520db-ad6e-4594-95df-0cd5ff8c13ff"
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
Cell[576, 22, 3950, 113, 468, "Input",ExpressionUUID->"5453e99a-c95e-4fc2-a98d-a67017f50a48"],
Cell[4529, 137, 269, 6, 51, "Output",ExpressionUUID->"24fc2971-2e24-a84b-82a4-cd6bb71ba116"]
}, Open  ]]
}
]
*)

