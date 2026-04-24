(* ::Package:: *)

(*================ Inputs ================*)

(*-------- Partical Mass (MeV) --------*)
MBd0 = 5279.72; MBdErr=0.08; 
MBp0 = 5279.41; MBpErr=0.07;
Mpip0 = 139.57039; MpipErr=0.00018;
Mpi00 = 134.9768; Mpi0Err = 0.0005;
MK00 = 497.611; MK0Err = 0.013;
MKp0 = 493.677; MKpErr = 0.013;

(*-------- Particle Life Time (s) --------*)
TBp0 = 1.638*10^-12; TBpErr = 0.004*10^-12;
TBd0 = 1.517*10^-12; TBdErr = 0.004*10^-12;
hb=6.582119569*10^-22;

(*-------- CP-averaged Branch Fraction --------*)
BrB0pi0pi00 = 1.55*10^-6; 
BrB0pi0pi0Err = 0.17*10^-6; (*B0 p19*)

BrB0pippim0 = 5.37*10^-6; 
BrB0pippimErr = 0.20*10^-6; (*B0 p19*)

BrBppippi00 = 5.31*10^-6; 
BrBppippi0Err = 0.26*10^-6; (*Bp p18*)

BrBppipK00= 2.39*10^-5;
BrBppipK0Err = 0.06*10^-5; (*Bp p14*)

BrB0pi0K00 = 1.01*10^-5;
BrB0pi0K0Err = 0.04*10^-5; (*B0 p15*)

BrB0pimKp0 = 2.00*10^-5;
BrB0pimKpErr = 0.04*10^-5; (*B0 p15*)
BrB0pimKpTH0 = 2.47294*10^-5;
BrB0pimKpTHErr = 1.08195*10^-5; 

BrBppi0Kp0 = 1.32*10^-5;
BrBppi0KpErr = 0.04*10^-5; (*Bp p15*)

Pp20=2.1*10^(-9); Pp2Err= 0.6*10^-9

(*-------- CKM Matrix Parameters --------*)
lambdaCKM0 = 0.22501; lambdaCKMErr = 0.00068; (*rpp2024-rev-ckm-matrix*)
gamma0 = 66.4 Degree; gammaErr = 2.8 Degree; (*HFLAV Summer 2025*)
Vud0 = 0.97367; VudErr = 0.00032;  
Vus0 = 0.22431; VusErr = 0.00085; (*rpp2024-rev-ckm-matrix*)
RnTH0 = 1.107866744281984; RnTHErr =  0.08481829198722064;
Rn0 = 0.99; RnErr =  0.04;
Rc0 = 1.11; RcErr =  0.08;

(*-------- CPV Parameters --------*)
Acppippim0 = 0.314; AcppippimErr = 0.030; (*B0 p227 without minus sign as a convention*)
Scppippim0 = -0.670; ScppippimErr = 0.030; (*B0 p228*)
Acppippi00= 0.01;Acppippi0Err= 0.04; (*Bp p205 without minus sign as a convention*)
Acppi0pi00 = 0.25; Acppi0pi0Err = 0.20; (*B0 p228 without minus sign as a convention*)
Scppi0pi00 = 0.61; Scppi0pi0Err = 0.78;
Acppi0Ks0 = 0; Acppi0KsErr = 0.08; (*B0 p216*)
Scppi0Ks0 = 0.64; Scppi0KsErr = 0.13; (*B0 p217*)
AcppimKp0 = -0.0831; AcppimKpErr = 0.0031; (*B0 p201*)
AcppimKpTH0 = -0.09758188744661282; AcppimKpTHErr =   0.059681657522919616;
AcppipKs0 = -0.003;AcppipKsErr = 0.015; (*Bp p194*)
Acppi0Kp0 = 0.027;Acppi0KpErr = 0.012; (*Bp p194*)
Acppi0KsSM0 = -0.10710219957370476; Acppi0KsSMErr = 0.030701392511408604;
Acppi0KsTH0 =  -0.09142393876785476; Acppi0KsTHErr =  0.1326590259821064;
Scppi0KsTH0 = 0.8193580000175499; Scppi0KsTHErr =  0.043502538509379435;


(*-------- Hadronic Parameters --------*)
rhoc0 = 0.02; rhocErr = 0.01;
thetac0 = 1.7 Degree; thetacErr = 6.1 Degree;

(*-------- Phid --------*)
phid0 = 45.3 Degree; phidErr = 0.9 Degree; (*HFLAV 2*beta*)

(*-------- SU(3) Breaking Effect -------*)
rSU3Err = 0.02; thetaSU3Err = 20; (*estimation*)
RTC0 = 1.2; RTCErr = 0.2; (*consider the 20% non-factorizable effects, waiting for lattice results(0308297)*)



(*================ Functions ================*)

(*-------- Solve d & theta --------*)
Solvedtheta[AcpPM_, ScpPM_, gamma_, phid_] :=
  Module[
   {d, theta, eq1, eq2, sol},
   eq1 = AcpPM == (2 d Sin[theta] Sin[gamma])/(1 - 2 d Cos[theta] Cos[gamma] + d^2); 
   eq2 = ScpPM == -(d^2 Sin[phid] - 2 d Cos[theta] Sin[phid + gamma] + Sin[phid + 2 gamma])/(1 - 2 d Cos[theta] Cos[gamma] + d^2);
   sol = FindRoot[{eq1, eq2}, {{d, 0.6}, {theta, 150 Degree}}];
   {d /. sol, theta /. sol}
   ];

(*-------- Solve x & Delta --------*)
rpi[d_, theta_, gamma_] := 1 - 2 d Cos[theta] Cos[gamma] + d^2;
xPM[Delta_, d_, theta_, gamma_, Rpm_] := -Cos[Delta] + Sqrt[rpi[d, theta, gamma] Rpm - Sin[Delta]^2];
x00[Delta_, d_, theta_, gamma_, R00_] := -d Cos[gamma] Cos[Delta - theta] + Sqrt[rpi[d, theta, gamma] R00 - (1 - Cos[gamma]^2 Cos[Delta - theta]^2) d^2];

SolvexDelta[d_, theta_, gamma_, Rpm_, R00_] :=
  Module[
   {x, Delta, eq, xsol, Deltasol},
   eq = 0 == xPM[Delta, d, theta, gamma, Rpm] - x00[Delta, d, theta, gamma, R00];
   Deltasol = Delta /. FindRoot[eq, {Delta, -50 Degree}];
   xsol = xPM[Deltasol, d, theta, gamma, Rpm];
   {xsol, Deltasol}
   ];

(*-------- Compute r & delta --------*)
ComputeR[lambda_, d_, theta_] :=
  Module[
   {rC = -(lambda^2/((1 - lambda^2) d Exp[I theta]))}, {Abs[rC], Arg[rC]/Degree}
   ];

(*-------- Compute rc & deltac --------*)
ComputeRC[lambda_, d_, theta_, x_, Delta_] :=
  Module[
   {rcC = -(lambda^2/((1 - lambda^2) d Exp[I theta])) (1 + x Exp[I Delta])}, {Abs[rcC], Arg[rcC]/Degree}
   ];
   
rrho[rhoc_,thetac_,gamma_]:=1+2 rhoc Cos[thetac] Cos[gamma]+rhoc^2;
rcEx[lambdaCKM_,RTC_,rrho_,BrBppippi0_,BrBppipK0_]:=Sqrt[2] lambdaCKM RTC Sqrt[rrho BrBppippi0/BrBppipK0];
   
(*-------- Definition of Phi(X,Y) --------*)
Phi[x_,y_]:=Sqrt[(1-(x+y)^2) (1-(x-y)^2)];

(*-------- Compute sum rule --------*)
SRI[q_, rc_, r_, deltac_, delta_, rhoc_, thetac_, gamma_, phi_] := 2 q rc (r Sin[deltac-delta]+rhoc Sin[deltac-thetac])/(1-2 r Cos[delta] Cos[gamma]+r^2) Sin[gamma-phi];
SRII[q_, rc_, r_, deltac_, delta_, rhoc_, thetac_, gamma_, phi_]:=2 rc (rc Sin[2 deltac](Sin[2 gamma]-2 q Sin[gamma+phi]+q^2 Sin[2 phi])-r Sin[deltac+delta](Sin[2 gamma]-q Sin[gamma+phi])-rhoc Sin[deltac+thetac](Sin[2 gamma]-q Sin[gamma+phi]));

(*-------- Compute sum rule Experiment--------*)
SRIEx[AcppimKp_,AcppipKs_,Acppi0Kp_,BrB0pimKp_,BrBppipK0_,BrBppi0Kp_,BrB0pi0K0_,Acppi0Ks_,TR_]:=
AcppimKp+AcppipKs (BrBppipK0/BrB0pimKp)TR-Acppi0Kp (2 BrBppi0Kp/BrB0pimKp)TR-Acppi0Ks (2 BrB0pi0K0)/BrB0pimKp;
SRIIEx[Acppi0Ks_,AcppimKp_,AcppipKs_,Acppi0Kp_]:=AcppimKp+AcppipKs-Acppi0Kp-Acppi0Ks;

(*-------- Compute observables from hadronic parameters--------*)
Acppi0pi0TH[d_,theta_,x_,Delta_,gamma_]:=(-2 d x Sin[theta-Delta] Sin[gamma])/(d^2+2 d x Cos[theta-Delta] Cos[gamma]+x^2);
Scppi0pi0TH[d_,theta_,x_,Delta_,gamma_,phid_]:=-((d^2 Sin[phid]+2 d x Cos[theta-Delta] Sin[phid+gamma]+x^2 Sin[phid+2 gamma])/(d^2+2 d x Cos[theta-Delta] Cos[gamma]+x^2));
Acppi0KsTH[deltac_,r_,gamma_,delta_,rc_,q_, phi_, omega_, acq_, asq_]:=2 (Sin[gamma] (-r Sin[delta]+rc Sin[deltac])+q r rc Sin[delta-omega-deltac]Sin[gamma-phi]-q rc Sin[deltac+omega]Sin[phi]+2 q rc^2 Sin[omega]Sin[gamma-phi]+2/3 rc asq)/(1-2 r Cos[delta] Cos[gamma]+r^2 - 2 q rc Cos[deltac+omega] Cos[phi]+ 2 rc Cos[deltac] Cos[gamma]-2 r rc Cos[delta-deltac] +2 q r rc Cos[delta-deltac-omega] Cos[gamma-phi]+rc^2 (1+q^2-2 q Cos[gamma-phi] Cos[omega])+4/3 rc acq);
phi00TH[deltac_, r_, gamma_, delta_, rc_, q_, phi_, omega_,acq_, asq_] :=
 Module[{D, N},
  D =
    1
    - 2 (-rc Cos[deltac] + r Cos[delta]) Cos[gamma]
    - 2 q rc Cos[deltac + omega] Cos[phi]
    - 2 (q rc^2 Cos[omega] - q r rc Cos[delta - deltac - omega]) Cos[gamma + phi]
    + (rc^2 - 2 r rc Cos[delta - deltac] + r^2) Cos[2 gamma]
    + q^2 rc^2 Cos[2 phi]+ 4/3 rc acq;

  N =
    2 Sin[gamma] (
      r Cos[delta] - rc Cos[deltac]
      - (rc^2 - 2 r rc Cos[delta - deltac] + r^2) Cos[gamma]
    )
    - 2 q r rc Cos[delta - deltac - omega] Sin[gamma + phi]
    + 2 q rc^2 Cos[omega] Sin[gamma + phi]
    + 2 q rc Sin[phi] Cos[deltac + omega]
    - q^2 rc^2 Sin[2 phi]+ 4/3 rc asq;

  ArcTan[D, N] 
 ]
Scppi0KsTH[Acppi0KsTH_,phi00_,phid_]:=Sqrt[1-Acppi0KsTH^2] Sin[phid-phi00];


RTH[r_,delta_,gamma_,rhoc_,thetac_, rc_, acq_]:=(1-2 r Cos[delta] Cos[gamma]+4/3 rc acq+r^2)/(1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq);

RnTH[r_,delta_,gamma_,rc_,deltac_,q_, phi_, acq_,asq_,omega_]:=(1-2 r Cos[delta] Cos[gamma]+4/3 rc acq+r^2)/(1-2 r Cos[delta] Cos[gamma]+r^2 - 2 q rc Cos[deltac+omega] Cos[phi]+ 2 rc Cos[deltac] Cos[gamma]-2 r rc Cos[delta-deltac] +2 q r rc Cos[delta-deltac-omega] Cos[gamma-phi]+rc^2 (1+q^2-2 q Cos[gamma-phi] Cos[omega])+4/3 rc acq);

RcTH[rc_,q_,gamma_,rhoc_,thetac_,deltac_, phi_, acq_,asq_,omega_]:=1+(rc^2 (1-2 q Cos[gamma-phi] Cos[omega]+q^2)-2 rhoc rc Cos[deltac-thetac] +2 rhoc rc Cos[deltac+omega-thetac] q Cos[gamma-phi]+2 q rc Cos[deltac+omega]Cos[phi]-2 rc Cos[deltac]Cos[gamma])/(1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq);

AcppimKpTH[r_,delta_,gamma_, rc_, acq_, asq_]:=(-2 r Sin[delta] Sin[gamma]+4/3 rc asq)/(1-2 r Cos[delta] Cos[gamma]+4/3 rc acq+r^2);

AcppipKsTH[rhoc_,thetac_,gamma_, rc_, acq_, asq_]:=(2 rhoc Sin[thetac] Sin[gamma]-2/3 rc asq)/(1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq);

Acppi0KpTH[r_,delta_,rc_,deltac_,rhoc_,thetac_,q_,gamma_, phi_, acq_, asq_, omega_]:=-(2 rc Sin[deltac] Sin[gamma]-2 rhoc Sin[thetac] Sin[gamma]+2 q rhoc rc Sin[deltac+omega-thetac]Sin[gamma-phi]-2 rc q Sin[deltac+omega]Sin[phi]+2 q rc^2 Sin[omega]Sin[gamma-phi]+2/3 rc asq)/(1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq + rc^2 (1-2 q Cos[gamma-phi] Cos[omega]+q^2)-2 rhoc rc Cos[deltac-thetac] +2 rhoc rc Cos[deltac+omega-thetac] q Cos[gamma-phi]+2 q rc Cos[deltac+omega]Cos[phi]-2 rc Cos[deltac]Cos[gamma]);

(*-------- Compute Acppi0Ks from sum rule--------*)
Acppi0KsSR1[DeltaITH_,AcppimKp_,AcppipKs_,Acppi0Kp_,BrB0pimKp_,BrBppipK0_,BrBppi0Kp_,BrB0pi0K0_]:=-(DeltaITH-AcppimKp-AcppipKs (BrBppipK0/BrB0pimKp)+Acppi0Kp (2 BrBppi0Kp/BrB0pimKp)) BrB0pimKp/(2 BrB0pi0K0);

Acppi0KsSR2[DeltaIITH_,AcppimKp_,AcppipKs_,Acppi0Kp_]:=-(DeltaIITH-AcppimKp-AcppipKs+Acppi0Kp);

(*-------- Compute branching ratios--------*)
BRA[MB_, ma_, mb_, TB_, A_, Ab_, hb_]:= TB/(16 Pi MB hb) Phi[ma/MB, mb/MB] 1/2 (A Conjugate[A]+ Ab Conjugate[Ab]);

ABppippi0[T_, gamma_, x_, Delta_, qc_, phid_]:=-1/Sqrt[2] T Exp[I gamma] (1+x Exp[I Delta])(1+qc Exp[-I phid/2] Exp[-I gamma]);
ABppippi0b[T_, gamma_, x_, Delta_, qc_, phid_]:=-1/Sqrt[2] T Exp[-I gamma] (1+x Exp[I Delta])(1+qc Exp[I phid/2] Exp[I gamma]);

AB0pimpip[T_, gamma_, d_, theta_] := -T (Exp[I gamma] - d Exp[I theta]);
AB0pimpipb[T_, gamma_, d_, theta_] := -T (Exp[-I gamma] - d Exp[I theta]);

AB0pi0pi0[P_, gamma_, x_, Delta_, d_, theta_, qc_, phid_] := 1/Sqrt[2] P (1 + (x/d) Exp[I gamma] Exp[I (Delta - theta)] + qc ((1 + x Exp[I Delta])/d) Exp[-I theta] Exp[-I phid/2]);
AB0pi0pi0b[P_, gamma_, x_, Delta_, d_, theta_, qc_, phid_] := 1/Sqrt[2] P (1 + (x/d) Exp[-I gamma] Exp[I (Delta - theta)] + qc ((1 + x Exp[I Delta])/d) Exp[-I theta] Exp[I phid/2]);

ABppipK0[RTC_, Pp2_, rhoc_, thetac_, gamma_, a_, Deltac_, q_, omega_, phi_, rc_, deltac_] :=-RTC Sqrt[Pp2]*(1+ rhoc Exp[I thetac] Exp[I gamma]- (1/3) a Exp[I Deltac] q Exp[I omega] Exp[I phi]rc Exp[I deltac]);
ABppipK0b[RTC_, Pp2_, rhoc_, thetac_, gamma_, a_, Deltac_, q_, omega_, phi_, rc_, deltac_] :=-RTC Sqrt[Pp2]*(1+ rhoc Exp[I thetac] Exp[-I gamma]- (1/3) a Exp[I Deltac] q Exp[I omega] Exp[-I phi]rc Exp[I deltac]);

ABppi0Kp[RTC_, Pp2_, rhoc_, thetac_, gamma_, a_, Deltac_, q_, omega_, phi_, rc_, deltac_] :=1/Sqrt[2] RTC Sqrt[Pp2]*(1 + rhoc Exp[I thetac] Exp[-I gamma] - ( Exp[I gamma]- (1 - (1/3) a Exp[I Deltac])q Exp[I phi] Exp[I omega])rc Exp[I deltac]);
ABppi0Kpb[RTC_, Pp2_, rhoc_, thetac_, gamma_, a_, Deltac_, q_, omega_, phi_, rc_, deltac_] :=1/Sqrt[2] RTC Sqrt[Pp2]*(1 + rhoc Exp[I thetac] Exp[I gamma] - ( Exp[-I gamma]- (1 - (1/3) a Exp[I Deltac])q Exp[-I phi] Exp[I omega])rc Exp[I deltac]);

AB0pimKp[RTC_, Pp2_, a_, Deltac_, q_, omega_, phi_,rc_, deltac_,r_, delta_, gamma_] :=RTC Sqrt[Pp2]*(1+ (2/3) a Exp[I Deltac]q Exp[I omega] Exp[I phi]rc Exp[I deltac]- r Exp[I delta] Exp[I gamma]);
AB0pimKpb[RTC_, Pp2_, a_, Deltac_, q_, omega_, phi_,rc_, deltac_,r_, delta_, gamma_] :=RTC Sqrt[Pp2]*(1+ (2/3) a Exp[I Deltac]q Exp[I omega] Exp[-I phi]rc Exp[I deltac]- r Exp[I delta] Exp[-I gamma]);

AB0pi0K0[RTC_, Pp2_, r_, delta_, gamma_,a_, Deltac_, q_, omega_, phi_,rc_, deltac_] :=-1/Sqrt[2] RTC Sqrt[Pp2]*(1- r Exp[I delta] Exp[I gamma]+ ( Exp[I gamma]- (1 - (2/3) a Exp[I Deltac])q Exp[I phi] Exp[I omega])rc Exp[I deltac]);
AB0pi0K0b[RTC_, Pp2_, r_, delta_, gamma_,a_, Deltac_, q_, omega_, phi_,rc_, deltac_] :=-1/Sqrt[2] RTC Sqrt[Pp2]*(1- r Exp[I delta] Exp[-I gamma]+ ( Exp[-I gamma]- (1 - (2/3) a Exp[I Deltac])q Exp[-I phi] Exp[I omega])rc Exp[I deltac]);

BRA2[MB_, ma_, mb_, TB_, A2_, hb_]:= TB/(16 Pi MB hb) Phi[ma/MB, mb/MB] A2;
A2BppipK0[RTC_, Pp2_, rhoc_, gamma_, thetac_, rc_, acq_]:= RTC^2 Pp2 (1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq);
A2Bppi0Kp[RTC_, Pp2_, rhoc_, gamma_, thetac_, deltac_, rc_, q_, phi_, acq_, asq_, omega_]:=1/2 RTC^2 Pp2 (1+rhoc^2+2 rhoc Cos[gamma] Cos[thetac]-2/3 rc acq + rc^2 (1-2 q Cos[gamma-phi] Cos[omega]+q^2)-2 rhoc rc Cos[deltac-thetac] +2 rhoc rc Cos[deltac+omega-thetac] q Cos[gamma-phi]+2 q rc Cos[deltac+omega]Cos[phi]-2 rc Cos[deltac]Cos[gamma]);
A2B0pimKp[RTC_, Pp2_, acq_, q_, omega_, phi_,rc_, deltac_,r_, delta_, gamma_] :=RTC^2 Pp2(1-2 r Cos[delta] Cos[gamma]+4/3 rc acq+r^2);
A2B0pi0K0[RTC_, Pp2_, r_, delta_, gamma_,acq_, q_, omega_, phi_,rc_, deltac_]:=1/2 RTC^2 Pp2 (1-2 r Cos[delta] Cos[gamma]+r^2 - 2 q rc Cos[deltac+omega] Cos[phi]+ 2 rc Cos[deltac] Cos[gamma]-2 r rc Cos[delta-deltac] +2 q r rc Cos[delta-deltac-omega] Cos[gamma-phi]+rc^2 (1+q^2-2 q Cos[gamma-phi] Cos[omega])+4/3 rc acq)
