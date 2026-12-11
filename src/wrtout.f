C
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C WRTOUT
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
      SUBROUTINE WRTOUT(HCOMP,HD,HL,HP,HR,HS,HS1,HT,LC,M,MODEL,DAGE,
     *DDAGE,SMASS,TEFFL,BL,GL,LSHELL,JXBEG,JXMID,JXEND,JCORE,JENV,
     *TLUMX,TRIT,TRIL,PS,TS,RS,CFENV,FTRI,HSTOT,OMEGA,LPUNCH,
C      * FP,FT,ETA2,R0,HJM,HI,SJTOT,SKEROT,HS2,NKK)  ! KC 2025-05-31
     * FP,FT,ETA2,R0,HJM,HI,SJTOT,SKEROT,HS2,CMIXL,XMSOL,COMPMIX)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/LABEL/ into LABEL_MOD.
      USE LABEL_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ACDPTH/ into ACDPTH_MOD.
      USE ACDPTH_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/SCRTCH/ into SCRTCH_MOD.
      USE SCRTCH_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OVRTRN/ into OVRTRN_MOD.
      USE OVRTRN_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/FLUXES/ into FLUXES_MOD.
      USE FLUXES_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DEBHU/ into DEBHU_MOD.
      USE DEBHU_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/COMP/ into COMP_MOD.
      USE COMP_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CENT/ into CENT_MOD.
      USE CENT_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/NMLPAR/ into NMLPAR_MOD.
      USE NMLPAR_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CONSTANTS/ into CONSTANTS_MOD.
      USE CONSTANTS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/IOUNITS/ into IOUNITS_MOD.
      USE IOUNITS_MOD
C 10/20/26 MHP via Claude
C code changed to replace implicit typing with IMPLICIT NONE and
C explicit declarations.
      IMPLICIT NONE
      REAL*8 AMU,BETA,BETA14,BETAI,BL,BOLM,CFENV,CLSNUF,CMIXL,COREM,
     *       CORER,CORERL,CZSURF_D,CZSURF_DL,CZSURF_O,CZSURF_P,
     *       CZSURF_PL,CZSURF_RL,CZSURF_T,CZSURF_TL,D,DAGE,DD1,DD2,
     *       DDAGE,DELA,DL,EMU,ETA,ETA2,FITMAS,FL115IN,FL37CL,FL71GA,
     *       FL7LI,FL81BR,FL98MO,FP,FT,FTRI,FX,FX2,FXION,GASNUF,GL,
     *       HCOMP,HD,HI,HICZ,HITOT,HJM,HL,HP,HR,HS,HS1,HS2,HSB,HSTOT,
     *       HT,OMEGA,P,PL,PS,QAP,QAT,QCP,QCPP,QCPT,QDP,QDT,QDTP,QDTT,
     *       R0,RL,RLMAX,RMU,ROTP,ROTV,RRR1,RRR2,RRR3,RS,SJTOT,SKEROT,
     *       SMASS,SS1,SS2,SS3,SS4,SSS1,SSS2,SSS3,T,TEFFL,TEMP,THL,TL,
     *       TLMAX,TLUMX,TRIL,TRIT,TS,X,XMSOL,Z
      INTEGER I,ICHECK,ITMAX,IWRITE,J,JCORE,JENV,JXBEG,JXEND,JXMID,K,
     *       KSAHA,M,MODEL
      LOGICAL*4 LATMO,LC,LCMAX,LDERIV,LPUNCH,LSHELL,LTSCAL
C 10/13/26 MHP via Claude
C COMPMIX arrives as an argument now that COMMON/I2O/ is gone, and is
C passed on to PUTSTORE and WRTLST.  It must be declared CHARACTER here:
C implicit typing would make it REAL*8, since C falls in A-H, and nothing
C would flag that -- F77 does no cross-file interface checking.
      CHARACTER*4 COMPMIX
C MHP 8/25 Fscomp file depreciated,unused variables removed
C      CHARACTER*256 FLAST, FFIRST, FRUN, FSTAND, FFERMI,
C     1    FDEBUG, FTRACK, FSHORT, FMILNE, FMODPT,
C     2    FSTOR, FPMOD, FPENV, FPATM, FDYN, FISO,
C     3    FLLDAT, FSNU, FSCOMP, FKUR,
C     4    FMHD1, FMHD2, FMHD3, FMHD4, FMHD5, FMHD6, FMHD7, FMHD8
C JVS 0712 for call to envint:
C       REAL*8 DUM1(4),DUM2(3),DUM3(3),DUM4(3)
C JVS 10/13 for recalculation of taucz
C       REAL*8 DEL1(JSON), DEL2(JSON)
C end JVS
C 9/25/26 MHP via Claude
C code changed to consolidate all I/O logical unit numbers, previously
C scattered across COMMON/LUOUT/, COMMON/LUNUM/, COMMON/ALEX06/,
C COMMON/ACDPTH/, COMMON/NEWOPAC/, COMMON/LOPAL95/, COMMON/ATMOS2/,
C COMMON/ALATM03/, COMMON/OPALEOS/, and COMMON/SCV2/, into a single
C COMMON/IOUNITS/
C 9/24/26 MHP via Claude
C code changed to remove dead ILLDAT, IKUR from COMMON/LUNUM/
C 9/24/26 MHP via Claude
C code changed to remove dead IDYN from COMMON/LUNUM/
C 9/25/26 MHP via Claude
C code changed to remove dead COMMON/LUNUM/ISCOMP (declared,
C assigned a unit number, but never opened or read anywhere)
C      COMMON/LUFNM/ FLAST, FFIRST, FRUN, FSTAND, FFERMI,
C     1    FDEBUG, FTRACK, FSHORT, FMILNE, FMODPT,
C     2    FSTOR, FPMOD, FPENV, FPATM, FDYN,
C     3    FLLDAT, FSNU, FSCOMP, FKUR,
C     4    FMHD1, FMHD2, FMHD3, FMHD4, FMHD5, FMHD6, FMHD7, FMHD8
C 10/12/26 MHP via Claude
C code changed to extend COMMON/NMLPAR/ to 234 members, adding the
C namelist variables that the physics routines read from 27 COMMON
C blocks which also held derived or working members.  Those blocks keep
C only their non-namelist members; five of them -- NEWMX, VMULT,
C PMMWIND, CCOUT1 and ENVGEN -- had nothing left and are gone.
C Derivation-only namelist variables from the same blocks went to
C COMMON/NMLBYPASS/ instead, not here.
C
C Declared identically in all 121 files that hold any of these members.
C Generated from one member list, so every copy is byte-identical; the
C linker's 'size of symbol changed' warning is the check that they are.
C 10/13/26 MHP via Claude: removed the unused COMMON/CCOUT/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
C DBG PULSE
C 10/13/26 MHP via Claude
C code changed to drop COMMON/PULSE/, declared here but never used.
C*** MHP 5/90 ADD COMMON BLOCK FOR GRAVITATIONAL SETTLING.
C*** MHP 7/91 ADD COMMON BLOCKS FOR SOLAR NEUTRINO I/O.
C MHP 8/25 Removed character file names from common block
C DBG 11/11/91
C 9/25/26 MHP via Claude
C code changed to remove the LISO isochrone-output option
C DBG 7/92 COMMON BLOCK ADDED TO COMPUTE DEBYE-HUCKEL CORRECTION.
C 10/13/26 MHP via Claude
C code changed to drop COMMON/ROTPRT/, declared here but never used.
C MHP 4/09 ADDED OPTION TO SCALE THE SATURATION RATE BY THE OVERTURN TIMESCALE
C 10/13/26 MHP via Claude: removed the unused COMMON/DEUTER/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C JVS 01/11 ACOUSTIC DEPTH
C KC 2025-05-30 reordered common block elements
C COMMON/ACDPTH/TAUCZN,DELADJ(JSON),TAUHE, TNORM, TCZ, WHE, ICLCD,
C 9/25/26 MHP via Claude
C code changed to remove dead IACAT, IJVS, IJENT, IJDEL unit
C reservations from COMMON/ACDPTH/ (declared but never opened anywhere)
C      *LCLCD, AGEOUT(5), IACAT, IJLAST, LJLAST, LJWRT, LADON,LAOLY, IJVS,
C JVS 08/13 IF THE CZ IS BEYOND THE FITTING POINT, STORE ITS LOCATION
C 10/13/26 MHP via Claude
C code changed to remove COMMON/ENVCZ/: ENVRCZ was written once in
C envint.f and read nowhere, and RINT was never referenced at all.  Its
C only reader was the commented-out JVS block deleted from wrtout.f
C earlier in this work, so the block died with it.
C 10/13/26 MHP via Claude: removed the unused COMMON/SOUND/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C G Somers 10/14, Add spot common block
C 10/13/26 MHP via Claude: removed the unused COMMON/TEMP2/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 10/13/26 MHP via Claude: removed the unused COMMON/ROTEN/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C G Somers END


C JVS END
C JVS 10/11 Common block for He3+He3 luminosity
C 10/13/26 MHP via Claude: removed the unused COMMON/GRAB/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C JVS end
C G Somers 3/17, ADDING NEW TAUCZ COMMON BLOCK
      DIMENSION FXION(3),TLUMX(8),HCOMP(15,JSON),HD(JSON),HL(JSON),
     *HP(JSON),HR(JSON),HS(JSON),HS1(JSON),HT(JSON),LC(JSON),
     *PS(3),TS(3),RS(3),CFENV(9),TRIT(3),TRIL(3),OMEGA(JSON),
     * FP(JSON),FT(JSON),ETA2(JSON),R0(JSON),HJM(JSON),HI(JSON),
     * HS2(JSON), CLSNUF(8),GASNUF(8)  ! ID(JSON)
C MHP 8/96 CROSS SECTIONS OF DIFFERENT NEUTRINOS TO THE CHLORINE
C AND GALLIUM EXPERIMENTS; TAKEN FROM NEUTRINO ASTROPHYSICS,P.207.
C note changes in cl37 cross sections (see bahcall and pinsonneault,
C REV.MOD.PHYS., P.895)
      DATA GASNUF/1.18D1,2.15D2,7.14D4,7.17D1,2.40D4,6.04D1,
     *            1.137D2,1.139D2/
      DATA CLSNUF/0.0D0,1.6D1,4.26D4,2.4D0,1.14D4,1.7D0,6.8D0,6.9D0/

      DATA ICHECK/0/
      SAVE

      LTSCAL=.FALSE.
C  RENORMALIZE LUMINOSITY TERMS TLUMX - SKIPPED FOR HE FLASH
      IF(.NOT.LKUTHE) THEN
       THL = TLUMX(1)+TLUMX(2)+TLUMX(3)+TLUMX(4)+TLUMX(5)+TLUMX(6)+
     *   TLUMX(7)+TLUMX(8)
       TEMP = HL(M)/THL
       DO 10 I = 1,8
          TLUMX(I) = TLUMX(I)*TEMP
   10    CONTINUE
      ENDIF
C  WRITE HEADER FILE DESCRIBING THE GLOBAL PROPERTIES OF THE STAR
C  AND THE CENTRAL CONDITIONS TO THE SHORT OUTPUT FILE
C  THIS INFORMATION IS ALSO WRITTEN TO THE MODEL OUTPUT FILE IF
C  A DETAILED BREAKDOWN OF THE STELLAR STRUCTURE IS TO BE PRINTED
C  FOR THIS MODEL.
C
      WRITE(ISHORT,21)
   20 FORMAT(1X,127('*'))
   21 FORMAT(/,1X,127('*'))
      IF(.NOT.LKUTHE) THEN
       WRITE(ISHORT,30)MODEL,SMASS,XNEW,ZNEW,DAGE,DDAGE
   30    FORMAT(1X,'MODEL NO.',I5,2X,'MASS',F13.7,2X,'(X,Z)=(',F11.9,
     *   ',',F11.9,')',2X,'AGE(GYRS)',F14.8,' STEP(YRS)=',F12.0)
      ELSE
       WRITE(ISHORT,40)MODEL,SMASS,XNEW,ZNEW,DAGE,DDAGE
   40    FORMAT(1X,'MODEL NO.',I5,2X,'MASS',F13.7,2X,'(X,Z)=(',F11.9,
     *   ',',F11.9,')',2X,'AGE(GYRS)',F14.8,' STEP(YRS)=',1PE12.4)
      ENDIF
C  CALCULATE MASS OF CENTRAL AND SURFACE CONVECTION ZONES
C  THESE MASSES ARE IN SOLAR UNITS
      IF(JCORE.GT.1) THEN
       COREM = HS1(JCORE)/CMSUN
      ELSE
       COREM = 0.0D0
      ENDIF

C JVS 10/11 Be more care about the true boundary of the convective core
      IF (JCORE.GT.1) THEN
       FX2 = (SDEL(3,JCORE+1)-SDEL(1,JCORE))/
     *       (SDEL(3,JCORE+1)-SDEL(1,JCORE))
       CORERL = HR(JCORE)+FX*(HR(JCORE+1)-HR(JCORE))-CRSUNL
       CORER = DEXP(CLN*CORERL)
      ELSE
       CORER = 0.0D0
      ENDIF
C JVS end

      BOLM = CMBOL-2.5D0*BL
      RL = 0.5D0*(BL + CLSUNL - C4PIL - CSIGL - 4.0D0*TEFFL)
      GL = CGL + STOTAL - RL - RL
C MHP 02/12 MOVED ABOVE SECTION WHERE THESE ARE USED
C  DETERMINE CENTRAL T,P, AND DENSITY USING THE FIRST SHELL VALUES.
C  CENTRAL ETA AND BETA ARE ALSO CALCULATED.
C  EXTRAPOLATE FROM INNER SHELL P AND T TO CENTRAL P AND T
      TEMP =0.5D0*DEXP(CLN*(CC13*(C4PI3L+HD(1)-HS(1))+HD(1)+CGL+HS(1)))
      P = DEXP(CLN*HP(1))
      PL = DLOG10(P + TEMP)
C  SDEL(2,1) IS THE ACTUAL T GRADIENT AT POINT 1( = DEL)
      TL = HT(1) + DLOG10(1.0D0+ TEMP*SDEL(2,1)/P)
      DL = HD(1)
      X = HCOMP(1,1)
      Z = HCOMP(3,1)
      LATMO = .TRUE.
      LDERIV = .FALSE.
C  CALL EQSTAT TO GET TRUE CENTRAL DENSITY, BETA, AND ETA.
C 9/22/26 MHP via Claude
C code changed to remove the MHD equation of state
      IF (LDH) THEN
         XXDH = HCOMP(1,1)
         YYDH = HCOMP(2,1)+HCOMP(4,1)
         ZZDH = HCOMP(3,1)
         ZDH(1) = HCOMP(5,1)+HCOMP(6,1)
         ZDH(2) = HCOMP(7,1)+HCOMP(8,1)
         ZDH(3) = HCOMP(9,1)+HCOMP(10,1)+HCOMP(11,1)
      END IF
      CALL EQSTAT(TL,T,PL,P,DL,D,X,Z,BETA,BETAI,BETA14,FXION,RMU,
     *   AMU,EMU,ETA,QDT,QDP,QCP,DELA,QDTT,QDTP,QAT,QAP,QCPT,QCPP,
     *   LDERIV,LATMO,KSAHA)
C MHP 02/12 MOVED ABOVE TO WHERE FIRST USED
C STORE CENTRAL RHO,P,T FOR LATER USE
      PCENTER = PL
      TCENTER = TL
      DCENTER = DL
C MHP 02/12 FIXED MINOR GLITCH ON BASE OF THE CONVECTION ZONE
C PROPERTIES FOR FULLY CONVECTIVE STARS; TCENTER PCENTER RHOCENTER
C WERE BEING DEFINED AFTER THIS CODE SECTION
      IF(JENV.LT.M) THEN
       IF(JENV.GT.1) THEN
C  FIND MASS FRACTION OF THE ZONE EDGE AT BASE OF SURFACE C.Z.
C JVS 10/11/13 SDEL(1,JENV) IN DENOMINATOR WAS A TYPO. CHANGED TO SDEL(3,JENV)
C            FX = (SDEL(3,JENV)-SDEL(1,JENV-1))/
C     *           (SDEL(3,JENV)-SDEL(1,JENV-1))
            DD2 = SDEL(1,JENV-1)-SDEL(3,JENV-1)
            DD1 = SDEL(1,JENV)-SDEL(3,JENV)
            FX = DD2/(DD2-DD1)
c            HSB = 0.5D0*(HS1(JENV)+HS1(JENV-1))
            HSB = HS1(JENV-1)+FX*(HS1(JENV)-HS1(JENV-1))
            CZsurf_M = (EXP(CLN*HSTOT) - HSB)/CMSUN
C           ENVLM = SMASS-HS1(JENV-1)/CMSUN
C          HSR = 0.5D0*(10.0D0**HR(JENV)+10.0D0**HR(JENV-1))
C          ENVX = HSR/(10.0D0**RL)
C MHP 2/98 FIND RADIUS OF CZ BASE
            CZsurf_RL = HR(JENV-1)+FX*(HR(JENV)-HR(JENV-1))-CRSUNL
            CZsurf_R = EXP(CLN*CZsurf_RL)
            CZsurf_O = SO(JENV-1)+FX*(SO(JENV)-SO(JENV-1))
            CZsurf_TL = HT(JENV-1)+FX*(HT(JENV)-HT(JENV-1))
            CZsurf_DL = HD(JENV-1)+FX*(HD(JENV)-HD(JENV-1))
            CZsurf_PL = HP(JENV-1)+FX*(HP(JENV)-HP(JENV-1))
            CZsurf_T = EXP(CLN*CZsurf_TL)
            CZsurf_D = EXP(CLN*CZsurf_DL)
            CZsurf_P = EXP(CLN*CZsurf_PL)
       ELSE
          CZsurf_M = SMASS
          CZsurf_R = 0.0D0
            CZsurf_T = 10.0D0**TCENTER
            CZsurf_D = 10.0D0**DCENTER
            CZsurf_P = 10.0D0**PCENTER
            CZsurf_O = SO(1)
       ENDIF
      ELSE
       CZsurf_M = 0.0D0
       CZsurf_R = 0.0D0
         CZsurf_T = 0.0D0
         CZsurf_D = 0.0D0
         CZsurf_P = 0.0D0
         CZsurf_O = 0.0D0
      ENDIF
      WRITE(ISHORT,50)M,XENV0,ZENV0,COREM,CZsurf_M, CZsurf_R
   50 FORMAT(1X,'SHELLS=',I5,2X,'(X0,Z0)=(',F9.7,',',F9.7,')',2X,
     *'CONV. ZONE MASSES(MSUN): CORE',F10.7,' ENV.',F10.7,
     *' RAD. FRAC.',F10.7)
      RL = RL - CRSUNL
      WRITE(ISHORT,60)TEFFL,BOLM,BL,RL,GL
   60 FORMAT(1X,'LOG(TEFF)=',F11.8,'  M(BOL)=',F11.7,'  LOG(L/LSUN)='
     *,F12.8,'  LOG(R/RSUN)=',F12.8,'  LOG(G) =',F12.8)
C MHP 02/12 MOVED ABOVE SECTION WHERE THESE ARE USED
C  DETERMINE CENTRAL T,P, AND DENSITY USING THE FIRST SHELL VALUES.
C  CENTRAL ETA AND BETA ARE ALSO CALCULATED.
C  EXTRAPOLATE FROM INNER SHELL P AND T TO CENTRAL P AND T
C      TEMP =0.5D0*DEXP(CLN*(CC13*(C4PI3L+HD(1)-HS(1))+HD(1)+CGL+HS(1)))
C      P = DEXP(CLN*HP(1))
C      PL = DLOG10(P + TEMP)
C  SDEL(2,1) IS THE ACTUAL T GRADIENT AT POINT 1( = DEL)
C      TL = HT(1) + DLOG10(1.0D0+ TEMP*SDEL(2,1)/P)
C      DL = HD(1)
C      X = HCOMP(1,1)
C      Z = HCOMP(3,1)
C      LATMO = .TRUE.
C      LDERIV = .FALSE.
C  CALL EQSTAT TO GET TRUE CENTRAL DENSITY, BETA, AND ETA.
C YC  If LMHD then use MHD equation of state.
C      IF (LMHD) THEN
C         CALL MEQOS(TL,T,PL,P,DL,D,X,Z,BETA,BETAI,BETA14,FXION,RMU,
C     *   AMU,EMU,ETA,QDT,QDP,QCP,DELA,QDTT,QDTP,QAT,QAP,QCPT,QCPP,
C     *   LDERIV,LATMO,KSAHA)
C      ELSE
C      IF (LDH) THEN
C         XXDH = HCOMP(1,1)
C         YYDH = HCOMP(2,1)+HCOMP(4,1)
C         ZZDH = HCOMP(3,1)
C         ZDH(1) = HCOMP(5,1)+HCOMP(6,1)
C         ZDH(2) = HCOMP(7,1)+HCOMP(8,1)
C         ZDH(3) = HCOMP(9,1)+HCOMP(10,1)+HCOMP(11,1)
C      END IF
C      CALL EQSTAT(TL,T,PL,P,DL,D,X,Z,BETA,BETAI,BETA14,FXION,RMU,
C     *AMU,EMU,ETA,QDT,QDP,QCP,DELA,QDTT,QDTP,QAT,QAP,QCPT,QCPP,LDERIV,
C     *LATMO,KSAHA)
C      END IF
      WRITE(ISHORT,70)PL,TL,DL,BETA,ETA,X,Z,HCOMP(9,1)
   70 FORMAT(1X,'CENTER: LOG P=',F10.7,' LOG T=',F10.8,' LOG D=',
     *F10.6,' BETA=',F9.7,' ETA=',0PF10.5,'  X=',0PF9.7,' Z=',F9.7,
     *' O16=',F9.7)
      WRITE(ISHORT,80)(TLUMX(J),J = 1,5),TLUMX(8),TLUMX(6),TLUMX(7)
   80 FORMAT(1X,'ENERGY: PPI',1PE13.6,'  PPII',E13.6,'  PPIII',E13.6,
     *'  CNO',E13.6,/,9X,'TRIPLE ALPHA',E13.6,'  HE-C',E13.6,
     *'  NEUTRINOS',E13.6,'  GRAV',E13.6)
      SS3 = 0.0D0
      SS4 = 0.0D0
      IF(LSHELL) THEN
C H-SHELL VALUES PRINTED OUT - MASSES IN SOLAR UNITS
C SS1 - MASS INTERIOR TO CENTER OF H SHELL; SS2 = MASS OF H SHELL;
C SS3 = HE CORE MASS; SS4 = MASS INTERIOR TO SHELL WITH MAXIMUM T
       SS1 = HS1(JXMID)/CMSUN
       SS2 = (HS1(JXEND) - HS1(JXBEG-1))/CMSUN
       SS3 = HS1(JXBEG-1)/CMSUN
       TLMAX = TL
C LOCATE MAXIMUM T - NOTE DIFFERENT METHOD USED FOR HE FLASH
       IF(.NOT.LKUTHE) THEN
          DO 100 I = 2,M
             IF(HT(I).LT.HT(I-1))GOTO 110
  100       CONTINUE
          I = M + 1
  110       ITMAX = I - 1
          IF(ITMAX.GT.1) THEN
             SS4 = HS1(ITMAX)/CMSUN
             TLMAX = HT(ITMAX)
          ELSE
             SS4 = 0.0D0
             TLMAX = HT(1)
          ENDIF
          WRITE(ISHORT,120)SS1,SS2,SS3,TLMAX,SS4
  120       FORMAT(1X,'H-SHELL MID-PT=',F10.7,' MASS TOTAL=',
     *         F10.7,2X,'HE-CORE MASS=',F10.7,1X,'MAX-T=',F10.7,
     *         ' (MASS=',F9.7,')')
       ELSE
C  HE FLASH
          DO 130 I = 2,M
             IF(HT(I).LT.HT(I-1) .AND. HT(I-1).GT.7.98D0) GOTO 140
  130       CONTINUE
          I = M + 1
  140       ITMAX = I - 1
          IF(ITMAX.GT.1) THEN
             SS4 = HS1(ITMAX)/CMSUN
             TLMAX = HT(ITMAX)
C  ADDITIONAL OUTPUT FOR HE FLASH
             RLMAX = HR(ITMAX)
             LCMAX = LC(ITMAX)
             WRITE(ISHORT,120)SS1,SS2,SS3,TLMAX,SS4
             WRITE(ISHORT,150)LCMAX,RLMAX
  150          FORMAT(1X,'CONVECTION = ',L1,5X,'LOG(R) MAX-T =',F8.5)
          ENDIF
       ENDIF
C  END H-SHELL SECTION
      ENDIF
C     PRINT OUT NEUTRINO RATES FROM ENGEB CALCULATION
      WRITE(ISHORT,160) (FLUXTOT(I),I=1,8)
C 11/09/26 KC via Claude
C code changed to label the neutrino fluxes and capture rates in
C their units.
C 160 FORMAT(1X,'NEUTRINOS 1E10ERG/CM^2 PP,PEP,HEP,BE7,',
  160 FORMAT(1X,'NEUTRINOS 1E10/CM^2/S PP,PEP,HEP,BE7,',
     *  'B8,N13,O15,F17:', 1P8E9.2)
C DBG 7/93 from Bahcall's book p 207 table 8.2
      FL7LI = 0.0D0*FLUXTOT(1)+665.0D0*FLUXTOT(2)+8.4D4*FLUXTOT(3)+
     *        9.6D0*FLUXTOT(4)+3.9D4*FLUXTOT(5)+42.4D0*FLUXTOT(6)+
     *        246.0D0*FLUXTOT(7)+249.0D0*FLUXTOT(8)
      FL37CL = 0.0D0*FLUXTOT(1)+16.0D0*FLUXTOT(2)+4.26D4*FLUXTOT(3)+
     *        2.4D0*FLUXTOT(4)+1.09D4*FLUXTOT(5)+1.7D0*FLUXTOT(6)+
     *        6.8D0*FLUXTOT(7)+6.9D0*FLUXTOT(8)
      FL71GA = 11.8D0*FLUXTOT(1)+215.0D0*FLUXTOT(2)+7.3D4*FLUXTOT(3)+
     *        73.2D0*FLUXTOT(4)+2.43D4*FLUXTOT(5)+61.8D0*FLUXTOT(6)+
     *        116.0D0*FLUXTOT(7)+117.0D0*FLUXTOT(8)
      FL81BR = 0.0D0*FLUXTOT(1)+75.0D0*FLUXTOT(2)+9.0D4*FLUXTOT(3)+
     *        18.3D0*FLUXTOT(4)+2.7D4*FLUXTOT(5)+14.5D0*FLUXTOT(6)+
     *        36.7D0*FLUXTOT(7)+37.0D0*FLUXTOT(8)
      FL98MO = 0.0D0*FLUXTOT(1)+0.0D0*FLUXTOT(2)+10.0D4*FLUXTOT(3)+
     *        0.0D0*FLUXTOT(4)+3.0D4*FLUXTOT(5)+0.0D0*FLUXTOT(6)+
     *        0.0D0*FLUXTOT(7)+0.0D0*FLUXTOT(8)
      FL115IN = 78.0D0*FLUXTOT(1)+576.0D0*FLUXTOT(2)+6.1D4*FLUXTOT(3)+
     *        248.0D0*FLUXTOT(4)+2.5D4*FLUXTOT(5)+224.0D0*FLUXTOT(6)+
     *        355.0D0*FLUXTOT(7)+356.0D0*FLUXTOT(8)
      WRITE(ISHORT,2160) FL7LI,FL37CL,FL71GA,FL81BR,FL98MO,FL115IN
C2160 FORMAT(1X,'NEUTRINO ENERGIES (1.E-36ERG): 7Li=', 1PE9.2,
 2160 FORMAT(1X,'NEUTRINO CAPTURE RATES (SNU): 7Li=', 1PE9.2,
     * ' 37Cl=',1PE9.2,' 71Ga=',1PE9.2,' 81Br=',1PE9.2,' 98Mo=',
     * 1PE9.2, ' 115In=', 1PE9.2)
      FITMAS = HS1(M)/CMSUN
      WRITE(ISHORT,170)FITMAS,HP(M),HT(M),HR(M)
  170 FORMAT(1X,'FIT-POINT    M/MSUN=',F16.12,5X,'(P,T,R) =',3F12.7)
      WRITE(ISHORT,20)
      IF(LTRACK) THEN
C MHP 02/12 MOVED ABOVE TO WHERE FIRST USED
C MHP 8/96
C STORE CENTRAL RHO,P,T FOR LATER USE
C         PCENTER = PL
C         TCENTER = TL
C         DCENTER = DL
c  Total moment of inertia
         HITOT = 0.0D0
         IF(.NOT.LROT)THEN
            DO I = 1,M
               HITOT = HITOT + CC23*HS2(I)*EXP(2.0D0*CLN*HR(I))
            END DO
         ELSE
            DO I = 1,M
               HITOT = HITOT + HI(I)
            END DO
         ENDIF
C MHP 12/09 NEW OPTION TO OUTPUT TRACK INFORMATION IN ONE LINE PER MODEL FORMAT.
         IF(ITRVER .EQ. 0) THEN
C MHP 8/96 ADD LINE TO COMPUTE SNU's for Cl37 and Ga71.
            CLSNU = 0.0D0
            GASNU = 0.0D0
            IF(LSNU) THEN
               DO I = 1,8
                  CLSNU = CLSNU + CLSNUF(I)*FLUXTOT(I)
                  GASNU = GASNU + GASNUF(I)*FLUXTOT(I)
               END DO
            ELSE
               DO I = 1,10
                  FLUXTOT(I) = 0.0D0
               END DO
            ENDIF
C MHP 02/12
C ADDED SURFACE CZ MOMENT OF INERTIA CALCULATION TO NON-ROTATING
C MODELS, AND CORRECTLY ZERO OUT TERMS NOT COMPUTED IN SPHERICAL MODELS
C ROTATION I/O
            HICZ = 0.0D0
            IF(LROT) THEN
               ROTP = MIN(9999.0D0,0.5D0*C4PI/OMEGA(M)/8.64D4)
               ROTV = OMEGA(M)*EXP(CLN*(RL+CRSUNL))*1.0D-5
               IF(JENV.LT.M)THEN
                  DO K = JENV,M
                     HICZ = HICZ + HI(K)
                  END DO
               ENDIF
            ELSE
               ROTP = 0.0D0
               ROTV = 0.0D0
               IF(JENV.LT.M)THEN
                  DO K = JENV,M
                     HICZ = HICZ + CC23*HS2(K)*EXP(2.0D0*CLN*HR(K))
                  END DO
               ENDIF
            ENDIF
C END CHANGED SECTION
C        Get location of bottom, middle, top of B burning shell.
            IF(LSHELL) THEN
             SSS1 = HS1(JXBEG)/CMSUN
             SSS2 = HS1(JXMID)/CMSUN
             SSS3 = HS1(JXEND)/CMSUN
             RRR1 = EXP(CLN*(HR(JXBEG)-RL-CRSUNL))
             RRR2 = EXP(CLN*(HR(JXMID)-RL-CRSUNL))
             RRR3 = EXP(CLN*(HR(JXEND)-RL-CRSUNL))
          ELSE
             SSS1 = 0.0D0
             SSS2 = SSS1
             SSS3 = SSS1
             RRR1 = SSS1
             RRR2 = SSS1
             RRR3 = SSS1
             ENDIF
C JVS 0712 Drop sinkline to get pressure at photosphere (updates PPHOT)
C             ABEG0 = ATMBEG
C            AMIN0 = ATMMIN
C            AMAX0 = ATMMAX
C            EBEG0 = ENVBEG
C            EMIN0 = ENVMIN
C            EMAX0 = ENVMAX
C            ATMBEG = ATMSTP
C            ATMMIN = ATMSTP
C            ATMMAX = ATMSTP
C            ENVBEG = ENVSTP
C            ENVMIN = ENVSTP
C            ENVMAX = ENVSTP
C            IDUM = 0
C            B = DEXP(CLN*BL)
C            FPL = FP(M)
C             FTL = FT(M)
C            KATM = 0
C             KENV = 0
C             KSAHA = 0
CCCC            LPULPT=.FALSE.
C            IXX=0
C            LPRT=.FALSE.
C            LSBC0 = .FALSE.
C            X = HCOMP(1,M)
C             Z = HCOMP(3,M)
C            RLL = 0.5D0*(BL + CLSUNL - 4.0D0*TEFFL - C4PIL - CSIGL)
C            GL = CGL + HSTOT - RLL - RLL
C            PLIM = HP(M)
CC G Somers 10/14, FOR SPOTTED RUNS, FIND THE
CC PRESSURE AT THE AMBIENT TEMPERATURE ATEFFL
C            IF(JENV.EQ.M.AND.SPOTF.NE.0.0.AND.SPOTX.NE.1.0)THEN
C                   ATEFFL = TEFFL - 0.25*LOG10(SPOTF*SPOTX**4.0+1.0-SPOTF)
C            ELSE
C               ATEFFL = TEFFL
C            ENDIF
C            CALL ENVINT(B,FPL,FTL,GL,HSTOT,IXX,LPRT,LSBC0,
C     *            PLIM,RLL,ATEFFL,X,Z,DUM1,IDUM,KATM,KENV,KSAHA,
C     *            DUM2,DUM3,DUM4,LPULPT)
CC G Somers END
C
C 10/13/26 MHP via Claude
C code changed to remove a commented-out JVS block that tracked the CZ
C outside the envelope fitting point.  It was the only code referencing
C LJVS, whose COMMON/JTEST/ is removed in this change, and it also read
C ENVRCZ, which is why that COMMON/ENVCZ/ member has no live consumer.
C G Somers 3/17, ADDED CALL TO NEW TAUCZ AND PPHOT CALCULATION ROUTINE.

C       CALL GETTAU(HCOMP,HR,HP,HD,HG,HS1,HT,FP,FT,TEFFL,  ! KC 2025-05-31
      CALL GETTAU(HCOMP,HR,HP,HD,HS1,HT,FP,FT,TEFFL,
     *            HSTOT,BL,M,LC,CZsurf_R,CMIXL)
      TAUCZ0 = TAUCZ
      PPHOT0 = PPHOT

C JVS 02/12 Added PPHOT and SMASS to the output
            WRITE(ITRACK, 1499) MODEL,M,DAGE,BL,RL,GL,TEFFL,COREM,CZsurf_M,
     *      CZsurf_R,CZsurf_T,CZsurf_D,CZsurf_P,CZsurf_O,TL,DL,PL,BETA,ETA,HCOMP(1,1),HCOMP(2,1),
     1      HCOMP(3,1),(TLUMX(J),J = 1,5),TLUMX(8),TLUMX(7),TLUMX(6),
     2      CLSNU,GASNU,(FLUXTOT(I),I=1,10),(HCOMP(I,1),I=4,11),
     3      (HCOMP(I,M),I=4,15),(HCOMP(I,M),I=1,3),HCOMP(3,M)/HCOMP(1,M),
     4      SJTOT,SKEROT,HITOT,HICZ,OMEGA(M),OMEGA(1),ROTP,ROTV,TAUCZ,
     5      SSS1,SSS2,SSS3,RRR1,RRR2,RRR3,PPHOT,SMASS
C MHP 9/25 added more columns to cz depth to avoid overflow
C     1499       FORMAT(1X,2I8,1P7E16.8,0PF8.4,1P4E12.4,16E16.8,12E10.3,41E16.8)
C MCR 12/25 Preserve precision and 'E' for values w/ 3-digit exponents
 1499       FORMAT(1X,2I8,1P7E17.8E3,1P5E12.4,16E17.8E3,12E10.3,41E17.8E3)
         ELSE IF(ITRVER .EQ.1 .OR. ITRVER .EQ.2) THEN
            WRITE(ITRACK,1500)MODEL,M,DAGE,BL,RL,GL,TEFFL,COREM,CZsurf_M,
     *                     CZsurf_R,CZsurf_T,CZsurf_D,CZsurf_P,CZsurf_O
 1500       FORMAT(1X,2I8,1P7E16.8,0PF8.4,1P4E12.4)
            WRITE(ITRACK,1509)TL,DL,PL,BETA,ETA,HCOMP(1,1),HCOMP(2,1),
     1                     HCOMP(3,1),HITOT
 1509       FORMAT(1X,1P9E16.8)
 1510       FORMAT(1X,1P8E16.8)
            WRITE(ITRACK,1510)(TLUMX(J),J = 1,5),
     1                     TLUMX(8),TLUMX(7),TLUMX(6)

C MHP 8/96 ADD LINE TO COMPUTE SNU's for Cl37 and Ga71.
            CLSNU = 0.0D0
            GASNU = 0.0D0
            DO I = 1,8
               CLSNU = CLSNU + CLSNUF(I)*FLUXTOT(I)
               GASNU = GASNU + GASNUF(I)*FLUXTOT(I)
            END DO
          WRITE(ITRACK, 1515) CLSNU,GASNU,(FLUXTOT(I),I=1,10)
 1515       FORMAT(1X,2F8.3,1P10E10.3)
            WRITE(ITRACK,1510)(HCOMP(I,1),I=4,11)
C ADD SURFACE X,Y,Z,Z/X.
            WRITE(ITRACK,1520)(HCOMP(I,M),I=4,15),
     *        (HCOMP(I,M),I=1,3),HCOMP(3,M)/HCOMP(1,M)
 1520       FORMAT(1X,1P8E16.8,/,1X,1P8E16.8)
C ROTATION I/O
            IF(LROT) THEN
C MHP 8/25 removed limit on rotation period output
C     ROTP = MIN(9999.0D0,0.5D0*C4PI/OMEGA(M)/8.64D4)
               ROTP = 0.5D0*C4PI/OMEGA(M)/8.64D4
               ROTV = OMEGA(M)*EXP(CLN*(RL+CRSUNL))*1.0D-5
               HICZ = 0.0D0
               IF(LC(M))THEN
                  DO K = JENV,M
                     HICZ = HICZ + HI(K)
                  END DO
               ELSE
                  HICZ = 0.0D0
               ENDIF
            ENDIF
C        Get location of bottom, middle, top of B burning shell.
            IF(LSHELL) THEN
             SSS1 = HS1(JXBEG)/CMSUN
             SSS2 = HS1(JXMID)/CMSUN
             SSS3 = HS1(JXEND)/CMSUN
             RRR1 = EXP(CLN*(HR(JXBEG)-RL-CRSUNL))
             RRR2 = EXP(CLN*(HR(JXMID)-RL-CRSUNL))
             RRR3 = EXP(CLN*(HR(JXEND)-RL-CRSUNL))
             ELSE
             SSS1 = 0.0D0
             SSS2 = SSS1
             SSS3 = SSS1
             RRR1 = SSS1
             RRR2 = SSS1
             RRR3 = SSS1
          ENDIF
            WRITE(ITRACK,1530)SSS1,SSS2,SSS3,RRR1,RRR2,RRR3
 1530       FORMAT(1X, 1P6E16.8)
         ENDIF
C        ROTATION STUFF
C 4/09 ADDED TAUCZ TO ROTATION INFORMATION
         IF (ITRVER .EQ. 2) THEN

            WRITE(ITRACK,1540)SJTOT,SKEROT,HITOT,HICZ,OMEGA(M),
     *                     OMEGA(1),ROTP,ROTV,TAUCZ
 1540       FORMAT(1X, 1P6E13.5,0P,2F11.5,1E13.5)
         END IF
         IF (ITRVER .EQ. 3) THEN
C        RATIO OF GRAV TO TOTAL ENERGY
C       GROTOT = 100.0*TLUMX(7)/HL(M)
            WRITE(ITRACK,1501)MODEL,M,DAGE,BL,RL,GL,TEFFL,COREM,CZsurf_M,
     *      CZsurf_R, XNEW
 1501       FORMAT(1X,2I8,1P5E13.5, 1P2E11.3, 0PF8.4, 1PE13.5)

         END IF
      ENDIF

C 9/25/26 MHP via Claude
C code changed to remove the LISO isochrone-output option
C MHP 8/25 Fscomp depreciated, call commented out
C     WRITE OUT SURFACE COMPOSITIONS TO FILE ISCOMP IF extended comp MODEL.
C      IF(LEXCOM) THEN
C       OPEN(UNIT=ISCOMP,FILE=FSCOMP, FORM='FORMATTED',
C     *        STATUS='UNKNOWN',ACCESS='APPEND')
C       WRITE(ISCOMP,235)MODEL,DAGE,HCOMP(4,M),HCOMP(5,M),HCOMP(6,M),
C     *                HCOMP(7,M),HCOMP(14,M),HCOMP(15,M)
C  235    FORMAT(I4,F13.9,1P6E10.3)
c       CLOSE(ISCOMP)
C      ENDIF
C
C G Somers 11/14, WRITE THE LAST MODEL TO .LAST, AND IF LSTORE=T AND WE'RE ON
C A STORING TIMESTEP, WRITE THE EXTENDED INFORMATION TO LSTORE. IF NOT, GRAB
C THE PULSATION INFO IF LPULSE=TRUE.
C
C  STORE LAST CONVERGED MODEL IN LOGICAL UNIT ILAST
C  IF LSTORE = T, STORE EVERY NPUNCH MODELS IN LOGICAL UNIT ISTOR
C  IF LSTPCH = T, STORE THE LAST MODEL CALCULATED IN A RUN
      IWRITE = ILAST
      CALL WRTLST(IWRITE,HCOMP,HD,HL,HP,HR,HS,HT,LC,TRIT,TRIL,PS,
     *TS,RS,CFENV,FTRI,TLUMX,JCORE,JENV,MODEL,M,SMASS,TEFFL,BL,HSTOT,
     *DAGE,DDAGE,OMEGA,CMIXL,COMPMIX)
C
C  PRINT OUT MODEL DETAILS IF REQUESTED FOR THIS MODEL. THIS IS ALL DONE
C  IN THE SR PUTSTORE.
C
      IF(LSTORE.AND.MOD(MODEL,NPRTMOD).EQ.0) THEN
       CALL PUTSTORE(HCOMP,HD,HL,HP,HR,HS,HT,LC,TRIT,TRIL,PS,
     *   TS,RS,CFENV,FTRI,TLUMX,JCORE,JENV,MODEL,M,SMASS,TEFFL,BL,
     *   HSTOT,DAGE,DDAGE,OMEGA,HS1,ETA2,R0,FP,FT,HJM,HI,CMIXL,XMSOL,COMPMIX)
       LPUNCH = .FALSE.
      ENDIF
c the call to putstore above creates the necessary pulsation output for LPULSE.
c however, in the event that the above block is not executed and pulsation
c output is desired, call wrtmod.
      IF(.NOT.(LSTORE.AND.MOD(MODEL,NPRTMOD).EQ.0) .AND. LPULSE) THEN
       IF(LMILNE) CALL WRTMIL(HCOMP,HD,HL,HP,HR,HS1,M,MODEL)
C        CALL WRTMOD(M,LSHELL,JXBEG,JXEND,JCORE,JENV,HCOMP,HS1,HD,HL,
C      *   HP,HR,HT,LC,MODEL,BL,TEFFL,OMEGA,FP,FT,ETA2,R0,HJM,HI,HS,
C      *   DAGE)  ! KC 2025-05-31
       CALL WRTMOD(M,JENV,HCOMP,HS1,HD,HL,
     *   HP,HR,HT,MODEL,BL,TEFFL,FP,FT,HS,DAGE,CMIXL,XMSOL)
      ENDIF
C G Somers END

C JVS 01/11 Added new track file output format, +manipulations for stitching
C together the interior and envelope pieces. Columns 68,69,70 are normalized
C acoustic depth, depth to CZ and acoustic crossing time, respectively.
        IF (LACOUT) THEN
            IF(JENV.GT.1 .AND. LADON) THEN
                  CALL CALCAD(HR, CZsurf_RL, M, HD, HP,HT,BL, FP, FT, HSTOT,
C      *            LPRT, TEFFL, HCOMP, NKK, DAGE, DDAGE, JENV)  ! KC 2025-05-31
     *            TEFFL, HCOMP, DAGE, JENV, CMIXL)
            ELSE IF (JENV.EQ.1) THEN
                  TAUCZN=0.0D0
            ENDIF
            IF (LC(M)) THEN
                  ICHECK=1
            ELSE IF (.NOT. LC(M)) THEN
                  ICHECK = 0
            ENDIF

        IF (LJLAST) THEN
         IWRITE = IJLAST
         CALL WRTLST(IWRITE,HCOMP,HD,HL,HP,HR,HS,HT,LC,TRIT,TRIL,PS,
     *   TS,RS,CFENV,FTRI,TLUMX,JCORE,JENV,MODEL,M,SMASS,TEFFL,BL,HSTOT,
     *   DAGE,DDAGE,OMEGA,CMIXL,COMPMIX)
        ENDIF

            WRITE(ITRACK, 1800) MODEL,M,DAGE,BL,RL,GL,TEFFL,COREM,CZsurf_M,
     *      CZsurf_R,CZsurf_T,CZsurf_D,CZsurf_P,CZsurf_O,TL,DL,PL,BETA,ETA,HCOMP(1,1),HCOMP(2,1),
     1      HCOMP(3,1),(TLUMX(J),J = 1,5),TLUMX(8),TLUMX(7),TLUMX(6),
     2      CLSNU,GASNU,(FLUXTOT(I),I=1,10),(HCOMP(I,1),I=4,11),
     3      (HCOMP(I,M),I=4,15),(HCOMP(I,M),I=1,3),HCOMP(3,M)/HCOMP(1,M),
     4      SJTOT,TAUCZN,TCZ,TNORM,TAUHE,WHE,TATMOS,ROTV,TAUCZ,
     5      SSS1,SSS2,SSS3,RRR1,RRR2,RRR3, ICHECK
 1800      FORMAT(1X,2I8,1P7E16.8,0PF8.4,1P4E12.4,16E16.8,12E10.3,
     *            39E16.8, I8)

C JVS END
       ENDIF

      RETURN
      END
