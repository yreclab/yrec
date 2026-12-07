C $$$$$$
C       SUBROUTINE VCIRC(HJM,HR,HRU,IMIN,IMAX,IT,LCZ,M,OMEGA,LDO,  ! KC 2025-05-31
      SUBROUTINE VCIRC(HR,HRU,IMIN,IMAX,IT,LCZ,M,OMEGA,LDO,
     *                 QWLNR,QWRMAX,HV,CLTOT,DT,HP,FACI)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/VFACT/ into VFACT_MOD.
      USE VFACT_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/TEMP2/ into TEMP2_MOD.
      USE TEMP2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/TAUKH/ into TAUKH_MOD.
      USE TAUKH_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/QUADRU/ into QUADRU_MOD.
      USE QUADRU_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/QUADD/ into QUADD_MOD.
      USE QUADD_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OLDROT2/ into OLDROT2_MOD.
      USE OLDROT2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/MDPHY/ into MDPHY_MOD.
      USE MDPHY_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/INTVAR/ into INTVAR_MOD.
      USE INTVAR_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/EGRIDDER/ into EGRIDDER_MOD.
      USE EGRIDDER_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DIFAD3/ into DIFAD3_MOD.
      USE DIFAD3_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DIFAD2/ into DIFAD2_MOD.
      USE DIFAD2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/NMLPAR/ into NMLPAR_MOD.
      USE NMLPAR_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CONSTANTS/ into CONSTANTS_MOD.
      USE CONSTANTS_MOD
C 10/20/26 MHP via Claude
C code changed to replace implicit typing with IMPLICIT NONE and
C explicit declarations.
      IMPLICIT NONE
      REAL*8 AMUMI,CC,CLTOT,DDEL,DDTEST,DDTEST2,DELL,DLNJMDR,DLNJMDR0,
     *       DLNWDR,DLNWDR0,DR,DT,DV,FACI,FCC,FM,FX,FX2,FXX,FXX2,GMID,
     *       HP,HR,HRU,HV,OMEGA,PHI2,PHIS2,PHISTD,Q0,Q1,Q2,QMU,QP,QQ,
     *       QQQ,QW,QWLNR,QWR,QWRMAX,QWRMX,QWRMX2,RMID,THDIFMI,TKHS,V2,
     *       VEST,VGSFT,VISCMI,VMU2,VMUP,WM,WMID,WMIN
      INTEGER I,I0,I1,IMAX,IMIN,IT,M
      LOGICAL*4 LCZ,LDO

C 10/13/26 MHP via Claude
C FACI is now a dummy argument, formerly COMMON/INTFAC/.
      DIMENSION FACI(4,JSON)
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
C 10/11/26 MHP via Claude
C code changed to remove LSCRIB from COMMON/CCOUT/: it was declared
C positionally in all 17 files sharing this block but never read or
C written in executable code anywhere, and no namelist file sets it.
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
C 10/13/26 MHP via Claude
C code changed to replace COMMON/INTFAC/ with an explicit argument:
C setupv.f fills FACI and vcirc.f reads it, both called only from
C seculr.f, which now owns the storage.
C MHP 3/92 COMMON BLOCKS ADDED FOR SHEAR VELOCITY AND MU INHIBITION.
C 10/13/26 MHP via Claude: removed the unused COMMON/IOUNITS/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C      JvS 09/25 CHANGED VARIABLE NAMES TO BE CONSISTENT ACROSS ALL SUBROUTINES
C      COMMON/MDPHY/HAMU(JSON),CP(JSON),DELM(JSON),DELAM(JSON),
C     *     DELRM(JSON),SESUM(JSON),OM(JSON),SQDT(JSON),
C     *     THDIF(JSON),SVEL(JSON),VISC(JSON),EPSM(JSON)
C MHP 06/02 ADDED FACT7 AND FACT8 FOR DIF/AD TREATMENT
C 10/9/26 MHP via Claude
C code changed to convert COMMON/PREVMU/ and COMMON/INTVR2/ to plain
C local arrays: both are declared only in this file (confirmed via a
C codebase-wide scan), so there's nothing to share via COMMON. The
C existing blanket SAVE statement below already preserves their
C values across calls, same as COMMON did (VMUP specifically needs
C this: it holds the prior iteration's VMU for a damping blend when
C IT.GT.1).
      DIMENSION VMUP(JSON)
      DIMENSION AMUMI(JSON),THDIFMI(JSON),VISCMI(JSON),WM(JSON)
C 3/93 QUADRUPOLE DRIVING TERM ADDED.
C MHP 9/93
C 10/13/26 MHP via Claude
C code changed to drop COMMON/VARFC/, declared here but never used.
C MHP 11/94 ADVECTIVE VELOCITY AND DIFFUSIVE COMPONENT.
C MHP 06/02
C HIGHER ORDER TERMS IN M.C. VELOCITY
C Time change of theta
C DEFINITION TERMS FOR THE SECOND AND THIRD DERIVATIVE
C TERMS
C MHP 4/26 RESTORED VMU2, NOW USED
C     DIMENSION HJM(JSON),HR(JSON),HRU(JSON),LCZ(JSON),OMEGA(JSON),  ! KC 2025-05-31
      DIMENSION HR(JSON),HRU(JSON),LCZ(JSON),OMEGA(JSON),
     *          QWLNR(JSON),QWRMAX(JSON),HV(JSON),VMU2(JSON),
     *          HP(JSON)
C SPEED OF LIGHT.
C 11/09/26 KC via Claude
C code changed to restore the speed of light, CC, used by TKHS.
      DATA CC/2.99792458D10/
      SAVE

C   SKIPPING CONVECTIVE REGIONS, CHECK FOR INSTABILITY AGAINST EACH
C   SECULAR MECHANISM.IF UNSTABLE,COMPUTE A CIRCULATION VELOCITY.
C   THE PROCEDURE FOR CALCULATING STABILITY IS AS FOLLOWS:
C      STABILITY IS CALCULATED FOR THE I/I-1 INTERFACE.
C      EACH STABILITY CRITERION IS EXPRESSED AS FOLLOWS:
C       A COMBINATION OF VARIABLES(RHO,P,ETC.)STORED AT EACH SHELL
C       MULTIPLIED BY A GRADIENT BETWEEN THE SHELLS MUST BE LESS THAN
C       SOME CRITICAL NUMBER.

      LDO = .FALSE.
C  STORE THE OLD VELOCITY ESTIMATES FOR LATER USE.
      IF(IT.GT.1)THEN
         DO 5 I = IMIN,IMAX
            VMUP(I) = VMU(I)
            VGSF0(I) = VGSF(I)
            VES0(I) = VES(I)
            VSS0(I) = VSS(I)
    5    CONTINUE
         IF(LDIFAD)THEN
            DO I = IMIN,IMAX
               VESA0(I) = VESA(I)
               VESD0(I) = VESD(I)
            END DO
         ENDIF
      ENDIF
      DO 10 I = 1,M
         HV(I) = 0.0D0
         VES(I) = 0.0D0
         VGSF(I) = 0.0D0
         VSS(I) = 0.0D0
         VMU(I) = 0.0D0
   10 CONTINUE
C  MEAN MOLECULAR WEIGHT (AS WELL AS QUANTITIES WHICH DEPEND ON IT) AND
C  THE ANGULAR VELOCITY DISTRIBUTION CHANGE DURING A DIFFUSION TIMESTEP.
C  FIND THE NEW VALUES AT THE MIDPOINT IN RADIUS BETWEEN MASS SHELLS
C  WHERE STABILITY IS EVALUATED.  4 POINT LAGRANGIAN INTERPOLATION IS USED
C  FOR THE KINEMATIC VISCOSITY AND THERMAL DIFFUSIVITY.
C  TREATMENT OF FIRST INTERFACE.
      IF(IMIN.LT.3)THEN
         VISCMI(2)=EXP(LOG(VISCM(1))*FACI(1,2)+LOG(VISCM(2))*FACI(2,2)+
     *            LOG(VISCM(3))*FACI(3,2)+LOG(VISCM(4))*FACI(4,2))
         THDIFMI(2)=EXP(LOG(THDIFM(1))*FACI(1,2)+LOG(THDIFM(2))*FACI(2,2)
     *            +LOG(THDIFM(3))*FACI(3,2)+LOG(THDIFM(4))*FACI(4,2))
         I0=3
      ELSE
         I0=IMIN
      ENDIF
C  TREATMENT OF LAST INTERFACE.
      IF(IMAX.EQ.M)THEN
         VISCMI(M)=EXP(LOG(VISCM(M-3))*FACI(1,M)+LOG(VISCM(M-2))*FACI(2,M)
     *            +LOG(VISCM(M-1))*FACI(3,M)+LOG(VISCM(M))*FACI(4,M))
         THDIFMI(M)=EXP(LOG(THDIFM(M-3))*FACI(1,M)+LOG(THDIFM(M-2))*
     *            FACI(2,M)+LOG(THDIFM(M-1))*FACI(3,M)+
     *            LOG(THDIFM(M))*FACI(4,M))
         I1=M-1
      ELSE
         I1=IMAX
      ENDIF
C  GENERAL CASE.
      DO 20 I = I0,I1
         VISCMI(I)=EXP(LOG(VISCM(I-2))*FACI(1,I)+LOG(VISCM(I-1))
     *            *FACI(2,I)+LOG(VISCM(I))*FACI(3,I)+LOG(VISCM(I+1))
     *            *FACI(4,I))
         THDIFMI(I)=EXP(LOG(THDIFM(I-2))*FACI(1,I)+LOG(THDIFM(I-1))
     *            *FACI(2,I)+LOG(THDIFM(I))*FACI(3,I)+LOG(THDIFM(I+1))
     *            *FACI(4,I))
   20 CONTINUE
C USE LINEAR INTERPOLATION FOR OMEGA AND MU.
      DO I = 2,M
         AMUMI(I) = 0.5D0*(AMUM(I)+AMUM(I-1))
         WM(I) = 0.5D0*(OMEGA(I)+OMEGA(I-1))
      END DO
C MHP 4/26 RESTORED PRIOR KT OPTION, DEFAULT USES ZAHN & MAEDER
C MHP 8/03 OMITTED OLD KM1974 MERIDIONAL CIRCULATION VELOCITY ESTIMATE.
C THE IES FLAG IS THEREFORE NO LONGER IN USE.
C
C KIPPENHAHN AND MOLLENHOF(1974) MERIDIONAL CIRCULATION VELOCITY.
      IF(IES.EQ.2)THEN
         DO 30 I = IMIN,IMAX
C  SKIP CONVECTIVE INTERFACES.
            IF(LCZ(I).AND.LCZ(I-1))GOTO 30
C  EDDINGTON CIRCULATION.  VELOCITY DEFINED IN SR SETUPV.
            DR = HRU(I)-HRU(I-1)
            DV = ((OMEGA(I)*HRU(I))**2-(OMEGA(I-1)*HRU(I-1))**2)/DR
C QUADRUPOLE TERM, AS PER ZAHN (1992), ADDED.
            GMID = 0.5D0*(GG(I)+GG(I-1))
C THE VARIATION IN GRAVITY ON A LEVEL SURFACE CAN BE EXPRESSED IN
C GENERAL AS 1/3 OMEGA**2 *D/DR((R**2 - PHI)/G), WHERE G IS THE
C LOCAL AVERAGE GRAVITY (~GM/R**2) AND PHI IS THE QUADRUPOLE MOMENT.
C THE CLASSICAL EXPRESSION NEGLECTS THE QUADRUPOLE AND THE SPATIAL
C DERIVATIVE OF THE MASS (PHISTD).  THE VELOCITY ESTIMATE FOR
C MERIDIONAL CIRCULATION IS THEREFORE MULTIPLED BY THE RATIO OF
C THE CORRECTED EXPRESSION TO THE CLASSICAL ONE (RAT).
            PHISTD = 2.0D0*CC23*WM(I)**2*RM(I)/GMID
            PHIS2 = CC13*WM(I)**2*(HRU(I)**2/GG(I)-
     *              HRU(I-1)**2/GG(I-1))/DR
            PHI2 = (QUAD(I-1)/GG(I-1)-QUAD(I)/GG(I))/DR
            RAT(I) = (PHIS2+PHI2)/PHISTD
            RAT(I) = PHIS2/PHISTD
            VES(I) = ABS(FACT1(I)*(FACT2(I)*RAT(I)*WM(I)**2
     *               +FACT6(I)*DV))
   30    CONTINUE
      ELSE
C ZAHN (1991) VELOCITY ESTIMATE.
         DO 31 I = IMIN,IMAX
            IF(LCZ(I).AND.LCZ(I-1))GOTO 31
C ORIGINAL ESTIMATE,USING DG/G = W**2 R**3 / GM.
            VES(I) = WM(I)**2*(FES1(I)+WM(I)**2*FES2(I))
C QUADRUPOLE TERM ADDED, DG/G COMPUTED AS PER ZAHN 1992.
            DR = HRU(I) - HRU(I-1)
            GMID = 0.5D0*(GG(I)+GG(I-1))
            PHISTD = 2.0D0*CC23*WM(I)**2*RM(I)/GMID
            PHIS2 = CC13*WM(I)**2*(HRU(I)**2/GG(I)-
     *              HRU(I-1)**2/GG(I-1))/DR
            PHI2 = (QUAD(I-1)/GG(I-1)-QUAD(I)/GG(I))/DR
            QW = WM(I)*(OMEGA(I)-OMEGA(I-1))/DR
            RAT(I) = (PHIS2+PHI2)/PHISTD
            IF(RAT(I).LT.0.0D0)THEN
               WRITE(*,303)I,RAT(I),PHISTD,PHIS2,PHI2,
     *         QUAD(I),QUAD(I-1),GG(I),GG(I-1),HRU(I),
     *         HRU(I-1)
 303  FORMAT(I5,' RAT ',1PE10.3,' POT SPH,CYL,QUA',
     *             3E10.3/' QUA,G,R ',6E12.3)
            ENDIF
            IF(.NOT.LDIFAD)THEN
               VES(I) = ABS(RAT(I)*VES(I)-FES3(I)*QW)
            ELSE
C MHP 05/02 ADD FACTOR OF 1/5 HERE
C               VESA(I) = RAT(I)*VES(I)
C               VESD(I) = ABS(FES3(I)*WM(I)**2)
C MHP 06/02 ADDED D THETA/DT TERM
               THN(I) = FESTIME(I)*(THM(I)*QW-THP(I))/DT
               VESA(I) = 0.2D0*(RAT(I)*VES(I)+THN(I))
               Q1 = FACT7(I)*WM(I)**2
               Q2 = FACT8(I)*QW
               Q0 = FES3(I)*WM(I)**2
C               VESD(I) = 0.2D0*ABS(FES3(I)*WM(I)**2)
C               VESD(I) = 0.2D0*ABS(Q0+Q1+Q2)
               VESD(I) = 0.2D0*(Q0+Q1+Q2)
C SECOND ORDER TERM
               VESD2(I) = 0.2D0*FACD2(I)*WM(I)
C THIRD ORDER TERM
               VESD3(I) = 0.2D0*FACD3(I)*WM(I)
C               VES(I) = ABS(RAT(I)*VES(I)+THN(I)-FES3(I)*QW)
               VES(I) = RAT(I)*VES(I)+THN(I)+
     *                  (FES3(I)+FACT7(I))*QW+
     *                  FACT8(I)*((OMEGA(I)-OMEGA(I-1))/DR)**2
               EQQCOD(I) = QQCOD(I)*WM(I)
            ENDIF
   31    CONTINUE
      ENDIF
C MHP 4/26 RESTORED PRIOR KT OPTION, DEFAULT USES ZAHN & MAEDER
C     INHIBITION CAUSED BY GRADIENTS IN MEAN MOLECULAR WEIGHT.
C INCLUDE ONLY THE ZAHN & MAEDER 1998 TREATMENT, WHERE (DEL - DEL AD) IS
C REPLACED BY (DEL + DEL MU - DEL AD).  RETAIN IMU FLAG FOR LATER USE.
      IF(IMU.EQ.3)THEN
C  FICTITIOUS MU CURRENTS THAT OPPOSE ES CIRCULATION CALCULATED HERE.
         DO I = IMIN,IMAX
            IF(LCZ(I).AND.LCZ(I-1))GOTO 32
C SQUARE ROOT OF TKH*,KIPPENHAHN,IAU#66,P.23,USING EQ.(12)FOR D ON P.25.
C NOTE FACTOR OF G IS SUBSUMED IN FACT4.
            TKHS = SQRT(VISCMI(I)*CC/THDIFMI(I))
            QMU = (AMUM(I)-AMUM(I-1))/(HRU(I)-HRU(I-1))
            VMU(I) = ABS(FMU*FACT1(I)*FACT4(I)*AMUMI(I)*QMU/TKHS)
            VMU2(I)=FMU*HGM(I)*ABS(QMU)/AMUMI(I)/WM(I)**2
 32         CONTINUE
         END DO
C LOCAL TIMESCALE ESTIMATE FOR MU INHIBITION.
C ASSUMES V/L = OMEGA.
      ELSE
C     ELSE IF(IMU.EQ.2)THEN
C MHP 06/02 REPLACE WITH THE ZAHN&MAEDER 1998 PRESCRIPTION
         DO I = IMIN,IMAX
            QMU = LOG(AMUM(I))-LOG(AMUM(I-1))
            QP = CLN*(HP(I)-HP(I-1))
            DDEL=DDELM(I)+ QMU/QP
            DDTEST = MAX(DDELM(I),1.0D-3)
            DDTEST2 = MAX(DDEL,1.0D-3)
            QQQ = DDTEST/DDTEST2
            VES(I) = VES(I)*QQQ
            IF(LDIFAD)THEN
               VESA(I) = VESA(I)*QQQ
               VESD(I) = VESD(I)*QQQ
               VESD2(I) = VESD2(I)*QQQ
               VESD3(I) = VESD3(I)*QQQ
            ENDIF
            Q1 = FACT7(I)*WM(I)**2*QQQ
            Q0 = FES3(I)*WM(I)**2*QQQ
            DR = HRU(I) - HRU(I-1)
            V2 = 0.2D0*(Q0+Q1)*(OMEGA(I)-OMEGA(I-1))/DR/WM(I)
C ADD MU GRADIENTS TO VELOCITY ESTIMATES
            FESTIME(I) = FESTIME(I)*QQQ
            FV0(I) = FV0(I)*QQQ
C         WRITE(*,911)I,WM(I),VESA(I),V2,Q0,Q1,THN(I),VES(I),QQQ
C 911           FORMAT(I5,1P8E12.3)
         END DO
C         DO 33 I = IMIN,IMAX
C            IF(LCZ(I).AND.LCZ(I-1))GOTO 33
C            DR = HRU(I) - HRU(I-1)
C            VMU(I)=FMU*HGM(I)*ABS(AMUM(I)-AMUM(I-1))/DR/AMUMI(I)
C     *             /WM(I)**2
C   33    CONTINUE
C ALTERNATE EXPRESSION : D = D0/(1+R*DEL MU/MU)
C THIS IS ACTUALLY SIMILAR TO THE ZM98 FORMULA, THEREFORE OBSOLETE.
C SHOULD HAVE PUBLISHED IT - OH WELL.
C      ELSE
C         DO 34 I = IMIN,IMAX
C            IF(LCZ(I).AND.LCZ(I-1))GOTO 34
C            DR = HRU(I) - HRU(I-1)
C            DDEL = DELAMI(I)/MAX(1.0D-6,DELAMI(I)-DELMI(I))
C            VMU(I)=FMU*RM(I)*DDEL*ABS(AMUM(I)-AMUM(I-1))/DR/AMUMI(I)
C 34         CONTINUE
      ENDIF
C  GSF INSTABILITY.  VELOCITY DEFINED IN SR SETUPV.
C OMIT ALL BUT THE KIPPENHAHN 1980 ESTIMATE.
C IGSF IS RETAINED, AND THE VALUE DETERMINES WHAT IS PERMITTED TO
C INHIBIT IT.
C IGSF = 0: INHIBITED BY VISCOSITY AND MU GRADIENTS
C IGSF = 1: NEITHER VISCOSITY NOR MU GRADIENTS INHIBIT
C IGSF = 2: INHIBITED BY VISCOSITY ONLY
C NOTE THAT THE ABCD INSTABILITY - RELATED TO THE GSF INSTABILITY -
C WOULD NOT BE INHIBITED BY VISCOSITY/MU GRADIENTS, SO INCLUDING IT
C IS EQUIVALENT TO SETTING IGSF=1 (THE ORIGINAL K1980 ESTIMATE).
C THE INHIBITION FACTORS COME FROM SUBSEQUENT WORK BY SPRUIT.
C      IF(IGSF.EQ.0 .OR. IGSF.EQ.2 .OR. IGSF.EQ.1)THEN
c KIPPENHAHN (1980) ESTIMATE
      DO 40 I = IMIN,IMAX
         IF(LCZ(I).AND.LCZ(I-1))GOTO 40
C MHP 8/93 STABILITY CONDITION ADDED, NEGLECTING THE EFFECTS OF
C MU GRADIENTS.
         IF(IGSF.EQ.2 .OR. IGSF.EQ.0)THEN
            QWRMX = 2.0D0*SQRT(VISCMI(I)/THDIFMI(I))*QWRMAX(I)
            IF(ABS(QWLNR(I)).LT.QWRMX)THEN
               VGSF(I) = 0.0D0
               GOTO 40
            ELSE
              FXX = SQRT((ABS(QWLNR(I))-QWRMX)/QWRMX)
            ENDIF
         ELSE
            FXX = 1.0D0
         ENDIF
         DR = HRU(I)-HRU(I-1)
         IF(IGSF.EQ.0)THEN
            QWRMX=2.0D0*SQRT(HGM(I)*ABS(AMUM(I)-AMUM(I-1))
     *            /DR/AMUMI(I))
            IF(ABS(QWLNR(I)).LT.QWRMX)THEN
               VGSF(I) = 0.0D0
               GOTO 40
            ELSE
C MHP 05/02 ADDED TESTS TO AVOID DIVIDE BY ZERO
C                  FXX2 = SQRT((ABS(QWLNR(I))-QWRMX)/QWRMX)
               QQ = 1.0D-2*QWLNR(I)
               IF(ABS(QWRMX).LT.ABS(QQ))THEN
                  FXX2 = 1.0D0
               ELSE
                  IF(ABS(QWRMX).LT.1.0D-20)THEN
                     FXX2 = 1.0D0
                  ELSE
                     FXX2 = SQRT((ABS(QWLNR(I))-QWRMX)/QWRMX)
                  ENDIF
               ENDIF
               FXX = MIN(FXX,FXX2)
            ENDIF
         ENDIF
         RMID = 0.5D0*(HRU(I)+HRU(I-1))
         DLNWDR = ABS(LOG(OMEGA(I))-LOG(OMEGA(I-1)))/DR
C GSF IS TRIGGERED BY D OMEGA/DZ NONZERO (I.E. ROTATION NOT
C ON CYLINDERS,WHICH IS TRUE IN GENERAL IN OUR MODELS), OR
C BY D LN(J/M)/DR < 0, WHICH SOMETIMES OCCURS.
C IF D LN(J/M)/DR < 0, CHECK SECOND CRITERIA AND USE THE LARGEST
C VELOCITY; OTHERWISE,USE ONLY D OMEGA/DZ NON-ZERO CRITERION.
         IF(OMEGA(I)*HRU(I)**2.LT.OMEGA(I-1)*HRU(I-1)**2)THEN
            DLNJMDR = ABS(2.0D0/RMID+(LOG(OMEGA(I))-
     *                LOG(OMEGA(I-1)))/DR)
            FX = MAX(2.0D0*DLNJMDR,0.25D0*DLNWDR)
C FACTOR OF R IN THE DENOMINATOR OCCURS BECAUSE ALL THE CIRCULATION
C VELOCITIES ARE LATER MULTIPLIED BY R (THE "LENGTH SCALE").
            VGSF(I) = FGSFK(I)*FX*THDIFMI(I)*WM(I)**2/RMID
         ELSE
            VGSF(I)=0.25D0*FGSFK(I)*THDIFMI(I)*DLNWDR*WM(I)**2/RMID
         ENDIF
         VGSF(I) = ABS(FXX*VGSF(I))
   40 CONTINUE
C OMIT JAMES AND KAHN ESTIMATE
C      ELSE
C JAMES AND KAHN (1971) ESTIMATE.
C NOTE FACTOR OF OMEGA**4, WHICH IS PART OF THE MERIDIONAL
C CIRCULATION VELOCITY ESTIMATE.
C         DO 41 I = IMIN,IMAX
C            IF(LCZ(I).AND.LCZ(I-1))GOTO 41
C MHP 8/93 STABILITY CONDITION ADDED, NEGLECTING THE EFFECTS OF
C MU GRADIENTS.
C            QWRMX = 2.0D0*SQRT(VISCMI(I)/THDIFMI(I))*QWRMAX(I)
C            IF(ABS(QWLNR(I)).LT.QWRMX)THEN
C               VGSF(I) = 0.0D0
C               GOTO 41
C            ELSE
C               FXX = SQRT((ABS(QWLNR(I))-QWRMX)/QWRMX)
C            ENDIF
C            DR = HRU(I)-HRU(I-1)
C            RMID = 0.5D0*(HRU(I)+HRU(I-1))
C            DLNJMDR = ABS(2.0D0/RMID+(LOG(OMEGA(I))-
C     *                LOG(OMEGA(I-1)))/DR)
C            IF(IGSF.EQ.3)THEN
C               DWDR = abs(OMEGA(I)-OMEGA(I-1))/DR
C               VGSF(I) = 2.0D0*FGSFJ(I)*DWDR**2
C               VGSF(I) = ABS(VGSF(I))
C            ELSE IF(IES.EQ.2)THEN
C               VGSF(I) = 2.0D0*VES(I)*FACT3(I)*DLNJMDR**2
C            ELSE
C               VGSF(I) = 2.0D0*FGSFJ(I)*(DLNJMDR*WM(I))**2
C               VGSF(I) = ABS(FXX*VGSF(I))
C            ENDIF
C   41    CONTINUE
C      ENDIF
C  DIFFUSIVE AND DYNAMICAL SHEAR INSTABILITIES - REF. ENDAL&SOFIA PAPER II.
      DO 60 I = IMIN,IMAX
C  CHECK FOR OPERATION OF DYNAMICAL SHEAR.
C  IF DYNAMICAL SHEAR IS OPERATING,SET SECULAR SHEAR VELOCITY TO MAXIMUM
C  VALUE AND COMPUTE (LARGE) DYNAMICAL SHEAR VELOCITY.
         IF(ABS(QWLNR(I)).GT.QWRMAX(I))THEN
            QWR = ABS(QWLNR(I))
            VSS(I)=8.0D0/4.5D1*THDIFMI(I)*(QWR/QWRMAX(I))**2/RM(I)
C  CORRECT GSF VELOCITY AS WELL.
            DR = HRU(I)-HRU(I-1)
            RMID = 0.5D0*(HRU(I)+HRU(I-1))
            IF(OMEGA(I).LT.OMEGA(I-1))THEN
               WMID = OMEGA(I) + QWRMAX(I)*CLN*(HR(I)-LOG10(RMID))
            ELSE
               WMID = OMEGA(I) - QWRMAX(I)*CLN*(HR(I)-LOG10(RMID))
            ENDIF
C 10/30/26 MHP via Claude
C code changed to take WMIN from the trigger's own centred gradient.
C QWLNR is proportional to OMEGA(I)-OMEGA(I-1), so the OMEGA(I-1) at
C which it equals QWRMAX lies this fraction of the way to OMEGA(I-1).
C The fraction is below 1 whenever the trigger fires, so WMIN lies
C between the two and is positive.  The plain difference quotient used
C before could put WMIN beyond OMEGA(I-1), or at or below zero.
            WMIN = OMEGA(I) + (OMEGA(I-1)-OMEGA(I))*QWRMAX(I)/QWR
            DLNWDR0 = abs(LOG(OMEGA(I))-LOG(OMEGA(I-1)))/DR
            DLNJMDR0 = ABS(2.0D0/RMID+(LOG(OMEGA(I))-
     *                   LOG(OMEGA(I-1)))/DR)
            DLNJMDR = abs(2.0D0/RMID+(LOG(OMEGA(I))-log(wmin))/DR)
            DLNWDR = abs(LOG(OMEGA(I))-LOG(WMIN))/DR
C MHP 05/02 ADDED FIRST BRANCH FOR IGSF=0 - SOMEHOW
C MISSED IN CODE CHANGES EARLIER!
c kippenhahn (1980) estimate
C OMIT BRANCH FOR JAMES AND KAHN.
C            IF(IGSF.EQ.2 .OR. IGSF.EQ.1 .OR. IGSF.EQ.0)THEN
C 10/30/26 MHP via Claude
C code changed to choose the branch from the actual profile, which the
C normalization FX2 below also uses, not from the limited one.
            IF(OMEGA(I)*HRU(I)**2.LT.OMEGA(I-1)*HRU(I-1)**2)THEN
               FX = MAX(2.0D0*DLNJMDR,0.25D0*DLNWDR)
               FX2 = MAX(2.0D0*DLNJMDR0,0.25D0*DLNWDR0)
               VGSF(I) = VGSF(I)*FX/FX2
            ELSE
               VGSF(I)=VGSF(I)*DLNWDR/DLNWDR0
            ENDIF
C            ELSE IF(IGSF.EQ.3)THEN
C               DWDR = abs(OMEGA(I)-WMIN)/DR
C               DWDR0 = ABS(OMEGA(I)-OMEGA(I-1))/DR
C               VGSF(I) = VGSF(I)*(DWDR/DWDR0)**2
C            ELSE IF(IES.EQ.2)THEN
C               VGSF(I) = VGSF(I)*(DLNJMDR/DLNJMDR0)**2
C            ELSE
C               WMID0 = 0.5D0*(OMEGA(I)+OMEGA(I-1))
C               VGSF(I) = VGSF(I)*(DLNJMDR*WMID/DLNJMDR0/WMID0)**2
C            ENDIF
            WRITE(6,9911)I,OMEGA(I),OMEGA(I-1),WMIN
 9911       FORMAT(1X,'DYNAMICAL SHEAR-SHELL',I5,1P,' WTOP',E11.3,
     *             ' WBOT',E11.3,' LIMIT',E11.3)
            GOTO 60
C *** END OF CHANGED SECTION
         ENDIF
C   FIND MAXIMUM GRADIENT IN OMEGA ALLOWED BY SECULAR SHEAR.
C   THE RUN OF QWRMAX INPUT IS THAT ALLOWED BY THE DYNAMICAL SHEAR;
C   THE SECULAR SHEAR RICHARDSON # IS RELATED BY
C   RICHNO(SECULAR) = PRANDTL# * CRITICAL REYNOLDS#/8 * RICHNO(DYNAMICAL)
C   PRANDTL # = KINEMATIC VISCOSITY/THERMOMETRIC DIFFUSIVITY.
C MHP 3/92 SQUARE ROOT OF PR# NEEDED, NOT PR # - ERROR CORRECTED!
C THE VELOCITY ESTIMATE HERE IS FROM ZAHN 1991.
         QWRMX = SQRT(VISCMI(I)/THDIFMI(I)*1.25D-1*RCRIT)*QWRMAX(I)
         IF(ABS(QWLNR(I)).GT.QWRMX) THEN
C  UNSTABLE; CHECK FOR MU GRADIENTS.
            IF(ABS((AMUM(I)-AMUM(I-1))/AMUMI(I)).LT.1.0D-10) THEN
               QWRMX2 = 0.0D0
               QWR = ABS(QWLNR(I)) - QWRMX
               VSS(I)=8.0D0/4.5D1*THDIFMI(I)*(QWR/QWRMAX(I))**2/RM(I)
            ELSE
C  CHECK FOR EFFECTS OF MU GRADIENT.
C  RICHNO = RHO/P*(-d lnT/d lnMU)*(del MU)/(del P)*(G/QWLNR)**2
C  WHERE -d lnT/d lnMU = (CON-1)/(1+3CON),CON=(a/3)T**4/P
C  GIVEN (1 - CON)P = CGAS*RHO*T/MU
C      FACT = (RHOM/PM)*QTMU*DMU/AMUMI/DP*HGM**2
               QWRMX2 = 2.0D0*SQRT(MAX(1.0D-20,FACT5(I)*
     *                  ABS((AMUM(I)-AMUM(I-1))/AMUMI(I))))
               IF(ABS(QWLNR(I)).GT.QWRMX2) THEN
C  INTERFACE UNSTABLE WITH RESPECT TO BOTH CONDITIONS; CHOOSE THE
C  MAXIMUM GRADIENT IMPLIED BY THE SECOND CONDITION IF IT'S LARGER
C  THAN THE FIRST(I.E. IF A MU GRADIENT IS SLOWING J TRANSPORT).
                  QWRMX = MAX(QWRMX2,QWRMX)
                  QWR = ABS(QWLNR(I)) - QWRMX
            VSS(I)=8.0D0/4.5D1*THDIFMI(I)*(QWR/QWRMAX(I))**2/RM(I)
               ENDIF
            ENDIF
         ENDIF
   60 CONTINUE
C MHP 4/26 RESTORED PRIOR KT OPTION, DEFAULT USES ZAHN & MAEDER
C  NOW DETERMINE WHETHER OR NOT MU GRADIENTS ARE STEEP ENOUGH TO
C  INHIBIT TRANSPORT.  MULTIPLY THE RESULTING VELOCITY ESTIMATES
C  BY THE USER DEFINED PARAMETERS FES AND FGSF.
C  IMU=3 KIPPENHAHN AND MOLLENHOF(1974)METHOD;IMU=2 LOCAL DAMPING
C  FACTOR METHOD.
C AGAIN, OMIT OBSOLETE MU GRADIENT TREATMENTS.
      IF(IMU.EQ.3)THEN
         IF(IT.GT.1)THEN
            DO I = 1,M
               VMU(I) = 0.5D0*(VMU(I)+VMUP(I))
            END DO
         ENDIF
         DO I = IMIN,IMAX
            FM = 1.0D0+VMU2(I)
            RMID = 0.5D0*(HRU(I)+HRU(I-1))
            FCC = SQRT(FC*FESC)
            VEST=MAX(0.0D0,FES*VES(I)-SQRT(FES*VES(I)*RMID)
     *               *FCC*VMU(I))
            IF(VEST.LE.0.0D0)THEN
               VES(I) = ABS(FES*VES(I)/FM)
            ELSE
               VES(I) = VEST
            ENDIF
            FCC = SQRT(FC*FGSFC)
            IF(VGSF(I).GT.0.0D0)THEN
               VGSFT=MAX(0.0D0,FGSF*VGSF(I)-SQRT(FGSF*VGSF(I)*RMID)
     *               *FCC*VMU(I))
            ELSE
               VGSFT = 0.0D0
            ENDIF
            IF(VGSFT.LE.0.0D0)THEN
               VGSF(I) = ABS(FES*VGSF(I)/FM)
            ELSE
               VGSF(I) = VGSFT
            ENDIF
            VSS(I)=MAX(0.0D0,FSS*VSS(I))
         END DO
C      ELSE
C            IF(IMU.NE.2)THEN
C               FM = 1.0D0+VMU(I)
C            ELSE
C               FM = 1.0D0
C            ENDIF
C            VES(I)=ABS(FES*VES(I)/FM)
C MHP 05/02 ONLY DO THIS IF MU GRADIENTS NOT
C ALREADY ACCOUNTED FOR
C            VGSF(I)=ABS(FGSF*VGSF(I)/FM)
C            IF(IGSF.NE.0)THEN
C               VGSF(I)=ABS(FGSF*VGSF(I)/FM)
C            ELSE
C               VGSF(I) = FGSF*VGSF(I)
C            ENDIF
C ALREADY INCLUDED - ONLY USE SCALE FACTOR
C            VSS(I)=ABS(FSS*VSS(I)/FM)
C            VSS(I)= FSS*VSS(I)
C         END DO
C MHP 8/03 MULTIPLY VELOCITY ESTIMATES BY USER PARAMETER
C SCALE FACTORS
C MHP 4/26 SCALE FACTORS ALREADY INCLUDED FOR IMU=3 CASE, SO ONLY DO THIS IF NOT DONE BEFORE
      ELSE
         DO I = IMIN,IMAX
            VES(I)=ABS(FES*VES(I))
            VGSF(I) = FGSF*VGSF(I)
            VSS(I)= FSS*VSS(I)
         END DO
      ENDIF
C MHP 11/94
C REPEAT FOR DIF+AD
      IF(LDIFAD)THEN
         DO I = IMIN,IMAX
               VESD(I)=ABS(FES*VESD(I))
               VESA(I)=FES*VESA(I)
         END DO
      ENDIF
C               IF(IMU.NE.2)THEN
C                  FM = 1.0D0+VMU(I)
C               ELSE
C                  FM = 1.0D0
C               ENDIF
C               FM = 1.0D0+VMU(I)
C               VESD(I)=ABS(FES*VESD(I)/FM)
C               VESA(I)=FES*VESA(I)/FM
C            END DO
C         ENDIF
C      ENDIF
      IF(LDIFAD)THEN
C MHP 05/02
C CHANGED TO REFLECT THE DIFFERENT TREATMENT OF THE GSF INSTABILITY.
C THE ENDAL AND SOFIA VARIANT HAD V=THDIF*DLNWDR*W**2/R WHICH WAS
C THEN ADDED TO A DIFFUSION EQUATION D/DR(CON*V*R*DW/DR).
C IN THE ZAHN FORMULISM, WE ARE SOLVING AN EQUATION OF THE FORM
C D/DR(CON*V*W).  BECAUSE THE VELOCITY ESTIMATE ITSELF INCLUDES
C DW/DR THIS IS IN EFFECT A DIFFUSION TERM.  SO...WE NEED TO
C MULTIPLY THE ORIGINAL VELOCITY BY W AND DIVIDE BY DW/DR TO CAST
C IT AS AN ENTRY IN THE DIFFUSION EQUATION.
         DO I = IMIN,IMAX
            VESD(I) = VESD(I)+RM(I)*(ABS(VGSF(I))+ABS(VSS(I)))
            DSS(I) = RM(I)*ABS(VSS(I))
            DGSF(I) = RM(I)*ABS(VGSF(I))
C            IF(VGSF(I).GT.0.0D0)THEN
C D LN W/DR
C               DR = HRU(I) - HRU(I-1)
C               QLNWR = ABS(LOG(OMEGA(I))-LOG(OMEGA(I-1))/DR)
C CEILING SET BY DYNAMICAL SHEAR
C               QLNWRMAX = ABS(QWRMAX(I)/(WM(I)*RM(I)))
C TAKE THE SMALLER OF THE TWO
C               QLNWR = MIN(QLNWR,QLNWRMAX)
C               IF(QLNWR.GT.1.0D-32)VESD(I) = VESD(I)+ABS(VGSF(I)/QLNWR)
C            ENDIF
C            IF(VSS(I).GT.0.0D0)THEN
C               VESD(I) = VESD(I)+ABS(VSS(I)*RM(I))
C            ENDIF
         END DO
      ENDIF
C  AVERAGE PREVIOUS AND NEW VELOCITY ESTIMATES AFTER THE FIRST ITERATION.
      IF(IT.GT.1) THEN
         DO 70 I = IMIN,IMAX
            VGSF(I) = 0.5D0*(VGSF(I) + VGSF0(I))
            VES(I) = 0.5D0*(VES(I) + VES0(I))
            VSS(I) = 0.5D0*(VSS(I) + VSS0(I))
   70    CONTINUE
C MHP 11/94
         IF(LDIFAD)THEN
            DO I = IMIN,IMAX
               VESA(I) = 0.5D0*(VESA(I) + VESA0(I))
               VESD(I) = 0.5D0*(VESD(I) + VESD0(I))
            END DO
         ENDIF
      ENDIF
      DO 80 I =IMIN,IMAX
         HV(I) = VGSF(I) + VES(I) + VSS(I)
         IF(HV(I).LT.1.0D-20)HV(I)=0.0D0
         IF(HV(I).GT.0.0D0)LDO=.TRUE.
   80 CONTINUE
C 9/93 MIXING WITHOUT TRANSPORT ADDED.
C ZERO OUT COEFFICIENTS IN CORE TO AVOID NUMERICAL PROBLEMS IN
C THE H-BURNING SHELL.
      IF(LNOJ) THEN
         DO I = IMIN,IMAX
            DELL = ALM(I)/CLTOT
            IF(DELL.LT.9.9D-1)THEN
               HV(I) = 0.0D0
               VGSF(I) = 0.0D0
               VES(I) = 0.0D0
               VSS(I) = 0.0D0
C MHP 11/94
               VESA(I) = 0.0D0
               VESD(I) = 0.0D0
            ELSE
               GOTO 81
            ENDIF
         END DO
 81      CONTINUE
      ENDIF

      RETURN
      END
