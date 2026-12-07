C MHP 10/01
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C MASS LOSS DRIVER ROUTINE
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

C This is experimental code and valid for Allard atmospheres only.
C   llp  06/15/2009

      SUBROUTINE MASSLOSS(BL,DAGE,DELTS,HCOMP,HD,HJM,HP,HR,HS,
     *                    HS1,HS2,HSTOT,HT,JENV,LNEW,M,OMEGA,SMASS,
     *                    TEFFL,SENVOLD,LNEWFIT)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OVRTRN/ into OVRTRN_MOD.
      USE OVRTRN_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/MASSCHG2/ into MASSCHG2_MOD.
      USE MASSCHG2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DEUTER/ into DEUTER_MOD.
      USE DEUTER_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ATMPRT/ into ATMPRT_MOD.
      USE ATMPRT_MOD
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
      REAL*8 AGETOT,AMU,BETA,BETA14,BETAI,BL,D,DAGE,DELA,DELACC,DELTS,
     *       DL,DMDT,DMDT2,EACC,EACC0,EMU,ETA,ETH,ETHACC,ETHACCBAR,
     *       ETHAV,FACC,FXION,GL,GSURF,HCOMP,HD,HJM,HP,HR,HS,HS1,HS2,
     *       HSTOT,HT,OMEGA,P,PL,QAP,QAT,QCP,QCPP,QCPT,QDP,QDT,QDTP,
     *       QDTT,R,RL,RMU,RTOT,SACC2,SENVOLD,SLOCAL,SMASS,STOT,SUMDM,
     *       SUMETH,T,TEFFL,TL,X,Z
      INTEGER J,JENV,KSAHA,M
      LOGICAL*4 LALFAIL,LATMO,LDERIV,LDOMDOT,LNEW,LNEWFIT,LPRT
      DIMENSION HCOMP(15,JSON),HD(JSON),HP(JSON),HS(JSON),
     *          HS1(JSON),HS2(JSON),HT(JSON),HJM(JSON),
     *          OMEGA(JSON),HR(JSON),FXION(3)
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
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
C 10/11/26 MHP via Claude
C code changed to fix the member ORDER of COMMON/MASSCHG2/: this file
C had DLOGT,DLOGP while mdot.f (which writes them) and coefft.f (which
C reads them) both declare DLOGP,DLOGT -- i.e. the two were
C transposed here, so DLOGT in this file aliased mdot.f's DLOGP and
C vice versa. Harmless so far only because this file uses neither
C (nor SMASS0); it uses only SACC and SCEN, which are at the same
C positions in both orderings, so this correction is behavior-neutral.
C 10/13/26 MHP via Claude: removed the unused COMMON/SCRTCH/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C G Somers 3/17, ADDING NEW TAUCZ COMMON BLOCK
C MHP 5/02 EFFICIENCY FACTOR FOR THE THERMAL ENERGY CONTENT
C OF ACCRETED MATTER.
      DATA FACC/1.0D0/
      SAVE
C INITIALIZE MASS LOSS AT DEFAULT RATE
      DMDT = DMDT0
      IF(LMDOT)THEN
         LDOMDOT = .TRUE.
      ELSE
         LDOMDOT = .FALSE.
         LNEWFIT = .FALSE.
         GOTO 9999
      ENDIF
C      IF(.NOT.LDOMDOT)RETURN
C TEFFL IS THE BASE 10 LOG OF THE EFFECTIVE TEMPERATURE
C COMPUTE GLOBAL QUANTITIES (RADIUS,MASS,AGE) IN CGS UNITS.
C RADIUS
      RL = 0.5d0*(BL + CLSUNL - C4PIL - CSIGL - 4.0D0*TEFFL)
      RTOT = 10.0D0**RL
C MASS
      STOT = SMASS*CMSUN
C AGE
      AGETOT = DAGE*1.0D9*CSECYR
C USE A REIMERS FORMULA TO COMPUTE MDOT IF DESIRED; OVERWRITES
C CONSTANT MDOT.  IN THIS EXPRESSION MDOT=K*L/G/R.
      IF(LDOMDOT .AND.LREIMER)THEN
C 11/09/26 KC via Claude
C code changed to evaluate the Reimers rate with L, R and M in solar
C units, for which CREIM is defined, so that DMDT is in MSUN/YR.
C        GSURF = 10.0D0**(CGL)*STOT/RTOT**2
C        DMDT = CREIM*10.0D0**(BL + CLSUNL)/GSURF/RTOT
         DMDT = CREIM*10.0D0**BL*(RTOT/CRSUN)/SMASS
      ENDIF
C 02/12 MHP TAUCZ NOW COMPUTED PRIOR TO CALL IN MIXCZ
C CONVECTIVE OVERTURN TIMESCALE
      IF(JENV.LT.M)THEN
C         TAUCZ = 0.0D0
C         DO I = JENV+1,M
C            V = 0.5D0*(SVEL(I-1)+SVEL(I))
C            DR = 10.0D0**(HR(I))-10.0D0**(HR(I-1))
C            IF(V.GT.0.0D0)THEN
C               TAUCZ = TAUCZ + DR/V
C            ENDIF
C         END DO
C 10/29/26 MHP via Claude: label this diagnostic, which was unlabelled.
         WRITE(*,'(A,1P2E12.4)')' MASSLOSS: TAUCZ (YR), R/RSUN ',
     *      TAUCZ/CSECYR,RTOT/CRSUN
         JCZ = JENV
      ELSE
         TAUCZ = 0.0D0
         JCZ = M
      ENDIF
C MHP 8/10
C THE RUNNING TOTAL OF THE MASS OF THE
C CONVECTIVE ENVELOPE, NEEDED ELSEWHERE AS WELL
      SUMDM = 0.0D0
      DO J = JENV, M
         SUMDM = SUMDM + HS2(J)
      END DO
C COMPUTE THE MEAN MOLECULAR WEIGHT FOR THE CZ
      IF(DMDT.GT.0.0D0)THEN
         LNEWFIT = .TRUE.
         T = 10.0D0**HT(JENV)
         P = 10.0D0**HP(JENV)
         D = 10.0D0**HD(JENV)
         BETA = 1.0D0- (CA3*T**4/P)
         RMU = P*BETA/(D*T)
C FROM THE VIRIAL THEOREM, A MAXIMUM OF
C 1/2 OF THE GRAVITATIONAL POTENTIAL ENERGY OF
C ACCRETED MATTER WILL BE CONVERTED INTO KINETIC
C ENERGY.  THE PARAMETER FACC IS USED TO INFER
C THE KINETIC ENERGY PER GRAM WHICH IS COMPARED
C WITH THE MEAN THERMAL ENERGY CONTENT OF THE
C CONVECTION ZONE.
         EACC = FACC*STOT*(10.0D0**CGL)/RTOT
         EACC0 = EACC
C DETERMINE THE MASS-WEIGHTED THERMAL ENERGY (PER GM)
C IN EACH SHELL OF THE CONVECTIVE ENV.
         SUMETH = 0.0D0
C         SUMDM = 0.0D0
         ETHACCBAR = 0.0D0
         SCEN = 0.0D0
         DO J = JENV, M
            T = 10.0D0**HT(J)
            P = 10.0D0**HP(J)
            D = 10.0D0**HD(J)
            R = 10.0D0**HR(J)
            DELACC = 0.5D0*EACC*(RTOT/R - 1.0D0)
            ETHACC = EACC + DELACC
            ETHACCBAR = ETHACCBAR+HS2(J)*ETHACC
            BETA = 1.0D0- (CA3*T**4/P)
            RMU = P*BETA/(D*T)
            SLOCAL = RMU*(1.5D0*LOG(T)-LOG(D))
            SCEN = SCEN+SLOCAL*HS2(J)
C THE THERMAL ENERGY PER GM IN THE JTH SHELL IS
            ETH = P*BETA/D
C THE RUNNING TOTAL OF THERMAL ENERGY THROUGHOUT THE
C CONVECTIVE ENVELOPE IS
            SUMETH = SUMETH + ETH*HS2(J)
C THE RUNNING TOTAL OF THE MASS OF THE
C CONVECTIVE ENVELOPE IS
C            SUMDM = SUMDM + HS2(J)
         END DO
C THE AVERAGE THERMAL ENERGY OF THE UNPERTURBED CE (W/O ACCN) IS
         ETHAV = SUMETH/SUMDM
         EACC = ETHACCBAR/SUMDM
         SCEN = SCEN/SUMDM
         LPRT = .FALSE.
         GL = CGL + HSTOT - 2.0D0*RL
C This is experimental code and valid for Allard atmospheres only.
C   llp  06/15/2009
         CALL ALSURFP(TEFFL,GL,LPRT,LAlFail)
         X = HCOMP(1,M)
         Z = HCOMP(3,M)
         LDERIV = .FALSE.
         KSAHA = 1
         LATMO = .TRUE.
C 10/29/26 MHP via Claude
C Use the Allard surface point only if the lookup succeeded; AT and AP
C otherwise still hold the previous lookup's values.
         IF(.NOT.LAlFail)THEN
            T = 10.0D0**AT
            P = 10.0D0**AP
            TL = AT
            PL = AP
            CALL EQSTAT(TL,T,PL,P,DL,D,X,Z,BETA,BETAI,BETA14,FXION,RMU,
     *           AMU,EMU,ETA,QDT,QDP,QCP,DELA,QDTT,QDTP,QAT,QAP,QCPT,
     *           QCPP,LDERIV,LATMO,KSAHA)
            BETA = 1.0D0- (CA3*T**4/P)
            RMU = P*BETA/(D*T)
            SACC = RMU*(1.5D0*LOG(T)-LOG(D))
         ELSE
            WRITE(*,*)'MASSLOSS: Allard surface lookup failed; ',
     *         'accreted-matter entropy not computed'
         ENDIF
C         WRITE(*,911)TL,PL,SACC,SCEN
C  911     FORMAT(' TSUR,PSUR ',2F8.5,' SACC ',1PE12.3,' SCORE ',E12.3)
C ALTERNATE EXPRESSION FOR SURFACE PRESSURE AND LUMINOSITY, FROM STAHLER 1988
         IF(FACC.GT.0.0D0)THEN
            DMDT2 = DMDT*CMSUN/CSECYR
            P = DMDT2/C4PI*SQRT(2.0D0*FACC*10.0D0**GL/RTOT**3)
            T = (DMDT2*EACC0*0.75D0/C4PI/RTOT**2/CSIG)**0.25D0
            PL = LOG10(P)
            TL = LOG10(T)
            CALL EQSTAT(TL,T,PL,P,DL,D,X,Z,BETA,BETAI,BETA14,FXION,RMU,
     *        AMU,EMU,ETA,QDT,QDP,QCP,DELA,QDTT,QDTP,QAT,QAP,QCPT,
     *        QCPP,LDERIV,LATMO,KSAHA)
            BETA = 1.0D0- (CA3*T**4/P)
            RMU = P*BETA/(D*T)
            SACC2 = RMU*(1.5D0*LOG(T)-LOG(D))
C            WRITE(*,911)TL,PL,SACC2,SCEN
C            SACC = MAX(SACC,SACC2)
            SCEN = 0.0D0
C            SCEN = SACC2 - SACC
         ELSE
            SCEN = 0.0D0
         ENDIF
      ENDIF
C CALL MASS LOSS OR ACCRETION ROUTINE
C 10/13/26 MHP via Claude
C BUG FIX: this call passed BL as a 24th actual argument to MDOT, which
C declares only 23 dummies -- BL landed in DELTS, DELTS in HCOMP and so
C on, every argument shifted by one, with SENVOLD having no dummy at all.
C MDOT's body never references BL, so it was pruned from the dummy list
C (as other routines were in the KC 2025-05-31 pass) without this call
C site being updated.  Dropping BL realigns all 23.  F77 does no
C cross-file interface checking, so nothing flagged it; it has never
C misfired only because every namelist sets LMDOT = .FALSE., which makes
C MASSLOSS return before reaching this line.
      IF(LDOMDOT)CALL MDOT(DELTS,HCOMP,HD,HJM,HP,HR,HS,HS1,HS2,
     *          HSTOT,HT,JENV,LNEW,M,OMEGA,RMU,RTOT,SMASS,DMDT,
     *          EACC,ETHAV,SUMDM,SENVOLD)
 9999 CONTINUE
      RETURN
      END
