      SUBROUTINE STITCH(HCOMP,HR,HP,HD,HS,HT,HL,HS1,
     * OMEGA,ETA2,HI,R0,HJM,FP,FT,TEFFL,HSTOT,BL,M,LC,MODEL,CMIXL)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/TEMP2/ into TEMP2_MOD.
      USE TEMP2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/SOUND/ into SOUND_MOD.
      USE SOUND_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/SCRTCH/ into SCRTCH_MOD.
      USE SCRTCH_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ROTEN/ into ROTEN_MOD.
      USE ROTEN_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/PULSE1/ into PULSE1_MOD.
      USE PULSE1_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ENVSTRUCT/ into ENVSTRUCT_MOD.
      USE ENVSTRUCT_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ATMSTRUCT/ into ATMSTRUCT_MOD.
      USE ATMSTRUCT_MOD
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
      REAL*8 A,ABEG0,AMAX0,AMIN0,ATEFFL,B,BL,CG,CMIXL,DUMA,EBEG0,EMAX0,
     *       EMIN0,ETA2,FM,FP,FPL,FT,FTL,GL,HCOMP,HD,HI,HJM,HL,HP,HR,HS,
     *       HS1,HSTOT,HT,OMEGA,PLIM,R0,RAD,RBASE,RL,RPOLEQ,SG,TEFFL,VTOT,
     *       X,Z
      INTEGER I,IDUM,IXX,J,K,KATM,KENV,KSAHA,M,MODEL
      LOGICAL*4 LC,LPRT,LPULPT,LSBC0

      REAL*8 DUM1(4),DUM2(3),DUM3(3),DUM4(3)
      REAL*8 ENVS1(JSON)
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
C 9/25/26 MHP via Claude
C code changed to consolidate all I/O logical unit numbers, previously
C scattered across COMMON/LUOUT/, COMMON/LUNUM/, COMMON/ALEX06/,
C COMMON/ACDPTH/, COMMON/NEWOPAC/, COMMON/LOPAL95/, COMMON/ATMOS2/,
C COMMON/ALATM03/, COMMON/OPALEOS/, and COMMON/SCV2/, into a single
C COMMON/IOUNITS/
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
      DIMENSION HS(JSON),HL(JSON),HR(JSON),HP(JSON),HT(JSON),HD(JSON),
     * LC(JSON),HCOMP(15,JSON),OMEGA(JSON),HS1(JSON),
     * ETA2(JSON),HI(JSON),HJM(JSON),R0(JSON),FP(JSON),
     * FT(JSON)

C G Somers 10/14, Add spot common block
C G Somers END
C G Somers 3/17, ADDING NEW TAUCZ COMMON BLOCK
C 10/13/26 MHP via Claude: removed the unused COMMON/OVRTRN/ declaration
C (no member referenced here; residue of the obsolete-option removals).
      SAVE
C
C
C STITCH: and alternate file format for .store that provides profiles for each
C desired model. Stitches the envelope and atmosphere solutions onto the interior
C when LSTENV and LSTATM are true. Will not provide atmosphere information when
C atmosphere tables are used.
C
C The output columns in the new .store format are:
C 1 MODEL, 2 SHELL, 3 log(mass[g]), 4 log(r[cm]), 5 L/Lsun, 6 log(P[cgs]), 7 log(T[K])',
C 8 log(DENSITY[cgs]),9 OMEGA(rad/s),10 CONVECTIVE?, 11 INTERIOR_POINT?, 12 ENVLELOPE_PT?
C 13 ATMOSPHERE_POINT?, 14 H1(mass frac), 15 He4(mass frac),16 METALS(mass frac),
C 17 He3(mass frac), 18 C12(mass frac), 19 C13(mass frac), 20 N14(mass frac),
C 21 N15(mass frac), 22 O16(mass frac), 23 O17(mass frac), 24 O18(mass frac),
C 25 H2(mass frac), 26 Li6(mass frac),27 Li7(mass frac),28 Be9(mass frac),29 OPACITY[cgs]
C 30 GRAVITY(cgs), 31 DELR(Rad. temp. grad), 32 DEL(actual temp grad),
C 33 DELA(adiabatic temp grad), 34 CONVECTIVE _VELOCITY[cm/s],35 GAM1(adiabatic exponent),
C 36 HII, 37 HEII, 38 HEIII, 39 BETA, 40 ETA, 41 PPI, 42 PPII, 43 PPIII, 44, CNO, 45 3HE
C 46 E_NUC,47 E_NEU,48 E_GRAV,49 Cp,50 dlnrho/dlnT,51 A, 52 RP/RE, 53 FP, 54 FT, 55 J/M,
C 56 MOMENT, 57 DEL_KE, 58 V_ES, 59 V_GSF, 60 V_SS, 61 VTOT   '
C
C ****************************  WRITE OUT INTERIOR INFORMATION   **********************

      CG=DEXP(CLN*CGL)
      DO I = 1,M
            SG = DEXP(CLN*(CGL - 2.0D0*HR(I)))*HS1(I)
C write out the basic info
            WRITE(ISTOR,62,ADVANCE='no') MODEL,I,HS(I),HR(I),HL(I),HP(I),
     *         HT(I),HD(I),OMEGA(I),LC(I),.TRUE.,.FALSE.,.FALSE.,(HCOMP(J,I),J=1,15)
C write out additional physics if desired
C 11/09/26 KC via Claude
C code changed to write the interior's BETA, SBETA, in place of the
C envelope's EBETAS.
            WRITE(ISTOR,63,ADVANCE='no') SO(I),SG,SDEL(1,I),SDEL(2,I),
     *           SDEL(3,I),SVEL(I),GAM1(I),SFXION(1,I),SFXION(2,I),SFXION(3,I),
C    *           EBETAS(I),SETA(I),(SEG(K,I),K=1,5),SESUM(I),SEG(6,I),SEG(7,I),
     *           SBETA(I),SETA(I),(SEG(K,I),K=1,5),SESUM(I),SEG(6,I),SEG(7,I),
     *           SCP(I),PQDT(I)
C write out additional rotation info if rotation is on
            IF(LROT)THEN
              FM = DEXP(CLN*HS(I))
              DUMA = CC13*OMEGA(I)**2/(CG*FM)*5.D0/(2.D0+ETA2(I))
              A = DUMA * R0(I)**3
              RPOLEQ = (1.0D0 - A)/(1.0D0 + 0.5D0*A)
              VTOT = VES(I)+VGSF(I)+VSS(I)
              WRITE(ISTOR,64) A,RPOLEQ,FP(I),FT(I),HJM(I),HI(I),DEROT(I),
     *            VES(I),VGSF(I),VSS(I),VTOT
            ELSE
               WRITE(ISTOR,64) 0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0
            ENDIF
         ENDDO


C **************************   WRITE OUT ENVELOPE INFORMATION   **********************

      IF(LSTENV)THEN ! only provide an envelope if asked to do so
C Begin by "dropping a sinkline" with the envelope integrator
      ABEG0 = ATMBEG
      AMIN0 = ATMMIN
      AMAX0 = ATMMAX
      EBEG0 = ENVBEG
      EMIN0 = ENVMIN
      EMAX0 = ENVMAX
      ATMBEG = ATMSTP
      ATMMIN = ATMSTP
      ATMMAX = ATMSTP
      ENVBEG = ENVSTP
      ENVMIN = ENVSTP
      ENVMAX = ENVSTP
      IDUM = 0
      B = DEXP(CLN*BL)
      FPL = FP(M)
      FTL = FT(M)
      KATM = 0
      KENV = 0
      KSAHA = 0
      IXX=0
      LPRT=.TRUE.
      LSBC0 = .FALSE.
      X = HCOMP(1,M)
      Z = HCOMP(3,M)
      RL = 0.5D0*(BL + CLSUNL - 4.0D0*TEFFL - C4PIL - CSIGL)
      GL = CGL + HSTOT - RL - RL
      PLIM = HP(M)
C G Somers 10/14, FOR SPOTTED RUNS, FIND THE
C PRESSURE AT THE AMBIENT TEMPERATURE ATEFFL
      IF(LC(M).AND.SPOTF.NE.0.0.AND.SPOTX.NE.1.0)THEN
          ATEFFL = TEFFL - 0.25*LOG10(SPOTF*SPOTX**4.0+1.0-SPOTF)
      ELSE
          ATEFFL = TEFFL
      ENDIF
      CALL ENVINT(B,FPL,FTL,GL,HSTOT,IXX,LPRT,LSBC0,
     *   PLIM,RL,ATEFFL,X,Z,DUM1,IDUM,KATM,KENV,KSAHA,
     *   DUM2,DUM3,DUM4,LPULPT,CMIXL)
C 11/09/26 KC via Claude
C code changed to restore the integration steps saved above, as
C WRTMOD does.
      ATMBEG = ABEG0
      ATMMIN = AMIN0
      ATMMAX = AMAX0
      ENVBEG = EBEG0
      ENVMIN = EMIN0
      ENVMAX = EMAX0

C DEFINE SOME ARRAYS WE NEED
      DO I=1,NUMENV
          ENVS1(I) = DEXP(CLN*(ENVS(I)+HSTOT))
      ENDDO
         DO I=M+1,M+NUMENV
            SG = DEXP(CLN*(CGL - 2.0D0*ENVR(I-M)))*ENVS1(I-M)
C write out the basic info. Omega and abundances take value of last interior point.
            WRITE(ISTOR,62,ADVANCE='no') MODEL,I,ENVS(I-M)+HSTOT,ENVR(I-M),ENVL(I-M),
     *      ENVP(I-M),ENVT(I-M),ENVD(I-M),OMEGA(M),LCENV(I-M),.FALSE.,.TRUE.,.FALSE.,
     *      (HCOMP(J,M),J=1,15)
C write out additional physics
               WRITE(ISTOR,63,ADVANCE='no') ENVO(I-M),SG,EDELS(1,I-M),EDELS(2,I-M),
     *           EDELS(3,I-M),EVELS(I-M),EGAM1(I-M),EFXIONS(1,I-M),EFXIONS(2,I-M),
     *           EFXIONS(3,I-M),EBETAS(I-M),0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,
     *           EQCP(I-M),EQDT(I-M)
C             zero out rotation columns for envelope
               WRITE(ISTOR,64) 0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0
         ENDDO
       ENDIF



C *************************** WRITE OUT ATMOSPHERE INFORMATION  ************************
C Finish with the atmosphere, if the atmosphere was computed
       IF(LSTATM)THEN
C 10/30/26 MHP via Claude
C code changed to take the base radius from the outer shell when no
C envelope point is stored.  For the starting model NUMENV is 0, and
C this read ENVR(0).
            IF(NUMENV.GT.0)THEN
               RBASE = ENVR(NUMENV)
            ELSE
               RBASE = HR(M)
            ENDIF
            DO I=NUMATM,1,-1
C write out the basic info. Omega and abundances take value of last interior point.
            RAD = DLOG10(DEXP(CLN*RBASE) + ATMOR(I))
C 11/09/26 KC via Claude
C code changed to compute the gravity at each atmosphere point.
            SG = DEXP(CLN*(CGL + HSTOT - 2.0D0*RAD))
            WRITE(ISTOR,62,ADVANCE='no') MODEL,NUMATM-I+M+NUMENV,HSTOT,RAD,B,
     *      ATMOP(I),ATMOT(I),ATMOD(I),OMEGA(M),
     *      .FALSE.,.FALSE.,.FALSE.,.TRUE.,(HCOMP(J,M),J=1,15)
C write out additional physics
            WRITE(ISTOR,63,ADVANCE='no') ATMOO(I),SG,ADELS(1,I),
     *           ADELS(2,I),ADELS(3,I),0.0,AGAM1(I),
     *           AFXIONS(1,I),AFXIONS(2,I),
     *           AFXIONS(3,I),ABETAS(I),0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,
     *           ATMOCP(I),AQDT(I)
C  zero placeholders for rotation output
            WRITE(ISTOR,64) 0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0
         ENDDO
       ENDIF



C **************************    Output format codes   ******************************

 62   FORMAT(I6,1X,I6,0P2F18.14,1PE24.16,0PF18.14,1X,F18.14,1X,F18.14,1PE24.16,
     &     1X,L1,1X,L1,1X,L1,1X,L1,3(0PF12.9),12(0PE16.8),2X)

 63   FORMAT(1PE10.4,1PE11.3,E12.4,E12.4,E12.4,1PE12.4,0PF9.5,1X,F9.5,1X,F9.5,
CC     &     F9.5,F9.5,F9.5,F9.5,F9.5,F9.5,F9.5,E13.5,E13.5,E13.5)
C     &     F9.5,F9.5,E12.4,E12.4,E12.4,E12.4,E12.4,E13.5,E13.5,E13.5,E13.5)
     &  1X,F9.5,1X,F9.5,1X,F9.5,E12.4,E12.4,E12.4,E12.4,E12.4,E13.5,E13.5,E13.5,E13.5,E13.5,E13.5,E13.5,
     &  E13.5)
 64   FORMAT(E14.6,E14.6,E14.6,E14.6,E14.6,E14.6,E14.6,E11.3,E11.3,E11.3,E11.3)



      RETURN
      END










