C
C
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C MAIN
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

C*******
C initialize all variables, set up common blocks
C*******

C the array size, i.e. max # of shells is specified in the
C parameter statement.  it defines JSON.  to change the array
C size do a global change on "JSON=2000" or whatever.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/RUNLOOP/ into RUNLOOP_MOD.  A blanket
C USE imports exactly the names the COMMON declaration made global here,
C so it cannot change meaning.  See runloop_mod.f for the block history
C and for why the module declares the types the implicit rules supplied.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/IOUNITS/ into IOUNITS_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CONSTANTS/ into CONSTANTS_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/NMLPAR/ into NMLPAR_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CENT/ into CENT_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CENV/ into CENV_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/CTOL/ into CTOL_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DEUTER/ into DEUTER_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DISK/ into DISK_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ENTROP/ into ENTROP_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/FLUXES/ into FLUXES_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/LIOV/ into LIOV_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OLDMOD/ into OLDMOD_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OVRTRN/ into OVRTRN_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/PREVCZ/ into PREVCZ_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/SOUND/ into SOUND_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/LABEL/ into LABEL_MOD.
C 10/14/26 MHP via Claude
C code changed to convert COMMON/OP95INTERP/ into OP95INTERP_MOD.
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
      USE OP95INTERP_MOD
      USE LABEL_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/ACDPTH/ into ACDPTH_MOD.
      USE ACDPTH_MOD
      USE SOUND_MOD
      USE PREVCZ_MOD
      USE OVRTRN_MOD
      USE OLDMOD_MOD
      USE LIOV_MOD
      USE FLUXES_MOD
      USE ENTROP_MOD
      USE DISK_MOD
      USE DEUTER_MOD
      USE CTOL_MOD
      USE CENV_MOD
      USE CENT_MOD
      USE NMLPAR_MOD
      USE CONSTANTS_MOD
      USE IOUNITS_MOD
      USE RUNLOOP_MOD
C 10/20/26 MHP via Claude
C code changed to replace implicit typing with IMPLICIT NONE and
C explicit declarations.
      IMPLICIT NONE
      REAL*8 AGUESS,ALRI,BE7M,BE7MASSFRACTION,BL,CFENV,CMIXL,DAGE,DCEN,
     *       DDAGE,DELTS,DELTS0,DELTSH,DL,DLDA,DLDX,DP,DR,DRDA,DRDX,DS1,
     *       DS2,DS3,DT,DWMAX,E3AL,EALPCA,ECN,ENU,EPP1,EPP2,EPP3,ESTORE,
     *       ETA2,FACAGE,FLUXI0,FM,FP,FR,FT,FTRI,GL,HCOMP,HCOMPP0,HD,
     *       HF1,HF2,HG,HHA,HHB,HHC,HI,HJM,HJM0,HKEROT,HKEROTO,HL,HMAX,
     *       HP,HPP,HR,HR1,HR10,HR11,HR12,HR13,HR2,HR3,HR4,HR5,HR6,HR7,
     *       HR8,HR9,HS,HS1,HS2,HSRF,HSTOT,HT,HTT,OMEGA,PCEN,PDP,PDT,
     *       PEP,PET,POA1,POL1,POLEN,POT1,PS,QIW,R0,RHOE,RLL,RS,
     *       SENVOLD,SJTOT,SKEROT,SMASS,SOLZX,SUM1,T6,TCEN,TEFFI,TEFFL,
     *       TL,TLUMX,TRIL,TRIT,TS,V,VEL,X,XC12,XC13,XGUESS,XH2,XHE3,
     *       XMSOL,XN14,XN15,XO16,XO17,XO18,Y,YINI,Z,ZINI,ZTOX
C 11/02/26 MHP via Claude
C code changed to drop QDT and QDP, which MAIN only passed from STARIN
C to CRRECT; COEFFT sets them from EQSTAT before every use.
      INTEGER I,ICONV,II,IKUT,ISTORE,ITDONE,ITLVL,ITROT,IU,IWRITE,J,
     *       JCORE,JENV,JENV0,JENV1,JXBEG,JXEND,JXMID,K,KTTAUSV,M,MODEL,
     *       MODELN,MRZONE,MXZON0,MXZONE,NHMAX,NITER,NK,NRZONE,NSPEC,
     *       NZONE,NZONE0
      LOGICAL*4 LAGE,LARGE,LATMO,LC,LDERIV,LFINI,LIMIX,LJDOT,LMIX,
     *       LNEW,LNEWFIT,LNUTAB,LOCOND,LPASSR,LPRT0,LPTIMESV,LPUNCH,
     *       LRESET,LSAVPU,LSBC,LSHELL,LSOL,LSTAR
C 10/13/26 MHP via Claude
C code changed to replace COMMON/CALSTAR/ with explicit arguments.
C setscal.f initializes ALRI, LSTAR and LPASSR, chkscal.f reads and
C updates ALRI and sets the two flags, and main.f reads the flags; main.f
C calls both routines, so it now owns all three.  ALRI is read as well as
C written inside chkscal.f and is carried across calls there, which
C main.f's blanket SAVE preserves exactly as the block did.
C 10/13/26 MHP via Claude
C COMPMIX was COMMON/I2O/ and XMSOL was COMMON/PULSE/; main.f now owns
C both and threads them to the output routines.
      CHARACTER*4 COMPMIX
C 10/13/26 MHP via Claude
C YRECVER and GITHASH were COMMON/VERSION/; main.f now owns them and
C passes them to SETVERSION, which sets them, and to PARMIN, which
C prints the banner.
      CHARACTER*10 YRECVER
      CHARACTER*20 GITHASH
C DBGLAOL - to save space make tables single precision
C MHP 8/25 Removed unused variables and added pass-through variables
C 9/22/26 MHP via Claude
C code changed to remove the MHD equation of state
C 9/23/26 MHP via Claude
C code changed to remove the OPAL92 opacity tables
C 9/23/26 MHP via Claude
C code changed to remove the Kurucz 1990 opacity tables
C 9/23/26 MHP via Claude
C code changed to remove the LAOL89 opacity tables
C 9/24/26 MHP via Claude
C code changed to remove the Alexander 1995 opacity tables
      CHARACTER*256 FALEX06,FALLARD,FATM,FFERMI,
     * FLIV95,FPATM,FPENV,FPMOD,FPUREZ,FSCVH,
     * FSCVHE,FSCVZ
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
C DBGLAOL
C MHP 8/25 Removed character file names from common block
C 9/24/26 MHP via Claude
C code changed to merge COMMON /MISCOPAC/ and COMMON/NWLAOL/ into
C COMMON /NEWOPAC/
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
C 10/13/26 MHP via Claude: removed the unused COMMON/NEWOPAC/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 10/13/26 MHP via Claude: removed the unused COMMON/CCOUT/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 11/91 COMMON BLOCKS ADDED FOR PRESSURE SCALE HEIGHT CALC. FOR LIBURN
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
C MHP 05/02 ADDED OPTION TO ITERATE BETWEEN ROTATION AND
C STRUCTURE CALCULATIONS - SET ITDIF1 GREATER THAN 1
C 10/13/26 MHP via Claude: removed the unused COMMON/DPMIX/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 9/24/26 MHP via Claude
C code changed to make CMIXL a plain local variable set from the
C user-input CMIXLA(NK) vector and passed as an explicit argument to
C every routine that needs it, instead of broadcasting it via common
C block, to reduce implicit global state ahead of the F90 module
C conversion
C MHP 8/17 ADDED EXCEN, C_2 TO COMMON BLOCK FOR MATT ET AL. 2012 CENT. TERM
C 10/13/26 MHP via Claude: removed the unused COMMON/CWIND/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C      COMMON/CWIND/WMAX,EXMD,EXW,EXTAU,EXR,EXM,CONSTFACTOR,STRUCTFACTOR,LJDOT0
C MHP 10/24 ADDED STOP CRITERIA FOR CENTRAL H,D,AND HE4
C      COMMON/SETT/ENDAGE(50),SETDT(50),LENDAG(50),LSETDT(50)
C 7/91 ENTROPY TERM COMMON BLOCK ADDED.
C 7/91 FLAG TO TOGGLE BETWEEN NEW/OLD RATES ADDED.
C MHP 9/94
C 10/13/26 MHP via Claude
C code changed to replace COMMON/ROTPRT/ with an explicit argument: main.f
C sets LPRT0 and getw.f is its only reader.
C MHP 9/94 ADDED DISK LOCKING OPTION - FLAG, TIME OVER WHICH LOCKING
C IS ENFORCED, AND PERIOD AT WHICH LOCKING IS SET ARE OPTIONS.
C 10/13/26 MHP via Claude
C code changed to replace COMMON/PULSE/ with an explicit argument.  main.f
C snapshots XMSOL=SMASS and wrtmod.f is the only reader; it is a snapshot,
C not the running SMASS, so it cannot be replaced by the mass already in
C scope there.
C 10/13/26 MHP via Claude: removed the unused COMMON/ATMOS/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C MHP 8/25 Removed character file names from common block
C 9/25/26 MHP via Claude
C code changed to remove the LISO isochrone-output option
C DBG 1/92 let XENV0, ZENV0, and CMIXL be arrays so can change during
C a set of runs.
C MHP 8/25 Removed character file names from common block
C 10/9/26 MHP via Claude
C code changed to remove COMMON/ZRAMP/ entirely from this file: NK was
C its only member ever referenced here (as this file's own run-index
C loop variable, DO 200 NK = 1, NUMRUN below), and is now passed
C explicitly to PDIST and WRTHEAD instead of relying on them reading
C it back out of the common block. RSCLZC/RSCLZM1/RSCLZM2/IOLAOL2/
C LZRAMP (ZRAMP's other members) were never used in this file.
C DBG 4/26/94 Tired of not have access to current age of model so...
C 10/13/26 MHP via Claude
C code changed to drop COMMON/THEAGE/.  DAGE, the stellar age, is a local
C here and was already passed explicitly to every other routine using it
C (STARIN, HTIMER, WRTOUT, PUTSTORE, CHKSCAL, MASSLOSS, CALCAD and the
C model readers and writers); PDIST was the last reader taking it via
C COMMON.
      DIMENSION TLUMX(8),TRIL(3),TRIT(3),PS(3),TS(3),RS(3),CFENV(9),
     *HS(JSON),HL(JSON),HR(JSON),HP(JSON),HT(JSON),HD(JSON),LC(JSON),
     *HCOMP(15,JSON),HS1(JSON),HS2(JSON),HHC(JSON),
     *HHA(4,2,JSON),HHB(4,JSON),HPP(JSON),HTT(JSON),ESTORE(4),
     *HMAX(4),NHMAX(4),HSRF(6),FP(JSON),FT(JSON),
     *OMEGA(JSON),HI(JSON),HJM(JSON),HKEROT(JSON),R0(JSON),ETA2(JSON),
     *QIW(JSON),HG(JSON),V(12),HKEROTO(JSON)
C     MHP 10/24 FLAG FOR END OF RUN
      LOGICAL*4 LEND_KIND
C JVS 02/12
C 9/25/26 MHP via Claude
C code changed to remove dead COMMON/STCH/ (declared but never
C referenced anywhere in this file)

C DBG PULSE OUT 7/92
C variables used to contral output of pulsation models.  model
C output after has traveled pomax in HR diagram
C LPOUT and POMAX added to control common block, rest in physics
C MHP 1/93 add common blocks for automatic calibration of solar models.
C 10/13/26 MHP via Claude
C code changed to replace COMMON/CALSUN/ with explicit arguments to
C CHKCAL and SETCAL.  Only these five of the nine members are read here;
C BLP, RLP, DX and DA stay inside chkcal.f.  They are given explicit
C initial values because CALL SETCAL sits inside IF(LCALS) and so may
C never run, while the test at IF(LCALS .AND. LSNU .AND. LSOL) below can
C still evaluate LSOL -- Fortran does not promise .AND. short-circuits.
C COMMON storage supplied that zero implicitly; a local would not.
      DATA DLDX,DRDX,DLDA,DRDA,LSOL/4*0.0D0,.FALSE./
C MHP 6/13 ADD OPTION TO CALIBRATE SOLAR Z/X, SOLAR Z/X, SOLAR AGE
C      COMMON/CALS2/TOLL,TOLR,LCALS
C DBG 12/94 added calibrate stellar model
C 10/12/26 MHP via Claude
C code changed to drop BLI, AGER, BLR, BLRP and AGEI from
C COMMON/CALSTAR/; they are written and read only in chkscal.f and are
C now locals there.  This file never referenced them.
C MHP 7/96 common block added for sound speed
C 10/13/26 MHP via Claude: removed the unused COMMON/CROSS/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option
C MHP 3/96 central T,P,RHO added
C 10/13/26 MHP via Claude: removed the unused COMMON/LLOT95A/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C as above for the model Z.
C 10/13/26 MHP via Claude: removed the unused COMMON/LLOT95/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C as above for desired surface value of X.
C 10/13/26 MHP via Claude: removed the unused COMMON/LLOT95E/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C indices for interpolation in Z,X,T, and R; interpolation factors
C for Z,X,T, and R (and derivative factors for T and RHO).
C 10/9/26 MHP via Claude
C code changed to merge COMMON/OP95INDX/ and COMMON/OP95FACT/ into
C COMMON/OP95INTERP/ (see getopal95.f for the full rationale). This
C file declares only the JZ..BDD prefix, not the full block (which
C also has COMMON/OP95EXT/'s RL,RLL,RLH,LEXTL,LEXTH,LEXH appended) --
C this file already has its own, unrelated RLL (log-luminosity
C calibration variable, used with CHKCAL/ISNU below) that would
C collide with OP95EXT's RLL if the full block were declared here.
C Declaring a prefix is legal Fortran and matches exactly what this
C file already had (no new members gained).
C 10/13/26 MHP via Claude
C code changed to rename COMMON/OP95INTERP/'s RL and RLL to RHO_T63L and
C RHO_T63LL.  RL is log(rho/T6**3), set here as RL = DL - 3*(TL-6); the
C old names clash with RL and RLL as used for radius throughout the rest
C of the code, which is why main.f declared only a 10-member prefix of
C this block to avoid importing them.  With the clash gone main.f can
C declare the full block, which a USE statement will require once this
C becomes a module.
C MHP 05/02 ADDED FOR ITERATION BETWEEN ROTATION AND STRUCTURE CALCULATION
C 10/9/26 MHP via Claude
C code changed to convert COMMON/ORIGSTART/ to a plain local array:
C declared only in this file (confirmed via a codebase-wide scan), so
C there's nothing to share via COMMON. The existing blanket SAVE
C statement already preserves its values across calls, same as
C COMMON did.
      DIMENSION HJM0(JSON),HCOMPP0(15,JSON)
C MHP 05/02 DEUTERIUM BURNING RATE ADDED
C***MHP 1/04 inserted for test
C      COMMON/OPTAB/OPTOL,ZSI,IDT,IDD(4)
C*** end test
C LLP 8/07 Make LPTIME available for calibration
C MHP 2/04 ADDED FOR NEUTRINO FLUX TABLE
C 10/13/26 MHP via Claude
C code changed to drop COMMON/BE7/; BE7MASSFRACTION now comes back from
C ENGEB as an argument and is stored into BE7M(I) just below.
C JVS 02/11
C KC 2025-05-30 reordered common block elements
C       COMMON/ACDPTH/TAUCZN,DELADJ(JSON),TAUHE, TNORM, TCZ, WHE, ICLCD,
C 9/25/26 MHP via Claude
C code changed to remove dead IACAT, IJVS, IJENT, IJDEL unit
C reservations from COMMON/ACDPTH/ (declared but never opened anywhere)
C      *LCLCD, AGEOUT(5), IACAT, IJLAST, LJLAST, LJWRT, LADON,LAOLY, IJVS,
      INTEGER NAO
      DATA NAO/1/
C 10/11 He3+He3 luminosity info
C 10/13/26 MHP via Claude: removed the unused COMMON/GRAB/ declaration
C (no member referenced here; residue of the obsolete-option removals).
C JVS 08/13 IF THE CZ IS BEYOND THE FITTING POINT, STORE ITS LOCATION
C 10/13/26 MHP via Claude
C code changed to remove COMMON/ENVCZ/: ENVRCZ was written once in
C envint.f and read nowhere, and RINT was never referenced at all.  Its
C only reader was the commented-out JVS block deleted from wrtout.f
C earlier in this work, so the block died with it.
C JVS 04/14 Common block for additional timestep governors
C G Somers 3/17, ADDING NEW TAUCZ COMMON BLOCK
C     MHP 10/24 NEW VARIABLES FOR STOP CONDITIONS ON CENTRAL ABUNDANCE
C       REAL*8 XCEN(2,15),DTPREV
C       LOGICAL*4 L_LASTSTEP
C
      DIMENSION BE7M(JSON),FLUXI0(10,JSON)
      DIMENSION HR1(JSON),HR2(JSON),HR3(JSON),HR4(JSON),HR5(JSON),
     1 HR6(JSON),HR7(JSON),HR8(JSON),HR9(JSON),HR10(JSON),HR11(JSON),
     2 HR12(JSON),HR13(JSON),HF1(JSON),HF2(JSON)
      DIMENSION MXZONE(12,2),MXZON0(12,2),MRZONE(13,2)
C 12/07/26 KC via Claude
C code changed to keep the model at the start of each time step, so
C that a step that fails to converge can be retried (label 15).  The
C saved copies are kept in STEPSAVE (stepsave.f), except those of
C LSOUND and LPULSE, declared here.
      INTEGER NCUT,NCUTMX
      PARAMETER (NCUTMX = 5)
      LOGICAL*4 LSOUNDSV,LPULSESV
C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option
      SAVE

C*******
C START
C*******
      CALL SETVERSION(YRECVER,GITHASH)

      IOWR = 9
C LPUNCH is TRUE once first model is calculated
      LPUNCH=.FALSE.
C read in user parameters
      CALL PARMIN(FALEX06,FALLARD,FATM,FFERMI,
     * FLIV95,FPATM,FPENV,FPMOD,FPUREZ,FSCVH,
     * FSCVHE,FSCVZ,YRECVER,GITHASH)
C set up constants and read in tabular data
C MHP 8/25 directly pass file names instead of using common blocks
      CALL SETUPS(FALEX06,FALLARD,FATM,FFERMI,
     * FLIV95,FPUREZ,FSCVH,FSCVHE,FSCVZ)
C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option; this collapses what
C was the outer Monte Carlo run loop (DO 500 NN = I0,I1, which only
C ever ran once since LMONTE was always .FALSE.) into straight-line
C code
      FACAGE = 1.0D0
C DBG PULSE: save LPULSE flag, set LPULSE to F except on last model of
C last run, then set LPULSE to saved value of LPULSE.
      LSAVPU = LPULSE
C 02/11 JVS uncommented LPULSE=.FALSE.
C      LPULSE = .FALSE.
C MHP 1/93 add option to automatically calibrate solar model.
C MHP 3/96 added counter for # of iterations per converged model and
C starting estimate of ALPHA and X
      IF(LCALS)THEN
         CALL SETCAL(FACAGE,LSOL)
         ICONV = 1
         XGUESS = RESCAL(2,1)
         AGUESS = CMIXLA(1)
         lptimesv = lptime   ! save LPTIME for reuse during calibration
         kttausv  = kttau    ! save KTTAU for reuse during calibration
      ELSE
         ICONV = 0
      ENDIF
C DBG 12/94 add option to automatically calculate a stellar model
C of specified Teff and L
      IF (LCALST) THEN
         CALL SETSCAL(ALRI,LSTAR,LPASSR)
      ENDIF

C**********
C     RUN THROUGH THE KIND CARDS IN ORDER
C**********
      DO 200 NK = 1, NUMRUN
         LSOUND = .FALSE.
C         LPULSE=.FALSE.
         XENV0 = XENV0A(NK)
         ZENV0 = ZENV0A(NK)
         CMIXL = CMIXLA(NK)
       LSENV0 = LSENV0A(NK)
       SENV0 = SENV0A(NK)
       LRESET = .FALSE.
       LARGE = .FALSE.
C MHP 10/02 ZERO OUT INITIAL ANGULAR MOMENTUM
         SJTOT = 0.0D0
         SKEROT = 0.0D0
C read in the initial model here
C STARIN also calls RSCALE to perform rescaling if requested
C        CALL STARIN(BL,CFENV,DAGE,DDAGE,DELTS,DELTSH,DELTS0,ETA2,  ! KC 2025-05-31
       CALL STARIN(BL,CFENV,DAGE,DDAGE,DELTS,DELTSH,ETA2,
     *    FP,FT,FTRI,HCOMP,HD,HI,HJM,HKEROT,HL,HP,HR,HS,HS1,HS2,
C      *    HSTOT,HT,IKUT,ISTORE,JCORE,JENV,LARGE,LC,LNEW,M,MODEL,  ! KC 2025-05-31
     *    HSTOT,HT,IKUT,ISTORE,JENV,LARGE,LC,LNEW,M,MODEL,
     *    NK,OMEGA,PS,QIW,R0,RS,SJTOT,SKEROT,SMASS,TEFFL,
     *    TLUMX,TRIL,TRIT,TS,VEL,HG,V,CMIXL,COMPMIX)

      IF((OMEGA(1) .EQ. 0) .AND. (LROT)) THEN

1611      FORMAT('LROT set to TRUE, but OMEGA(1) = 0. Stopping.',
     *           ' Initialize rotation rates or set LROT to',
     *           ' FALSE.')
          PRINT 1611
C 10/30/26 MHP via Claude: bare STOP -> STOP 3, the input-error code (issue 38).
          STOP 3
      ENDIF
c     MHP 10/24 CHECK STOP CONDITIONS AND DISABLE THEM IF THE STARTING VALUES ARE BELOW THE TARGET THRESHOLD
         IF(LENDAG(NK))THEN
            IF(END_DCEN(NK).GT.0.0D0 .AND.
     *           HCOMP(12,1).LT.END_DCEN(NK))THEN
               END_DCEN(NK)=-END_DCEN(NK)
               WRITE(*,101)HCOMP(12,1),END_DCEN(NK)
               WRITE(ISHORT,101)HCOMP(12,1),END_DCEN(NK)
 101           FORMAT('STARTING D ',E12.4,' BELOW STOP VALUE ',
     *                E12.4,' STOP DISABLED.')
            ENDIF
C 10/29/26 MHP via Claude
C The X and Y blocks disabled and reported the wrong stop: the X block
C set END_DCEN = -END_XCEN, leaving the X stop armed and overwriting a
C D stop, and both printed central D and END_DCEN.  Each now disables
C and reports its own condition.
            IF(END_XCEN(NK).GT.0.0D0 .AND.
     *           HCOMP(1,1).LT.END_XCEN(NK))THEN
               END_XCEN(NK)=-END_XCEN(NK)
               WRITE(*,102)HCOMP(1,1),END_XCEN(NK)
               WRITE(ISHORT,102)HCOMP(1,1),END_XCEN(NK)
 102           FORMAT('STARTING X ',E12.4,' BELOW STOP VALUE ',
     *                E12.4,' STOP DISABLED.')
            ENDIF
            IF(END_YCEN(NK).GT.0.0D0 .AND.
     *           HCOMP(2,1).LT.END_YCEN(NK))THEN
               END_YCEN(NK)=-END_YCEN(NK)
               WRITE(*,103)HCOMP(2,1),END_YCEN(NK)
               WRITE(ISHORT,103)HCOMP(2,1),END_YCEN(NK)
 103           FORMAT('STARTING Y ',E12.4,' BELOW STOP VALUE ',
     *                E12.4,' STOP DISABLED.')
            ENDIF
         ENDIF
C     MHP 2/04 NEUTRINO TABLE
C      LNUTAB = .TRUE.
      LNUTAB = .FALSE.
      IF(LNUTAB)THEN
C SET UP WEIGHTS AND MASSES.
C HS1 = LOCATION IN GM (UNLOGGED) OF SHELL CENTERS.
C HS2 = MASS IN GM OF EACH SHELL.
      DS3 = EXP(CLN*HS(1))
      DS2 = - DS3
      DO I = 2,M
         DS1 = DS2
         DS2 = DS3
         DS3 = EXP(CLN*HS(I))
         HS1(I-1) = DS2
         HS2(I-1) = 0.5D0*(DS3-DS1)
      END DO
      HS1(M) = DS3
      HS2(M) = EXP(CLN*HSTOT) - 0.5D0*(DS2+DS3)
      PDT = -1.0D0
      PDP = 1.0D0
      DO J = 1,10
         FLUXTOT(J) = 0.0D0
         DO K = 1,M
            FLUXI0(J,K) = 0.0D0
         END DO
      END DO
C ASSIGN LOCAL VARIABLES FOR SR CALL FROM GLOBAL VECTORS.
      DO I = 1,M
         DL = HD(I)
         TL = HT(I)
C SKIP CALCULATIONS FOR LOW TEMPERATURES.
         IF(TL.LT.6.0D0)GOTO 666
         X = HCOMP(1,I)
         Y = HCOMP(2,I)
         Z = HCOMP(3,I)
         XHE3 = HCOMP(4,I)
         XC12 = HCOMP(5,I)
         XC13 = HCOMP(6,I)
         XN14 = HCOMP(7,I)
         XN15 = HCOMP(8,I)
         XO16 = HCOMP(9,I)
         XO17 = HCOMP(10,I)
         XO18 = HCOMP(11,I)
         CALL ENGEB(EPP1,EPP2,EPP3,ECN,E3AL,PEP,PET,SUM1,DL,
C      *TL,PDT,PDP,X,Y,Z,XHE3,XC12,XC13,XN14,XN15,XO16,XO17,
C      *XO18,XH2,XLI6,XLI7,XBE9,I,HR1,HR2,HR3,HR4,HR5,HR6,HR7,  ! KC 2025-05-31
     *TL,X,Y,XHE3,XC12,XC13,XN14,XO16,
     *XO18,XH2,IU,HR1,HR2,HR3,HR4,HR5,HR6,HR7,
     *HR8,HR9,HR10,HR11,HR12,HR13,HF1,HF2,BE7MASSFRACTION,EALPCA,ENU)
C BE7 MASS FRACTION.
         BE7M(I) = BE7MASSFRACTION
C CONVERT FROM ERG/GM/S TO ERG/S FOR EACH SHELL BY MULTIPLYING
C BY THE MASS OF EACH SHELL IN GM (HS2).
         DO J = 1,10
            FLUXI0(J,I) = FLUX(J)*HS2(I)
            FLUXTOT(J) = FLUXTOT(J) + FLUXI0(J,I)
         END DO
         WRITE(*,911)I,HS2(I),(FLUXI0(J,I),J=1,10)
 911     FORMAT(I5,1P11E10.3)
      END DO
  666 CONTINUE
C WRITE OUT TOTAL NEUTRINO FLUXES.
C ***NOTE THAT THESE ARE IN UNITS OF 10**10. ***
      WRITE(76,222)(FLUXTOT(I),I=1,10)
C NORMALIZE FLUXES.
      DO J = 1,10
         DO I = 1,M
            FLUXI0(J,I) = FLUXI0(J,I)/FLUXTOT(J)
         END DO
      END DO
      DO I = 1,M
C TEMPERATURE IN UNITS OF 10**6 K.
         T6 = EXP(CLN*(HT(I)-6.0D0))
         IF(T6.LT.5.0D0)GOTO 141
C ELECTRON DENSITY.
         RHOE = HD(I)+LOG10((1.0D0+HCOMP(1,I))/2.0D0)
C MASS FRACTION.
         FM = HS2(I)/1.9891D33
C RADIUS FRACTION.
         FR = EXP(CLN*HR(I))/CRSUN
C FLUXES ARE PRINTED IN THE SAME ORDER AS BAHCALL AND PINSONNEAULT.
         WRITE(76,145)FR,T6,RHOE,FM,BE7M(I),FLUXI0(1,I),FLUXI0(5,I),
     *   FLUXI0(6,I),
     *   FLUXI0(7,I),FLUXI0(8,I),FLUXI0(4,I),FLUXI0(2,I),FLUXI0(3,I)
  145    FORMAT(F9.5,F7.3,F6.3,1P10E10.3)
      END DO
  141 CONTINUE
  222    FORMAT(1P10E10.3)
C         IF(M.GT.1)STOP999
      ENDIF
C save mass in solar units
         XMSOL=SMASS
C MHP 08/02 STORE STARTING CZ PROPERTIES
         JCZ = JENV
         TAUCZ = 0.0D0
C write out headers of the appropriate output files
      CALL WRTHEAD(SMASS,CMIXL,NK)
C DBG PULSE OUT 7/92
C initialize variables for calculating when to dump pulse output
         POL1 = BL
         POT1 = TEFFL
         POA1 = DAGE
         POLEN = 0.0D0

       IF(LKUTHE) THEN
C timestep cutting requires a model stored in logical unit ILAST
C or it will crash - so copy initial model to unit ILAST
          IF(LPUNCH) THEN
             IWRITE = ILAST
             CALL WRTLST(IWRITE,HCOMP,HD,HL,HP,HR,HS,HT,LC,TRIT,TRIL,
     *         PS,TS,RS,CFENV,FTRI,TLUMX,JCORE,JENV,MODEL,M,
     *         SMASS,TEFFL,BL,HSTOT,DAGE,DDAGE,OMEGA,CMIXL,COMPMIX)
          ENDIF
       ENDIF

C locate the hydrogen-burning shell and the boundaries of the central
C and surface convection zones (if applicable).
         CALL FINDSH(HCOMP,HL,LC,M,JCORE,JENV,JXBEG,JXEND,JXMID,
     *               LSHELL)
C determine timestep for model
C JVS 04/14 Added Teffl to passed variables
C        CALL HTIMER(DELTS,DELTSH,M,HD,HL,HS1,HS2,HT,LC,HCOMP,JCORE,
C      *               JXMID,TLUMX,DAGE,DDAGE,QDT,QDP,NK,HP,HR,OMEGA,  ! KC 2025-05-31
       CALL HTIMER(DELTS,DELTSH,M,HD,HL,HS1,HS2,HT,HCOMP,JCORE,
     *               JXMID,TLUMX,DAGE,DDAGE,NK,HP,HR,OMEGA,
     *               DWMAX,JXBEG,TEFFL)

       DELTS0 = DELTS
C zero out entropy terms.
         DO 99 I = 1,M
            HTT0(I) = 0.0D0
            HPP0(I) = 0.0D0
            HLL0(I) = 0.0D0
            HRR0(I) = 0.0D0
   99    CONTINUE

C zero out light element burning rates in the surface CZ.
C 11/02/26 MHP via Claude
C code changed to clear LBLIOLD instead of zeroing BLI6OLD, BLI7OLD and
C BBE9OLD, which LIBURN now reuses only when LBLIOLD is set.
         IF(LEXCOM)THEN
            LBLIOLD = .FALSE.
         ENDIF

C for a given kind card, evolve NMODLS(NK) times
C if rescaling is being performed, NMODLS(NK) is the number of times
C the new model is being relaxed
       DO 100 MODELN = 1,NMODLS(NK)
C rewind ISHORT if LRWSH is true (keeps ISHORT small)
          IF (LRWSH) THEN
             REWIND(ISHORT)
          ENDIF
C DBG PULSE:  if last model of last run then set LPULSE to LSAVPU
            IF (MODELN.EQ.NMODLS(NK) .AND. NK .EQ. NUMRUN) THEN
                 LPULSE = LSAVPU
            END IF

C JVS 02/11: Also allow pulse output at particular ages along the way
C
C  If the step is bracketing an age of interest, turn on output. This will
C for the step before and step after the age in AGEOUT. Once the info has
C been printed out, AGEOUT is set to the next age.
C
C Turn on calcad:
      IF (LACOUT) THEN
            LADON=.TRUE.
      ELSE
            LADON = .FALSE.
      ENDIF
C If output has been turned on for a previous step, keep it on for the next
C step, but then turn it off.
      IF (LACOUT) THEN
            IF (LJWRT) THEN
                  PRINT*, 'LJWRT on'
                  LPULSE = LSAVPU
                  NAO=NAO+1
                  LCLCD =.TRUE.
                  LJLAST =.FALSE.
                  LJWRT=.FALSE.
            ELSE IF (.NOT.LJWRT) THEN
                  LCLCD=.FALSE.
            ENDIF
C If this is the step before one of the ages of interest, print everything out.
C Also, save model structure.
            IF(NAO.LT.6) THEN
                  IF(DAGE+DDAGE/1.0D9-AGEOUT(NAO) .LE. 0.0D0 .AND.
     *            DAGE+2.0D0*DDAGE/1.0D9-AGEOUT(NAO) .GE. 0.0D0 .AND. .NOT. LJWRT) THEN
                        PRINT*, 'AGEOUT reached'
                        LPULSE = LSAVPU
                        LCLCD = .TRUE.
                        LJLAST = .TRUE.
                        LJWRT=.TRUE.
                  ENDIF
            ENDIF
       ENDIF


C JVS end
C
C 12/07/26 KC via Claude
C code changed to keep the end-of-card flags as they are before the step
C is found to land on ENDAGE: a retried step, at a smaller time step,
C no longer lands there.
         LSOUNDSV = LSOUND
         LPULSESV = LPULSE
C DBG PULSE:  if endage reached then set LPULSE to LSAVPU
C MHP 10/24 GENERALIZE CHECK
         IF(LENDAG(NK).AND.ENDAGE(NK).GT.0.0D0. AND.
     *   (ABS(ENDAGE(NK)-DAGE*1.0D9-DDAGE) .LE. 1.0D0)) THEN
                 LPULSE = LSAVPU
C MHP 7/96 compute sound speed for solar model
                 LSOUND = .TRUE.
            END IF


CFD echo LSOUND
C        print*,'MAIN LSOUND = ',LSOUND
CFD end
            IF (LPOUT) THEN
C MHP 8/25 changed to add file names as declared variables 
             CALL PDIST(POL1,POT1,POA1,POLEN,BL,TEFFL,MODELN,NK,FPATM,
     *       FPENV,FPMOD,DAGE)
          ENDIF

C 12/07/26 KC via Claude
C code changed to save the model at the start of the step, in STEPSAVE,
C which also restores it at label 15.
            NCUT = 0
            CALL STEPSAVE(.FALSE.,
     *       HCOMP,HD,HG,HI,HJM,HKEROT,HKEROTO,HL,HP,HPP,HR,HS,HS1,HS2,
     *       HT,HTT,HHC,OMEGA,QIW,R0,ETA2,FP,FT,CFENV,TLUMX,TRIL,TRIT,
     *       PS,TS,RS,ESTORE,V,BL,DAGE,DDAGE,DELTS,DELTS0,DELTSH,FTRI,
     *       HSTOT,SJTOT,SKEROT,SMASS,TEFFL,VEL,SENVOLD,MXZONE,MXZON0,
     *       MRZONE,ISTORE,JCORE,JENV,M,MODEL,NZONE,NRZONE,JXBEG,JXEND,
     *       JXMID,LC,LNEW,LSHELL,LRESET)
C STARIN called here for timestep cutting
C 12/07/26 KC via Claude
C code changed to cut the time step, as this comment says: a step that
C fails to converge is retried from the saved model, with the time
C step halved at each retry, up to NCUTMX times; only then does STARIN
C stop the run.  A step that does not age the model (LAGE false) is
C not retried, since its solve would be the same.
C  15       IF(LARGE) THEN
   15       IF(LARGE .AND. LAGE .AND. NCUT.LT.NCUTMX) THEN
               CALL STEPSAVE(.TRUE.,
     *       HCOMP,HD,HG,HI,HJM,HKEROT,HKEROTO,HL,HP,HPP,HR,HS,HS1,HS2,
     *       HT,HTT,HHC,OMEGA,QIW,R0,ETA2,FP,FT,CFENV,TLUMX,TRIL,TRIT,
     *       PS,TS,RS,ESTORE,V,BL,DAGE,DDAGE,DELTS,DELTS0,DELTSH,FTRI,
     *       HSTOT,SJTOT,SKEROT,SMASS,TEFFL,VEL,SENVOLD,MXZONE,MXZON0,
     *       MRZONE,ISTORE,JCORE,JENV,M,MODEL,NZONE,NRZONE,JXBEG,JXEND,
     *       JXMID,LC,LNEW,LSHELL,LRESET)
               LSOUND = LSOUNDSV
               LPULSE = LPULSESV
               NCUT = NCUT + 1
               DELTS = DELTS*0.5D0**NCUT
               DELTSH = DABS(DELTS)
               WRITE(ISHORT,16) MODEL+1,NCUT,DELTS/CSECYR
 16            FORMAT(' MODEL',I7,' FAILED TO CONVERGE; RETRY',I2,
     *                ' WITH TIME STEP',1PE12.4,' YR')
               LARGE = .FALSE.
            ENDIF
            IF(LARGE) THEN
C              CALL STARIN(BL,CFENV,DAGE,DDAGE,DELTS,DELTSH,DELTS0,ETA2,  ! KC 2025-05-31
             CALL STARIN(BL,CFENV,DAGE,DDAGE,DELTS,DELTSH,ETA2,
     *          FP,FT,FTRI,HCOMP,HD,HI,HJM,HKEROT,HL,HP,HR,HS,HS1,HS2,
C      *          HSTOT,HT,IKUT,ISTORE,JCORE,JENV,LARGE,LC,LNEW,M,MODEL,  ! KC 2025-05-31
     *          HSTOT,HT,IKUT,ISTORE,JENV,LARGE,LC,LNEW,M,MODEL,
     *          NK,OMEGA,PS,QIW,R0,RS,SJTOT,SKEROT,SMASS,TEFFL,
     *          TLUMX,TRIL,TRIT,TS,VEL,HG,V,CMIXL,COMPMIX)
             IF((OMEGA(1) .EQ. 0) .AND. (LROT)) THEN
18               FORMAT('LROT set to TRUE, but OMEGA(1) = 0. Stopping.',
     *                  ' Initialize rotation rates or set LROT to',
     *                  ' FALSE.')
                 PRINT 18
C 10/30/26 MHP via Claude: bare STOP -> STOP 3, the input-error code (issue 38).
                 STOP 3
             ENDIF
          ENDIF
          LPUNCH = .TRUE.

C skip this section if model not to be aged
C MHP 7/98
C need to add logic to permit resacling + time evolution for
C pre-main sequence models
C 10/27/26 MHP via Claude
C code changed to let L_ZERODT_PREMS (CONTROL namelist, default F)
C disable the pre-MS failsafe below, which ages a KINDRN=2 rescale
C whenever log Tc < 6.6.  With it set, KINDRN=2 is a true zero-timestep
C rescale for a pre-MS model too.  A static solution then exists only
C if nuclear burning can carry the luminosity, as deuterium burning
C does in a model at the deuterium birthline.  The first evolved run
C after one should fix its timestep with SETDT: HTIMER otherwise takes
C the stored timestep, which can be far too long (KNOWN_ISSUES.md 39).
            IF(IRESCA(NK).NE.2 .AND. MODEL.GE.0) THEN
               LAGE = .TRUE.
            ELSE IF(.NOT.L_ZERODT_PREMS .AND. MODEL.GE.0 .AND.
     *              HT(1).LT.6.6D0)THEN
               LAGE = .TRUE.
            ELSE
               LAGE = .FALSE.
            ENDIF
            LNEWFIT = .FALSE.
            IF(LAGE) THEN
C ADD MASS LOSS CALCULATION
               CALL MASSLOSS(BL,DAGE,DELTS,HCOMP,HD,HJM,HP,HR,
     *                       HS,HS1,HS2,HSTOT,HT,JENV,LNEW,
     *                       M,OMEGA,SMASS,TEFFL,SENVOLD,LNEWFIT)
C STORE COMPOSITION MATRIX AT THE BEGINNING OF THE TIMESTEP.
               NSPEC = 11
               IF(LEXCOM)NSPEC=15
               DO 33 I = 1,M
                  DO 32 J = 1,NSPEC
                     HCOMPP(J,I) = HCOMP(J,I)
   32             CONTINUE
   33          CONTINUE
               ITLVL=1
               CALL MIX(DELTS,HCOMP,HD,HL,HP,HR,HS,HS1,HS2,HSTOT,
C      *                     HT,ITLVL,LC,M,QDT,QDP,DDAGE,JCORE,JENV,  ! KC 2025-05-31
     *                     HT,ITLVL,LC,M,DDAGE,JCORE,JENV,
     *                     MXZONE,MXZON0,TEFFL,CMIXL)
             DDAGE = DELTS/CSECYR
             DAGE = DAGE + 1.0D-9*DDAGE
            ENDIF
C***MHP 1/04 OPACITY TEST
C      IDT = 15
C      DO JJJ = 1,4
C         IDD(JJJ) = 5
C      END DO
C      XXX = 0.7D0
C      ZZZ = 0.02D0
C      Do JJJ = 1,2000
c         READ(75,*)TL,DL,XX,ZZ,OO
C         IF(TT.GT.1.0D9)STOP911
C         TL = LOG10(TT)
C         DL = LOG10(DD)
C DBG 12/95 GET OPACITY
C         CALL GETOPAC(DL, TL,XXX,ZZZ, O, OL, QOD, QOT)
c         DIFF = (O-OO)/O
C         RL = DL - 3*TL +18.0D0
C         WRITE(76,1554)TL,RL,XXX,ZZZ,O,OO,DIFF
C 1554    format(4f11.6,3e20.10)
C      END DO
C*** END TEST
C rezone new model, except rezoning not performed for He flash calculations
          IF(.NOT.LKUTHE) THEN
             CALL HPOINT(M,HSTOT,HS,HS1,HS2,HT,HP,HR,LC,HL,HD,
     *              HCOMP,PS,RS,ESTORE,ISTORE,LRESET,JXBEG,
     *              MODEL,LSHELL,JCORE,JENV,OMEGA,ETA2,R0,HI,
C      *              HJM,HKEROT,SJTOT,SKEROT,BL,DELTS,FP,FT,
C      *              HG,QIW,SMASS,TEFFL)  ! KC 2025-05-31
     *              HJM,HKEROT,SJTOT,SKEROT,FP,FT,HG,QIW,TEFFL,CMIXL)
C STORE NEW CZ BASE
               JCZ = JENV
            ELSE
C save old model for PTIME
               DO I=1, M
                  HPO(I) = HP(I)
                  HTO(I) = HT(I)
                  HRO(I) = HR(I)
                  HLO(I) = HL(I)
                  HDO(I) = HD(I)
               END DO
C JVS 04/14 Save Teff as well
               TEFFLO = TEFFL
C 10/29/26 MHP via Claude
C code changed to save the surface luminosity, HLSURO, in place of the
C point count MO.  HPOINT re-splines HLO onto the new mesh, so ENTIME's
C HLO(MO) read an interior point or a stale entry whenever the count
C changed.
           HLSURO = HL(M)

          ENDIF
C store starting distribution of rotational kinetic energy.
            IF(LROT)THEN
               DO I = 1,M
                  HKEROTO(I) = HKEROT(I)
               END DO
            ENDIF
C changed for lithium burning with overshoot.
C store starting depth of C.Z. for light element burning.
            IF(LEXCOM)THEN
               RBASE0 = 0.0D0
               JENV0 = JENV
               IF(LOVSTE)THEN
                  PSCAL0 = ALPHAE*EXP(CLNDP*(HP(JENV)+2.0D0*HR(JENV)
     *                     -HD(JENV)-CGL-HS(JENV)))
               ELSE
                  PSCAL0 = 0.0D0
               ENDIF
C find burning rates at the beginning of the time step.
C 10/29/26 MHP via Claude
C LIRATE88's flag was swapped at all three calls.  J=1 evaluates the
C model passed in and fills the end-of-step rates (RLI6, RLI7, RBE9);
C J=2 evaluates the saved start-of-step model (HDO, HCOMPP) and fills
C RLI60, RLI70, RBE90.  With the old flags both sets held start-of-step
C rates, so LIBURN never saw the end-of-step model.
               CALL LIRATE88(HCOMP,HD,HT,M,2)
            ENDIF
C begin correction routines
C set flags for CRRECT
C CRRECT checks surface boundary conditions in every iteration
C if LNEW0 = T, new envelope triangle calculated the 1st iteration
C (i.e. old triangle ignored)
C LFINI = T if model has converged
C LARGE = T if model has diverged
          IF(LNEW0) LNEW = .TRUE.
            IF(.NOT.LAGE) DELTS = -DABS(DELTS)
            FCORR = DABS(FCORR0) - FCORRI
            ITDONE = 0
            LARGE = .FALSE.
            LFINI = .FALSE.
            IF(.NOT.LNEWS .OR. DELTS.LE.0.0D0)THEN
               DO 20 I = 1,M
C zero entropy terms
                  HTT(I) = 0.0D0
                  HPP(I) = 0.0D0
                  HTT0(I) = 0.0D0
                  HPP0(I) = 0.0D0
                  HLL0(I) = 0.0D0
                  HRR0(I) = 0.0D0
C zero gravitational energy terms.
                  HHC(I) = 0.0D0
 20            CONTINUE
            ELSE
C use the rate of change in the previous model to estimate the new
C run of structure variables.
               DO 30 I = 1,M
                  DT = HTT0(I)*DELTS
                  DP = HPP0(I)*DELTS
                  DL = HL(I)*HLL0(I)*DELTS
                  DR = HRR0(I)*DELTS
                  HTT(I) = DT
                  HPP(I) = DP
                  HT(I) = HT(I) + DT
                  HP(I) = HP(I) + DP
                  HL(I) = HL(I) + DL
                  HR(I) = HR(I) + DR
C zero gravitational energy terms.
                  HHC(I) = 0.0D0
 30            CONTINUE
            ENDIF

C FIRST LEVEL OF ITERATIONS
C USE ENVELOPE TRIANGLE OF THE PREVIOUS MODEL;
C FOR THE FIRST MODEL OF A RUN,THE TRIANGLE IS GENERATED HERE.
            NITER = NITER1
            LSBC = .FALSE.
C CALL TO CRRECT - ADDED ITERATION LEVEL
            ITLVL = 1
            CALL CRRECT(DELTS,M,NITER,LFINI,LARGE,LNEW,LRESET,LSBC,
     *           TRIT,TRIL,CFENV,PS,TS,RS,FTRI,ISTORE,ESTORE,HSTOT,
     *           BL,TEFFL,HD,HHA,HHB,HHC,HL,HMAX,HP,HPP,HR,HS,HS1,
     *           HS2,HSRF,HT,HTT,HCOMP,LC,NHMAX,TLUMX,LATMO,LDERIV,
C      *           LMIX,LOCOND,QDT,QDP,MODEL,FP,FT,ETA2,OMEGA,R0,ITDONE,
C      *           HG,HI,HJM, ITLVL,LCZ,MRZONE,MXZONE,NRZONE,NZONE,  ! KC 2025-05-31
     *           LMIX,LOCOND,FP,FT,ETA2,OMEGA,R0,ITDONE,
     *           HG,HI,HJM, ITLVL,MXZONE,QIW,HKEROT,HKEROTO,CMIXL)
C SECOND LEVEL OF ITERATIONS
C CHECK ENVELOPE TRIANGLE BEFORE ITERATING FOR SOLUTION
            IF(LARGE) GOTO 15
            LSBC = .TRUE.
            NITER = NITER2
            ITLVL = 2
            CALL CRRECT(DELTS,M,NITER,LFINI,LARGE,LNEW,LRESET,LSBC,
     *           TRIT,TRIL,CFENV,PS,TS,RS,FTRI,ISTORE,ESTORE,HSTOT,
     *           BL,TEFFL,HD,HHA,HHB,HHC,HL,HMAX,HP,HPP,HR,HS,HS1,
     *           HS2,HSRF,HT,HTT,HCOMP,LC,NHMAX,TLUMX,LATMO,LDERIV,
C      *           LMIX,LOCOND,QDT,QDP,MODEL,FP,FT,ETA2,OMEGA,R0,ITDONE,
C      *           HG,HI,HJM, ITLVL,LCZ,MRZONE,MXZONE,NRZONE,NZONE,  ! KC 2025-05-31
     *           LMIX,LOCOND,FP,FT,ETA2,OMEGA,R0,ITDONE,
     *           HG,HI,HJM, ITLVL,MXZONE,QIW,HKEROT,HKEROTO,CMIXL)
            IF(LARGE)GOTO 15
C 7/91 STORE CHANGES IN THE STRUCTURE. THESE CHANGES ARE USED TO GET AN
C IMPROVED FIRST GUESS AT THE STRUCTURE FOR THE NEXT MODEL IF LNEWS=T.
            IF(DELTS.GT.0.0D0)THEN
               DO 27 II = 1,M
                  HTT0(II)=HTT(II)/DELTS
                  HPP0(II)=HPP(II)/DELTS
                  HLL0(II)=2.0D0*(HL(II)-HLO(II))/(HL(II)+HLO(II))/DELTS
                  HRR0(II)=(HR(II)-HRO(II))/DELTS
 27            CONTINUE
            ENDIF
C THIRD LEVEL OF ITERATIONS
            LSBC = .FALSE.
            NITER = NITER3
            ITLVL = 3
            CALL CRRECT(DELTS,M,NITER,LFINI,LARGE,LNEW,LRESET,LSBC,
     *           TRIT,TRIL,CFENV,PS,TS,RS,FTRI,ISTORE,ESTORE,HSTOT,
     *           BL,TEFFL,HD,HHA,HHB,HHC,HL,HMAX,HP,HPP,HR,HS,HS1,
     *           HS2,HSRF,HT,HTT,HCOMP,LC,NHMAX,TLUMX,LATMO,LDERIV,
C      *           LMIX,LOCOND,QDT,QDP,MODEL,FP,FT,ETA2,OMEGA,R0,ITDONE,
C      *           HG,HI,HJM, ITLVL,LCZ,MRZONE,MXZONE,NRZONE,NZONE,  ! KC 2025-05-31
     *           LMIX,LOCOND,FP,FT,ETA2,OMEGA,R0,ITDONE,
     *           HG,HI,HJM, ITLVL,MXZONE,QIW,HKEROT,HKEROTO,CMIXL)
            IF(LARGE)GOTO 15
            IF(.NOT.LROT)THEN
               ITDIF1 = 1
            ENDIF
C MHP 05/02
C IF THE CODE IS ITERATING BETWEEN THE STRUCTURE AND ROTATION
C SOLUTIONS, ENSURE THAT THE START-OF-TIMESTEP QUANTITIES
C HCOMPP (COMPOSITION) AND HJMSAV (ANGULAR MOMENTUM) ARE ONLY
C OVERWRITTEN ON THE LAST RUN THROUGH.
            IF(ITDIF1.GT.1)THEN
               DO I = 1,M
                  HJM0(I) = HJM(I)
                  DO J = 1,15
                     HCOMPP0(J,I) = HCOMPP(J,I)
                  END DO
               END DO
            ENDIF
            DO ITROT = 1, ITDIF1
C MHP 05/02 RESTORE ORIGINAL "START OF TIMESTEP"
C VALUES FOR THE COMPOSITION MATRIX
               IF(ITROT.GT.1)THEN
                  DO I = 1,M
                     DO J = 1,15
                        HCOMPP(J,I) = HCOMPP0(J,I)
                     END DO
                  END DO
               ENDIF
C 7/91 THE FOURTH LEVEL OF ITERATION REPEATS THE ITERATION BETWEEN THE
C MIXING AND THE STRUCTURE VARIABLES.  IT SHOULD NOT BE USED FOR MODELS
C WHERE SEMI-CONVECTION IS IMPORTANT (ITERATING BETWEEN THE BURNING AND
C STRUCTURE GENERATES OSCILLATIONS). IT SHOULD BE USED FOR HIGH-PRECISION
C WORK (E.G. SOLAR MODELS).
C Surface boundary conditions checked again since we've changed the
C composition (and hence the structure) of the model in ITLVL=3
C (to be implemented when I know the rest of it works!)
            NITER = NITER4
            LSBC=.FALSE.
            ITLVL = 4
            CALL CRRECT(DELTS,M,NITER,LFINI,LARGE,LNEW,LRESET,LSBC,
     *           TRIT,TRIL,CFENV,PS,TS,RS,FTRI,ISTORE,ESTORE,HSTOT,
     *           BL,TEFFL,HD,HHA,HHB,HHC,HL,HMAX,HP,HPP,HR,HS,HS1,
     *           HS2,HSRF,HT,HTT,HCOMP,LC,NHMAX,TLUMX,LATMO,LDERIV,
C      *           LMIX,LOCOND,QDT,QDP,MODEL,FP,FT,ETA2,OMEGA,R0,ITDONE,
C      *           HG,HI,HJM,ITLVL,LCZ,MRZONE,MXZONE,NRZONE,NZONE,  ! KC 2025-05-31
     *           LMIX,LOCOND,FP,FT,ETA2,OMEGA,R0,ITDONE,
     *           HG,HI,HJM,ITLVL,MXZONE,QIW,HKEROT,HKEROTO,CMIXL)
C  25         CONTINUE
            IF(.NOT.LFINI) THEN
C MODEL FAILED TO CONVERGE WITHIN(NITER1+NITER2+NITER3+NITER4)ITERATIONS
               LARGE = .TRUE.
               GOTO 15
            ENDIF

C MODEL HAS CONVERGED
C ENSURE CONVECTION ZONES ARE FULLY MIXED.
C MHP 02/12 INFER CONVECTIVE OVERTURN TIMESCALE (USED IN MDOT)
C JVS 02/12 CALL MIXCZ(HCOMP,HS2,LC,M)
C KC 2025-05-30 addressed warning messages from Makefile.legacy
C C G Somers 6/14, SET IMIX = .TRUE. SO THE CORRECT GRADS ARE USED.
C       IMIX = .TRUE.
C       CALL MIXCZ(HCOMP,HS2,HS1,LC,HR,HP,HD,HG,M,IMIX)
C G Somers 6/14, SET LIMIX = .TRUE. SO THE CORRECT GRADS ARE USED.
      LIMIX = .TRUE.
C       CALL MIXCZ(HCOMP,HS2,HS1,LC,HR,HP,HD,HG,M,LIMIX)  ! KC 2025-05-31
      CALL MIXCZ(HCOMP,HS2,LC,M)
C G Somers END

C MHP 9/94 STORE TOTAL AGE IN SAGE
            SAGE = DAGE
            IF(LROT) THEN
C RESTORE ORIGINAL START OF TIMESTEP VALUES
C TO THE ANGULAR MOMENTUM DISTRIBUTION
               IF(ITROT.GT.1)THEN
                  DO I = 1,M
                     HJM(I) = HJM0(I)
                  END DO
               ENDIF
C MHP 9/94 ADDED FLAG TO TURN ON ROTATION OUTPUT WHEN END OF KIND
C CARD REACHED.
C MHP 10/24 GENERALIZE CHECK
         IF(LENDAG(NK).AND.ENDAGE(NK).GT.0.0D0. AND.
     *   (ABS(ENDAGE(NK)-DAGE*1.0D9-DDAGE) .LE. 1.0D0)) THEN
C               IF(LENDAG(NK).AND.ENDAGE(NK)-DAGE*1.0D9.LE.1.0D0)THEN
                  LPRT0 = .TRUE.
               ELSE
                  LPRT0 = .FALSE.
               ENDIF
C FIND THE NEW RUN OF OMEGA
C JENV0 ADDED TO SR CALL.
               LJDOT = LJDOT0
               CALL GETW(BL,DELTS,DWMAX,FP,FT,HCOMP,HD,HJM,HL,HP,HR,
C      *              HS,HS1,HS2,HSTOT,HT,LC,LJDOT,M,MODEL,SJTOT,SMASS,  ! KC 2025-05-31
     *              HS,HS1,HS2,HSTOT,HT,LC,LJDOT,M,SMASS,
     *              TEFFL,ETA2,HG,HI,OMEGA,QIW,R0,JENV0,CMIXL,LPRT0)
C CALCULATE FP AND FT GIVEN OMEGA FOR THE NEW POINT DISTRIBUTION
               CALL FPFT(HD,HR,HS,M,OMEGA,ETA2,FP,FT,HG,R0)
            ENDIF
            END DO
C LOCATE THE HYDROGEN-BURNING SHELL AND THE BOUNDARIES OF THE CENTRAL
C AND SURFACE CONVECTION ZONES (IF APPLICABLE).
       CALL FINDSH(HCOMP,HL,LC,M,JCORE,JENV,JXBEG,JXEND,JXMID,
     *               LSHELL)
C PERFORM LIGHT ELEMENT BURNING
         IF(LEXCOM .AND. MODEL.GE.0 .AND. DELTS.GT.0.0D0)THEN
C ONLY FOR MODELS WITHOUT ROTATION, OR WITHOUT ROTATIONAL MIXING.
            IF(.NOT.LROT .OR. .NOT.LINSTB)THEN
C FIND CONVECTION ZONE DEPTH AT THE END OF THE TIME STEP.
               CALL CONVEC(HCOMP,HD,HP,HR,HS,HT,LC,M,MRZONE,MXZONE,
     *                      MXZON0,JCORE,JENV,NRZONE,NZONE,NZONE0)
C CHANGED FOR LITHIUM BURNING WITH OVERSHOOT.
               JENV1 = JENV
               IF(LOVSTE)THEN
                  PSCAL1 = ALPHAE*EXP(CLNDP*(HP(JENV)+2.0D0*HR(JENV)
     *                     -HD(JENV)-CGL-HS(JENV)))
               ELSE
                  PSCAL1 = 0.0D0
               ENDIF
C FIND BURNING RATES AT THE END OF THE TIME STEP.
C 10/29/26 MHP via Claude: flag 2 -> 1 (see the start-of-step call).
               CALL LIRATE88(HCOMP,HD,HT,M,1)
C                CALL LIBURN(DELTS,HCOMP,HD,HR,HS1,HS2,HT,JENV1,JENV0,M)  ! KC 2025-05-31
               CALL LIBURN(DELTS,HCOMP,HR,HS1,HS2,HT,JENV1,JENV0,M)
            ENDIF
         ENDIF
C MHP 07/02 RESTORE PRIOR FITTING POINT IF MASS ACCRETION IS BEING
C INCLUDED
         IF(LNEWFIT)THEN
            CALL GETNEWENV(SENVOLD,HCOMP,HD,HL,HP,HR,HS,HS1,HS2,
C     *                     HSTOT,HT,LC,ETA2,HG,HI,HJM,QIW,R0,  ! KC 2025-05-31
     *                     HSTOT,HT,LC,ETA2,HI,HJM,QIW,R0,
     *                     HKEROT,BL,SJTOT,SKEROT,TEFFL,M,LNEW,CMIXL)
C CALCULATE FP AND FT GIVEN OMEGA FOR THE NEW POINT DISTRIBUTION
            CALL FPFT(HD,HR,HS,M,OMEGA,ETA2,FP,FT,HG,R0)
            LNEWFIT = .FALSE.
         ENDIF
C DETERMINE TIMESTEP FOR NEXT MODEL
C HTIMER ALSO LOCATES THE H-BURNING SHELL
C JVS 04/14 added teffl to passed htimer variables
       DELTS = DABS(DELTS)
       DELTS0 = DELTS
C        CALL HTIMER(DELTS,DELTSH,M,HD,HL,HS1,HS2,HT,LC,HCOMP,JCORE,
C      *        JXMID,TLUMX,DAGE,DDAGE,QDT,QDP,NK,HP,HR,OMEGA,  ! KC 2025-05-31
       CALL HTIMER(DELTS,DELTSH,M,HD,HL,HS1,HS2,HT,HCOMP,JCORE,
     *        JXMID,TLUMX,DAGE,DDAGE,NK,HP,HR,OMEGA,
     *        DWMAX,JXBEG,TEFFL)
C  IF EVOLVING TO A GIVEN AGE AND KIND CARD IS DONE, AVOID ZEROING OUT
C  TIMESTEP WRITTEN TO MODEL (AS THIS MAKES CONTINUING A SEQUENCE AWKWARD.)
C     INSTEAD WRITE THE PREVIOUS MODEL TIMESTEP TO MODEL.
C ONLY IF A FIXED END AGE IS USED, NOT FOR OTHER STOPS
       IF(LENDAG(NK) .AND. ENDAGE(NK).GT.0.0D0)THEN
          IF(ENDAGE(NK)-DAGE*1.0D9.LE.1.0D0)THEN
C 10/29/26 MHP via Claude
C The floor is 1D-3 of the age.  DAGE is in Gyr, so it needs 1D9 to
C become years; without it the floor was 1D-12 of the age (0.005 yr at
C 4.57 Gyr) and never acted.
             DELTS = MAX(DELTS0,1.0D-3*DAGE*1.0D9*CSECYR)
             DDAGE = DELTS/CSECYR
          ELSE
             DELTS0 = DELTS
          ENDIF
       ELSE
          DELTS0 = DELTS
       ENDIF
       IF(IRESCA(NK).NE.2) MODEL = MODEL+1
C 12/07/26 KC via Claude
C code changed to flag the last model of the last run for the
C pulsation model (WRTMOD), by the same tests that end the run below:
C its model count, its end age, and its central D, X, and Y.
       LPLAST = NK.EQ.NUMRUN .AND. (MODELN.EQ.NMODLS(NK) .OR.
     *   (LENDAG(NK) .AND. ((ENDAGE(NK).GT.0.0D0 .AND.
     *   (ENDAGE(NK)-DAGE*1.0D9).LE.1.0D0) .OR.
     *   (END_DCEN(NK).GT.0.0D0 .AND. HCOMP(12,1).LT.END_DCEN(NK)) .OR.
     *   (END_XCEN(NK).GT.0.0D0 .AND. HCOMP(1,1).LT.END_XCEN(NK)) .OR.
     *   (END_YCEN(NK).GT.0.0D0 .AND. HCOMP(2,1).LT.END_YCEN(NK)))))
C WRTOUT IS THE OUTPUT DRIVER ROUTINE
       CALL WRTOUT(HCOMP,HD,HL,HP,HR,HS,HS1,HT,LC,M,MODEL,DAGE,
     *        DDAGE,SMASS,TEFFL,BL,GL,LSHELL,JXBEG,JXMID,JXEND,JCORE,
     *        JENV,TLUMX,TRIT,TRIL,PS,TS,RS,CFENV,FTRI,HSTOT,OMEGA,
C      *        LPUNCH,FP,FT,ETA2,R0,HJM,HI,SJTOT,SKEROT,HS2,NK)  ! KC 2025-05-31
     *        LPUNCH,FP,FT,ETA2,R0,HJM,HI,SJTOT,SKEROT,HS2,CMIXL,XMSOL,COMPMIX)
       LPLAST = .FALSE.

C MHP 10/24 GENERALIZED STOP CONDITIONS
C     IF EVOLVING TO A GIVEN AGE AND AGE IS REACHED, KIND CARD IS DONE
C       IF(LENDAG(NK).AND.ENDAGE(NK)-DAGE*1.0D9.LE.1.0D0)GOTO 110
       IF(LENDAG(NK).AND.ENDAGE(NK).GT.0.0D0 .AND.
     *   (ENDAGE(NK)-DAGE*1.0D9).LE.1.0D0)GOTO 110
C MHP 10/24 CHECK ALL STOP CONDITIONS, EXIT IF ANY SATISFIED
         LEND_KIND = .FALSE.
         IF(LENDAG(NK).AND.END_DCEN(NK).GT.0.0D0 .AND.
     *        HCOMP(12,1).LT.END_DCEN(NK))THEN
            WRITE(*,104)HCOMP(12,1),END_DCEN(NK)
 104        FORMAT('CENTRAL D ',E12.4,' BELOW STOP VALUE ',E12.4)
            LEND_KIND =.TRUE.
         ENDIF
         IF(LENDAG(NK).AND.END_XCEN(NK).GT.0.0D0 .AND.
     *        HCOMP(1,1).LT.END_XCEN(NK))THEN
            WRITE(*,105)HCOMP(1,1),END_XCEN(NK)
 105        FORMAT('CENTRAL X ',E12.4,' BELOW STOP VALUE ',E12.4)
            LEND_KIND =.TRUE.
         ENDIF
         IF(LENDAG(NK).AND.END_YCEN(NK).GT.0.0D0 .AND.
     *        HCOMP(2,1).LT.END_YCEN(NK))THEN
            WRITE(*,106)HCOMP(2,1),END_YCEN(NK)
 106        FORMAT('CENTRAL Y ',E12.4,' BELOW STOP VALUE ',E12.4)
            LEND_KIND =.TRUE.
         ENDIF
C IF EXITING, SET I/O FLAGS PROPERLY AND EXIT LOOP
         IF(LEND_KIND)THEN
            LPULSE = LSAVPU
            LSOUND = .TRUE.
            LPRT0 = .TRUE.
            GOTO 110
         ENDIF
C TEST IF MODEL IS NEAR DESIRED Teff AND L. IF NOT RESCALE AND TRY AGAIN.
         IF (LCALST .AND. .NOT. LSTAR) THEN
            IF(MOD(NK,2).EQ.0)THEN
             IF(MODELN.EQ.1) THEN
                TEFFI = 10.0D0**TEFFL
             ELSE
                CALL CHKSCAL(BL, TEFFL, DAGE, NK,ALRI,LSTAR,LPASSR)
                IF(LPASSR) GOTO 200
             END IF
          ENDIF
       ENDIF

C END OF RUN
  100    CONTINUE

C G Somers 11/14, CHANGE CALL TO PUTSTORE INSTEAD OF WRTLST.
C STORE LAST MODEL IN ISTOR IF LSTORE, LSTPCH, AND LPUNCH ARE .TRUE.
  110    IF(LSTORE.AND.LSTPCH.AND.LPUNCH) THEN
          CALL PUTSTORE(HCOMP,HD,HL,HP,HR,HS,HT,LC,TRIT,TRIL,PS,TS,RS,
     *           CFENV,FTRI,TLUMX,JCORE,JENV,MODEL,M,SMASS,TEFFL,BL,HSTOT,
     *           DAGE,DDAGE,OMEGA,HS1,ETA2,R0,FP,FT,HJM,HI,CMIXL,XMSOL,COMPMIX)
            LPUNCH = .FALSE.
       ENDIF
C 110  CONTINUE
C G Somers END

C MHP 1/93 CHECK AUTOMATIC CALIBRATATION OF SOLAR MODEL.
c MHP 5/96 changed solar calibration to perform solar models in 3 kind cards
         IF(LCALS)THEN
C JVS Turn off calcad - speeds things up
            LADON=.FALSE.
            IF(MOD(NK,3).EQ.0)THEN
               RLL = 0.5D0*(BL+CLSUNL-C4PIL-CSIGL-4.0D0*TEFFL)-CRSUNL
C MHP 06/13 Add solar Z/X to observables
               SOLZX = HCOMP(3,M)/HCOMP(1,M)
               CALL CHKCAL(BL,RLL,NK,SOLZX,DLDX,DRDX,DLDA,DRDA,
     *                     LSOL)
C               CALL CHKCAL(BL,RLL,NK)
               lptime = lptimesv  ! Restore LPTIME to original value for next cycle
               kttau  = kttausv    ! Restore KTTAU to original value for next cycle
               IF(LSOL) THEN
                  GO TO 250
               ELSE
c MHP 8/96 added counter for # of runs needed for calibration
                  ICONV = ICONV + 1
C MHP 6/97 STOP AFTER 10 ATTEMPTS AT CALIBRATION
c                  IF(ICONV.GE.11) GOTO 250
                  IF(ICONV.GE.15) GOTO 250
                  IF (LPULSE) THEN
C DBG 6/93 Need to delete pulse output because have not got ultimate
C model yet.
C MHP 8/25 Replaced delete file with rewind file. This is functionally the same and avoids the need to pass the character string for the file name from parmin.
                     REWIND(IOPMOD)
                     REWIND(IOPENV)
                     REWIND(IOPATM)
C                     CLOSE(IOPMOD, STATUS='DELETE')
C                     CLOSE(IOPENV, STATUS='DELETE')
C                     CLOSE(IOPATM, STATUS='DELETE')
C                     OPEN(IOPMOD, FILE=FPMOD,STATUS='UNKNOWN',
C     *                    FORM='FORMATTED')
C                     OPEN(IOPENV, FILE=FPENV,STATUS='UNKNOWN',
C     *                    FORM='FORMATTED')
C                     OPEN(IOPATM, FILE=FPATM,STATUS='UNKNOWN',
C     *                    FORM='FORMATTED')
                  END IF
               END IF
            ENDIF
         ENDIF

C DBG 12/94 NO MORE RUNS NEEDED. HAVE CALIBRATED STELLAR MODEL
         IF(LCALST .AND. LSTAR.AND.(MOD(NK,2).EQ.0)) GOTO 250

C END RUN LOOP
 200  CONTINUE
C EXIT RUN LOOP
 250  CONTINUE

C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option
      IF(LCALS .AND. LSNU .AND. LSOL)THEN
         REWIND(ILAST)
         REWIND(IFIRST)
         REWIND(IDEBUG)
         REWIND(ITRACK)
         REWIND(ISHORT)
         REWIND(IMODPT)
         REWIND(ISTOR)

         ZTOX = HCOMP(3,M)/HCOMP(1,M)
C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option
C NUMERICAL DATA : #OF RUNS NEEDED FOR A CONVERGED MODEL, INITIAL X
C AND ALPHA, FINAL DL/DX,DR/DX,DL/D ALPHA, DR/D ALPHA
         WRITE(ISNU,1518)ICONV,XGUESS,AGUESS,DLDX,DRDX,DLDA,DRDA
 1518    FORMAT(1X,I2,2F10.6,1P4E11.4)
C NEUTRINO FLUXES (SEE ENGEB FOR DETAILS)
         WRITE(ISNU, 1516) CLSNU,GASNU,(FLUXTOT(I),I=1,10)
 1516    FORMAT(1X,2F8.3,1P10E10.3)
C SUMMARY OF STRUCTURE : TC, RHOC, PC, XC, ZC (ADD MU C)
         TCEN = 10.0D0**(TCENTER-6.0D0)
         PCEN = 10.0D0**(PCENTER-17.0D0)
         DCEN = 10.0D0**DCENTER
         WRITE(ISNU, 1517)TCEN,DCEN,PCEN,HCOMP(1,1),HCOMP(3,1)
 1517    FORMAT(1X,F7.3,F7.2,F6.3,2F8.5)
C INITIAL ALPHA,Y,Z,ALPHA; FINAL R, L
         YINI = 1.0D0 - RESCAL(2,NK-2) - RESCAL(3,NK-2)
         ZINI = RESCAL(3,NK-2)
         WRITE(ISNU,1521)CMIXLA(NK),YINI,ZINI,BL,RLL
 1521    FORMAT(F7.4,2F8.5,1P2E10.3)
C CZ DEPTH (R,M), SURFACE Y, Z, Z/X (ADD T CZ BASE, RHO CZ BASE)
         WRITE(ISNU,1522)CZsurf_R,CZsurf_M,HCOMP(2,M),HCOMP(3,M),ZTOX
 1522    FORMAT(F8.5,F9.6,2F8.5,F9.6)
C ENERGY GENERATION FRACTIONS PP I,II,III,CNO,EGRAV
         WRITE(ISNU,1523)(TLUMX(J),J=1,4),TLUMX(7)
 1523    FORMAT(1P5E10.3)
C 9/24/26 MHP via Claude
C code changed to remove the Monte Carlo option
      ENDIF

      STOP
      END
