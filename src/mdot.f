C
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C MASS LOSS ROUTINE
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
      SUBROUTINE MDOT(DELTS,HCOMP,HD,HJM,HP,HR,HS,HS1,HS2,HSTOT,
     *                HT,JENV,LNEW,M,OMEGA,RMU,RTOT,SMASS,DMDT,
     *                EACC,ETHAV,SUMDM,SENVOLD)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/MASSCHG2/ into MASSCHG2_MOD.
      USE MASSCHG2_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DISK/ into DISK_MOD.
      USE DISK_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/DEUTER/ into DEUTER_MOD.
      USE DEUTER_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/COMP/ into COMP_MOD.
      USE COMP_MOD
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
      REAL*8 ABUND,BETA,CJNEW,CJTOT,D,DELJ,DELM,DELTS,DLNM,DLOGEN,DLOGR,
     *       DMCZ,DMCZT,DMDT,DMSUN,DMSUN0,DMWMAX,DMWSUN,DTCZ,DTENV,
     *       DTMAX,DTTOT,EACC,ETHAV,ETHNEW,F1,F2,FAC,FACR,FX,HCOMP,HD,
     *       HJM,HP,HR,HS,HS1,HS2,HSTOT,HSTOT1,HSTOT2,HT,OMEGA,P,RATE,
     *       RATIO,RB,RINIT,RMU,RNEW,RTOT,SENVOLD,SMASS,SUMDM,SURFI,T,
     *       CJSUM,DMJ,SUMM,SUMX,
     *       TEST,WSURF
      INTEGER I,J,JENV,M
      LOGICAL*4 LDONE,LNEW
C 9/25/26 MHP via Claude
C code changed to merge COMMON/CONST/, COMMON/CONST1/, COMMON/CONST2/,
C and COMMON/CONST3/ into a single COMMON/CONSTANTS/
C 9/24/26 MHP via Claude
C code changed to remove dead CMIXL from COMMON/CONST3/; it is now
C passed as an explicit argument where actually used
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
C mhp 8/10 added option to scale mass loss rate by rotation; requires rotating model
C KC 2025-05-30 reordered common block elements
C       COMMON/MASSCHG3/LSOLWIND,DMSUN,DMWSUN,DMWMAX
C 10/12/26 MHP via Claude
C code changed to drop COMMON/MASSCHG3/ entirely.  mdot.f was its only
C declaring file once LSOLWIND moved to the consolidated block, so
C DMSUN, DMWSUN and DMWMAX are now locals.  They are given an explicit
C zero below rather than relying on static storage happening to be
C zeroed, which makes the guarded branch provably inert until these
C three are given a real source.
      DATA DMSUN,DMWSUN,DMWMAX/3*0.0D0/
      DIMENSION HCOMP(15,JSON),HS(JSON),HS1(JSON),HS2(JSON),
     *          HT(JSON),HJM(JSON),OMEGA(JSON),HR(JSON),
     *          HP(JSON),HD(JSON)
      SAVE
      SENVOLD = HS(M) - HSTOT
C MHP 8/10- CHECK FOR SCALED SOLAR WIND MASS LOSS
C 10/12/26 MHP via Claude
C BUG FIX: added the DMWSUN guard below.  DMSUN, DMWSUN and DMWMAX are
C set NOWHERE in the code -- no assignment, no DATA statement, and no
C namelist entry in any of the 315 input files -- and COMMON/MASSCHG3/ is
C declared only here, so all three are permanently zero.  The branch
C therefore evaluated (OMEGA(M)/0)**2, and DMDT = 0*Infinity = NaN.
C
C It has never fired, for two separate reasons: parmin.f's
C COMMON/MASSCHG3/ declaration is commented out (two variants, both
C inactive), so the PHYSICS namelist's LSOLWIND is a local there and its
C value never reaches this routine, where LSOLWIND is itself never
C written and so always .FALSE.; and every one of the 315 namelists sets
C LMDOT = .FALSE., which makes MASSLOSS return before calling MDOT.
C
C That matters because the namelist consolidation will put LSOLWIND in
C the shared block and so repair the propagation.  Nine namelists set
C LSOLWIND = .TRUE. and all nine also set LROT = .TRUE., so without this
C guard they would start entering the branch and taking a NaN mass-loss
C rate.  The option stays inert until DMSUN/DMWSUN/DMWMAX are given a
C source, which is a separate decision for the experimental mass-loss
C code.
      IF(LSOLWIND .AND. LROT .AND. DMWSUN.GT.0.0D0) THEN
         F1 = (OMEGA(M)/DMWSUN)**2
         F2 = (DMWMAX/DMWSUN)**2
         DMDT = DMSUN*MIN(F1,F2)
         WRITE(*,*)OMEGA(M),DMDT
      ENDIF
C      LMDOT = .TRUE.
C      DMDT = 4.0D-10
C MAXIMUM FRACTION OF CZ MASS REMOVED PER TIMESTEP
C      FRAC = 0.1D0
C      IF(.NOT.LMDOT)GOTO 9999
C CONVERT FROM SOLAR MASSES/YEAR TO GM/SEC
      RATE = ABS(DMDT)*CMSUN/CSECYR
C THE SUM OF THE MASSES OF ALL SHELLS (E.G. TO JENV - 1)
C SHOULD BE USED RATHER THAN THE SUM OF THE MASSES DOWN
C TO THE MIDPOINT OF THE BOTTOM SHELL
C      DMCZT = 10.0D0**HSTOT - HS1(JENV)
      DMCZT = SUMDM
C COMPUTE MASS OF SURFACE CONVECTION ZONE BELOW FITTING POINT
C 11/09/26 KC via Claude
C code changed to say why the run stops when there is no surface
C convection zone.
C     IF(JENV.EQ.M) STOP911
      IF(JENV.EQ.M) THEN
         WRITE(*,*)'MDOT: NO SURFACE CONVECTION ZONE; STOPPED'
         STOP 911
      ENDIF
      IF(JENV.GT.1) THEN
         DMCZ = HS1(M) - HS1(JENV)
      ELSE
         DMCZ = HS1(M)
      ENDIF
C COMPUTE MAXIMUM TIMESTEP BASED ON NOT REMOVING TOO MUCH MASS FROM THE
C SURFACE CZ (FCZDMDT) OR AS A FRACTION OF THE TOTAL MASS (FTOTDMDT)
C 10/29/26 MHP via Claude: no mass-change limit for a zero rate (these
C divided by zero).
      IF(RATE.GT.0.0D0)THEN
         DTTOT = FTOTDMDT*SMASS*CMSUN/RATE
         DTCZ = FCZDMDT*DMCZ/RATE
         DTMAX = MIN(DTTOT,DTCZ)
      ELSE
         DTMAX = DELTS
      ENDIF
C RESTRICT TIMESTEP TO ADD NO MORE THAN 1/2 OF THE CURRENT MASS
C BEYOND THE FITTING POINT TO THE STAR.
      IF(RATE.GT.0.0D0)THEN
         DTENV = 0.5D0*(10.0D0**HSTOT-10.0D0**HS(M))/RATE
         DTMAX = MIN(DTMAX,DTENV)
      ENDIF
      IF(DTMAX.LT.DELTS)THEN
         WRITE(*,10)DELTS,DTMAX
 10      FORMAT(' TIMESTEP REDUCED FOR MASS LOSS - OLD,NEW',1P2E12.3)
         DELTS = DTMAX
      ENDIF
C mhp 8/10 turn mass loss off when disk exhausted only when dm /dt > 0, e.g. accretion
      IF(LDISK .AND. DMDT.GT.0.0D0)THEN
         TEST = SAGE + 1.0d-9*DELTS/CSECYR
         IF(TEST.GT.TDISK)THEN
            DELTS = (TDISK-SAGE)*1.0D9*CSECYR
            LDONE = .TRUE.
         ELSE
            LDONE = .FALSE.
         ENDIF
      ELSE
         LDONE = .FALSE.
      ENDIF
C FINAL AMOUNT OF MASS LOSS INFERRED IN CGS UNITS.
      DELM = DMDT*CMSUN*DELTS/CSECYR
C COMPUTE THE MEAN THERMAL ENERGY
C CONTENT OF THE CONVECTION ZONE FOR MODELS WITH ACCRETION.
      IF(DELM.GT.0.0D0)THEN
         ETHNEW = (EACC*DELM + ETHAV*SUMDM)/(DELM+SUMDM)
         FAC = LOG10(ETHNEW/ETHAV)
C         WRITE(*,912) JENV,EACC,ETHAV,ETHNEW,FAC,SUMDM,DELM
C 912     FORMAT(I5,1P6E12.3)
C OVERALL SCALE FACTOR IN R
         T = 10.0D0**HT(JENV)
         P = 10.0D0**HP(JENV)
         D = 10.0D0**HD(JENV)
         BETA = 1.0D0- (CA3*T**4/P)
         RMU = P*BETA/(D*T)
C         DLOGEN = (DELM/DMCZ)*(SACC-SCEN)/RMU
         DLOGEN = (DELM/DMCZ)*SCEN/RMU
C         DLNM = LOG(DMCZ+DELM)-LOG(DMCZ)
         DLNM = 0.0D0
         DLOGR = (CC23*DLOGEN - CC13*DLNM)/CLN
         DLOGT = DLNM/CLN - DLOGR
         DLOGP = 2.0D0*DLNM/CLN -4.0D0*DLOGR
C         WRITE(*,*)DLOGR,DLOGP,DLOGT
         IF(JENV.EQ.1)THEN
            DO J = JENV,M
               HR(J) = HR(J)+DLOGR
               HP(J) = HP(J)+DLOGP
               HT(J) = HT(J)+DLOGT
            END DO
         ELSE
            HP(JENV) = HP(JENV)+DLOGP
            HT(JENV) = HT(JENV)+DLOGT
            RB = 10.0D0**HR(JENV)
            FACR = 10.0D0**DLOGR
            DO J = JENV+1,M
               RINIT = 10.0D0**HR(J)
               RNEW = RB+FACR*(RINIT-RB)
               HR(J) = LOG10(RNEW)
            END DO
         ENDIF
C         DO J = JENV,M
C            HT(J) = HT(J) + FAC
C         END DO
C         WRITE(*,*)HT(15),HT(16),HT(17)
      ENDIF
C FOR MODELS WITH ROTATION AND MASS LOSS REMOVE ANGULAR MOMENTUM.
C IN THIS CASE WE ASSUME A THERMAL WIND WHERE THE SURFACE MATTER
C CARRIES AWAY ONLY ITS LOCAL ANGULAR MOMENTUM PER UNIT MASS.
      IF(LROT .AND. DELM.LT.0.0D0)THEN
C MOMENT OF INERTIA PER UNIT MASS AT THE SURFACE.
         SURFI = 2.0D0/3.0D0 * RTOT**2
         IF(WALPCZ.GE.0.0D0)THEN
C SOLID BODY CZ ROTATION
            DELJ = OMEGA(M)*SURFI*DELM
         ELSE IF(WALPCZ.LE.-2.0D0)THEN
C CONSTANT J/M
            DELJ = HJM(M)*DELM
         ELSE
C 10/29/26 MHP via Claude
C Extrapolate with the law WCZ imposes, OMEGA = C*R**WALPCZ, so
C WSURF = OMEGA(M)*(RTOT/R(M))**WALPCZ.  The old form had the ratio
C inverted, so for WALPCZ = -1 the surface spun faster than R(M).
            WSURF = OMEGA(M)*(RTOT/10.0D0**HR(M))**WALPCZ
            DELJ = WSURF*SURFI*DELM
         ENDIF
C  FIND TOTAL STARTING ANGULAR MOMENTUM OF C.Z.
         CJTOT = HJM(JENV)*HS2(JENV)
         DO J = JENV+1,M
            CJTOT = CJTOT + HJM(J)*HS2(J)
         END DO
         CJNEW = (CJTOT+DELJ)
         WRITE(*,22)DELM,DELJ,OMEGA(M),CJNEW,CJTOT,DMCZT
 22      FORMAT(1P6E13.4)
C 10/29/26 MHP via Claude
C J/M used to be scaled here by CJNEW/CJTOT, before the shell masses
C shrank below.  Shrinking them at that J/M removed a further
C <J/M>*|DELM|, so the zone lost DELJ plus that.  J/M is now scaled after
C the new shell masses are known, so the zone holds exactly CJNEW.
      ENDIF
C REMOVE OR ADD MASS IN THE CONVECTION ZONE.
C HS1 IS THE LOCATION OF THE ZONE CENTERS IN GM;
C HS IS THE BASE-10 LOG OF HS1
      IF(DELM.LT.0.0D0)THEN
         FX = (DMCZ + DELM)/DMCZ
C 10/29/26 MHP via Claude
C For a fully convective star DMCZ is HS1(M), the mass from the centre,
C so compress about the centre; compressing about HS1(1) moved HS1(M) by
C less than DELM.
C      WRITE(*,*)JENV,M,DMCZ,DELM,FX,HS1(M),HS(M)
         IF(JENV.EQ.1)THEN
            DO I = 1,M
               HS1(I) = FX*HS1(I)
               HS(I) = LOG10(HS1(I))
            END DO
         ELSE
            DO I = JENV+1,M
               HS1(I) = HS1(JENV)+FX*(HS1(I)-HS1(JENV))
               HS(I) = LOG10(HS1(I))
            END DO
         ENDIF
      ENDIF
C      WRITE(*,*)HS1(M),HS(M)
C CORRECT TOTAL MASS IN SOLAR UNITS (SMASS) AND
C LOG OF TOTAL MASS IN GRAMS (HSTOT,STOTAL)
      SMASS = SMASS + DELM/CMSUN
      SMASS0 = SMASS
      DMSUN0 = DELM/CMSUN
      WRITE(*,20)SMASS,DMSUN0
 20   FORMAT('MASS LOSS APPLIED - NEW M,DEL M',1P2E19.10)
      HSTOT1 = 10.0D0**HSTOT
      HSTOT2 = HSTOT1 + DELM
      HSTOT = LOG10(HSTOT2)
      STOTAL = HSTOT
C CORRECT MASS CONTENTS OF INDIVIDUAL SHELLS (HS2, IN GM)
C 10/29/26 MHP via Claude
C With JENV = 1 this read HS1(0).  The innermost shell runs from the
C centre to the midpoint of HS1(1) and HS1(2) (the HS1(0) = -HS1(1)
C convention HPOINT uses), so HS2(1) = (HS1(1)+HS1(2))/2.
      IF(JENV.EQ.1)HS2(1) = 0.5D0*(HS1(1)+HS1(2))
      DO I = MAX(JENV,2),M-1
       HS2(I) = 0.5D0*(HS1(I+1)-HS1(I-1))
      END DO
      HS2(M) = HSTOT2 - 0.5D0*(HS1(M)+HS1(M-1))
C 10/29/26 MHP via Claude: scale J/M on the new shell masses (see above).
      IF(LROT .AND. DELM.LT.0.0D0)THEN
         CJSUM = 0.0D0
         DO J = JENV,M
            CJSUM = CJSUM + HJM(J)*HS2(J)
         END DO
         RATIO = CJNEW/CJSUM
         DO J = JENV,M
            HJM(J) = HJM(J)*RATIO
         END DO
      ENDIF
C 07/02RESET SENV
      SENV = HS(M) - HSTOT
C RECOMPUTE SURFACE BOUNDRY CONDITION
      LNEW = .TRUE.
C REMIX THE SURFACE CONVECTION ZONE IF MDOT IS POSITIVE.
C      WRITE(*,911)DELM,DMCZT,COMPACC(12),HCOMP(12,M),
C     *            COMPACC(4),HCOMP(4,M)
C 911  FORMAT(1P6E12.3)
      IF(DELM.GT.0.0D0)THEN
C 10/29/26 MHP via Claude
C Mix by the zone's own mass-weighted abundances, sum(X dm), over the
C shells' masses before the accreted DELM was added to HS2(M).  The old
C form used the base shell's X for the whole zone with the mass DMCZT,
C which conserved species only if the zone was already uniform.
         DO I = 1,11
            SUMX = 0.0D0
            SUMM = 0.0D0
            DO J = JENV,M
               DMJ = HS2(J)
               IF(J.EQ.M)DMJ = DMJ - DELM
               SUMX = SUMX + HCOMP(I,J)*DMJ
               SUMM = SUMM + DMJ
            END DO
            ABUND = (SUMX+COMPACC(I)*DELM)/(SUMM+DELM)
            DO J = JENV,M
               HCOMP(I,J) = ABUND
            END DO
         END DO
         FMASSACC = DELM
      ENDIF
C  9999 CONTINUE
      IF(LDONE)LMDOT = .FALSE.
C      WRITE(*,*)M,HS(M),HSTOT
      RETURN
      END

