C
C$$$$$$GETFC
C
      SUBROUTINE GETFC(HD,HRU,HV,IMIN,IMAX,OMEGA,VFC)
C 10/15/26 MHP via Claude
C code changed to take JSON from DIMENSIONS_MOD instead of declaring
C PARAMETER(JSON=5000) here.
      USE DIMENSIONS_MOD
C 10/14/26 MHP via Claude
C code changed to convert COMMON/INTVAR/ into INTVAR_MOD.
      USE INTVAR_MOD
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
      REAL*8 ALPHA,DR2VM,DR2VP,DRHOR2,DUDR,FTEST,FX,HD,HRU,HV,OMEGA,
     *       RHOR,V,VFC,VM,VP,WM
      INTEGER I,IMAX,IMIN

C 10/13/26 MHP via Claude
C VFC is now a dummy argument, formerly COMMON/VARFC/.
      DIMENSION VFC(JSON)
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
C 10/13/26 MHP via Claude
C code changed to replace COMMON/VARFC/ with an explicit argument: seculr.f
C clears VFC, GETFC fills it and CODIFF reads it, all inside seculr.f's
C call tree, so seculr.f now owns the storage.
      DIMENSION HD(JSON),HRU(JSON),HV(JSON),
     *          OMEGA(JSON),ALPHA(JSON),V(JSON)
      SAVE
C INPUT VARIABLES :
C HD - LOG10 OF DENSITY(GM/CM**3) AT ZONE CENTERS.
C RM - UNLOGGED RUN OF RADII AT ZONE EDGES.
C HRU - UNLOGGED RUN OF RADII AT ZONE CENTERS.
C HV - UNLOGGED RUN OF DIFFUSION VELOCITIES AT ZONE EDGES.
C IMIN,IMAX - STARTING AND ENDING SHELLS.
C OMEGA - RUN OF ANGULAR VELOCITIES AT ZONE CENTERS.
C OUTPUT VARIABLE :
C VFC - RATIO OF DIFFUSION COEFFICIENT FOR MIXING TO THAT FOR
C       ANGULAR MOMENTUM TRANSPORT.
C THIS SUBROUTINE SOLVES FOR THE VARIABLE FC USING THE
C PRESCRIPTION OF ZAHN (1992).
C FC = MIN (1, C/30*U/(2V-ALPHA*U), WHERE ALPHA=1/2 D(LN J/M)/D LN R
C AND V = 1/(6*RHO*R) *D/DR(RHO* R**2 * U) (U = DIFFUSION VELOCITY).
C
C IF FC = 0, SKIP CALCULATION (NO MIXING).

      IF(FC.LE.0.0D0)THEN
         DO I = IMIN,IMAX
            VFC(I) = 0.0D0
         END DO
         GOTO 9999
      ENDIF
C DETERMINE ALPHA.
C 11/09/26 KC via Claude
C code changed to include the factor 1/2 of the comment's
C ALPHA=1/2 D(LN J/M)/D LN R.
      DO I = IMIN,IMAX
         WM = 0.5D0*(OMEGA(I)+OMEGA(I-1))
C        ALPHA(I) = (OMEGA(I)*HRU(I)**2-OMEGA(I-1)*HRU(I-1)**2)/
         ALPHA(I) = 0.5D0*(OMEGA(I)*HRU(I)**2-OMEGA(I-1)*HRU(I-1)**2)/
     *              (HRU(I)-HRU(I-1))/(WM*RM(I))
      END DO
C DETERMINE 2V.
      FX = (HRU(IMIN)-RM(IMIN))/(RM(IMIN+1)-RM(IMIN))
      VM = HV(IMIN)+FX*(HV(IMIN+1)-HV(IMIN))
      DR2VM = EXP(CLN*HD(IMIN))*HRU(IMIN)**2*VM
      DO I = IMIN + 1, IMAX - 1
         FX = (HRU(I)-RM(I))/(RM(I+1)-RM(I))
         VP = HV(I)+FX*(HV(I+1)-HV(I))
         DR2VP = EXP(CLN*HD(I))*HRU(I)**2*VP
         RHOR = DM(I)*RM(I)
         V(I) = CC13*(DR2VP-DR2VM)/RHOR/(HRU(I)-HRU(I-1))
         DR2VM = DR2VP
      END DO
C FOR FIRST AND LAST SHELLS, CALCULATE U*D/DR(RHO*R**2) AND ASSUME
C DU/DR = VALUE DERIVED FROM THE LAST NEIGHBOR SHELL WITH NONZERO V.
      RHOR = DM(IMIN)*RM(IMIN)
      DRHOR2 = (EXP(CLN*HD(IMIN))*HRU(IMIN)**2 -
     *         EXP(CLN*HD(IMIN-1))*HRU(IMIN-1)**2)/
     *         (HRU(IMIN) - HRU(IMIN-1))
      DUDR = (HV(IMIN+1)-HV(IMIN))/(RM(IMIN+1)-RM(IMIN))
      V(IMIN) = CC13*(HV(IMIN)*DRHOR2/RHOR + RM(IMIN)*DUDR)
      RHOR = DM(IMAX)*RM(IMAX)
      DRHOR2 = (EXP(CLN*HD(IMAX))*HRU(IMAX)**2 -
     *         EXP(CLN*HD(IMAX-1))*HRU(IMAX-1)**2)/
     *         (HRU(IMAX) - HRU(IMAX-1))
      DUDR = (HV(IMAX)-HV(IMAX-1))/(RM(IMAX)-RM(IMAX-1))
      V(IMAX) = CC13*(HV(IMAX)*DRHOR2/RHOR + RM(IMAX)*DUDR)
C NOW COMPUTE RUN OF FC; THIS ASSUMES THAT FC = SAME FOR ALL
C MECHANISMS AND IS LIMITED TO A MAXIMUM OF 1.
      DO I = IMIN,IMAX
         IF(HV(I).LE.0.0D0)THEN
            VFC(I) = 0.0D0
         ELSE
            FTEST = MAX(ABS(V(I)-ALPHA(I)*HV(I))/HV(I),FC)
            VFC(I) = FC/FTEST
         ENDIF
      END DO
 9999 CONTINUE

      RETURN
      END
