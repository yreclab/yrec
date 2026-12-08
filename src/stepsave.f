C
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C STEPSAVE - Keep the model at the start of a time step, and put it back
C            when the step fails to converge, so that MAIN can retry
C            the step with a smaller time step (MAIN, label 15).
C
C Called from MAIN only: with LRESTORE false just before label 15, at
C the start of each step, to save; with LRESTORE true at label 15, when
C the step is to be retried, to restore.  The saved copies are SAVEd
C locals of this routine.  MAIN's own variables are its arguments; the
C module variables (the previous model in OLDMOD_MOD and ENTROP_MOD,
C JCZ, TAUCZ, SAGE, LMDOT, and LDIFY) are reached by USE.  The
C end-of-card flags LSOUND and LPULSE are saved earlier in the step, so
C MAIN keeps and restores them itself.
C
C 12/07/26 KC via Claude
C code added for the step retry, so that main.f holds only the two
C calls and the retry's logic.
C$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
      SUBROUTINE STEPSAVE(LRESTORE,HCOMP,HD,HG,HI,HJM,HKEROT,HKEROTO,
     *       HL,HP,HPP,HR,HS,HS1,HS2,HT,HTT,HHC,OMEGA,QIW,R0,ETA2,FP,FT,
     *       CFENV,TLUMX,TRIL,TRIT,PS,TS,RS,ESTORE,V,BL,DAGE,DDAGE,
     *       DELTS,DELTS0,DELTSH,FTRI,HSTOT,SJTOT,SKEROT,SMASS,TEFFL,
     *       VEL,SENVOLD,MXZONE,MXZON0,MRZONE,ISTORE,JCORE,JENV,M,
     *       MODEL,NZONE,NRZONE,JXBEG,JXEND,JXMID,LC,LNEW,LSHELL,LRESET)
      USE DIMENSIONS_MOD
      USE ENTROP_MOD
      USE OLDMOD_MOD
      USE DEUTER_MOD
      USE OVRTRN_MOD
      USE DISK_MOD
      USE NMLPAR_MOD
      IMPLICIT NONE
      LOGICAL*4 LRESTORE
C MAIN's variables, as MAIN declares them.
      REAL*8 HCOMP(15,JSON),HD(JSON),HG(JSON),HI(JSON),HJM(JSON),
     *       HKEROT(JSON),HKEROTO(JSON),HL(JSON),HP(JSON),HPP(JSON),
     *       HR(JSON),HS(JSON),HS1(JSON),HS2(JSON),HT(JSON),HTT(JSON),
     *       HHC(JSON),OMEGA(JSON),QIW(JSON),R0(JSON),ETA2(JSON),
     *       FP(JSON),FT(JSON),CFENV(9),TLUMX(8),TRIL(3),TRIT(3),PS(3),
     *       TS(3),RS(3),ESTORE(4),V(12),BL,DAGE,DDAGE,DELTS,DELTS0,
     *       DELTSH,FTRI,HSTOT,SJTOT,SKEROT,SMASS,TEFFL,VEL,SENVOLD
      INTEGER MXZONE(12,2),MXZON0(12,2),MRZONE(13,2),ISTORE,JCORE,
     *       JENV,M,MODEL,NZONE,NRZONE,JXBEG,JXEND,JXMID
      LOGICAL*4 LC(JSON),LNEW,LSHELL,LRESET
C The saved copies.
      REAL*8 HCOMPSV(15,JSON),HDSV(JSON),HGSV(JSON),HISV(JSON),
     *       HJMSV(JSON),HKEROTSV(JSON),HKEROTOSV(JSON),HLSV(JSON),
     *       HPSV(JSON),HPPSV(JSON),HRSV(JSON),HSSV(JSON),HS1SV(JSON),
     *       HS2SV(JSON),HTSV(JSON),HTTSV(JSON),HHCSV(JSON),
     *       OMEGASV(JSON),QIWSV(JSON),R0SV(JSON),ETA2SV(JSON),
     *       FPSV(JSON),FTSV(JSON),CFENVSV(9),TLUMXSV(8),TRILSV(3),
     *       TRITSV(3),PSSV(3),TSSV(3),RSSV(3),ESTORESV(4),VSV(12),
     *       HTT0SV(JSON),HPP0SV(JSON),HLL0SV(JSON),HRR0SV(JSON),
     *       HPOSV(JSON),HTOSV(JSON),HROSV(JSON),HLOSV(JSON),
     *       HDOSV(JSON),HCOMPPSV(15,JSON),HSSSV(JSON),BLSV,DAGESV,
     *       DDAGESV,DELTSSV,DELTS0SV,DELTSHSV,FTRISV,HSTOTSV,SJTOTSV,
     *       SKEROTSV,SMASSSV,TEFFLSV,VELSV,SENVOLDSV,TEFFLOSV,
     *       HLSUROSV,TAUCZSV,SAGESV
      INTEGER MXZONESV(12,2),MXZON0SV(12,2),MRZONESV(13,2),ISTORESV,
     *       JCORESV,JENVSV,MSV,MODELSV,NZONESV,NRZONESV,JXBEGSV,
     *       JXENDSV,JXMIDSV,JCZSV
      LOGICAL*4 LCSV(JSON),LCOSV(JSON),LCZOSV(JSON),LNEWSV,LSHELLSV,
     *       LMDOTSV,LDIFYSV,LRESETSV
      SAVE

      IF(.NOT.LRESTORE) THEN
         HCOMPSV = HCOMP
         HDSV = HD
         HGSV = HG
         HISV = HI
         HJMSV = HJM
         HKEROTSV = HKEROT
         HKEROTOSV = HKEROTO
         HLSV = HL
         HPSV = HP
         HPPSV = HPP
         HRSV = HR
         HSSV = HS
         HS1SV = HS1
         HS2SV = HS2
         HTSV = HT
         HTTSV = HTT
         HHCSV = HHC
         OMEGASV = OMEGA
         QIWSV = QIW
         R0SV = R0
         ETA2SV = ETA2
         FPSV = FP
         FTSV = FT
         CFENVSV = CFENV
         TLUMXSV = TLUMX
         TRILSV = TRIL
         TRITSV = TRIT
         PSSV = PS
         TSSV = TS
         RSSV = RS
         ESTORESV = ESTORE
         VSV = V
         HTT0SV = HTT0
         HPP0SV = HPP0
         HLL0SV = HLL0
         HRR0SV = HRR0
         HPOSV = HPO
         HTOSV = HTO
         HROSV = HRO
         HLOSV = HLO
         HDOSV = HDO
         HCOMPPSV = HCOMPP
         HSSSV = HSS
         BLSV = BL
         DAGESV = DAGE
         DDAGESV = DDAGE
         DELTSSV = DELTS
         DELTS0SV = DELTS0
         DELTSHSV = DELTSH
         FTRISV = FTRI
         HSTOTSV = HSTOT
         SJTOTSV = SJTOT
         SKEROTSV = SKEROT
         SMASSSV = SMASS
         TEFFLSV = TEFFL
         VELSV = VEL
         SENVOLDSV = SENVOLD
         TEFFLOSV = TEFFLO
         HLSUROSV = HLSURO
         MXZONESV = MXZONE
         MXZON0SV = MXZON0
         MRZONESV = MRZONE
         ISTORESV = ISTORE
         JCORESV = JCORE
         JENVSV = JENV
         MSV = M
         MODELSV = MODEL
         NZONESV = NZONE
         NRZONESV = NRZONE
         JXBEGSV = JXBEG
         JXENDSV = JXEND
         JXMIDSV = JXMID
         LCSV = LC
         LCOSV = LCO
         LCZOSV = LCZO
         LNEWSV = LNEW
         LSHELLSV = LSHELL
         JCZSV = JCZ
         TAUCZSV = TAUCZ
         SAGESV = SAGE
         LMDOTSV = LMDOT
         LDIFYSV = LDIFY
         LRESETSV = LRESET
      ELSE
         HCOMP = HCOMPSV
         HD = HDSV
         HG = HGSV
         HI = HISV
         HJM = HJMSV
         HKEROT = HKEROTSV
         HKEROTO = HKEROTOSV
         HL = HLSV
         HP = HPSV
         HPP = HPPSV
         HR = HRSV
         HS = HSSV
         HS1 = HS1SV
         HS2 = HS2SV
         HT = HTSV
         HTT = HTTSV
         HHC = HHCSV
         OMEGA = OMEGASV
         QIW = QIWSV
         R0 = R0SV
         ETA2 = ETA2SV
         FP = FPSV
         FT = FTSV
         CFENV = CFENVSV
         TLUMX = TLUMXSV
         TRIL = TRILSV
         TRIT = TRITSV
         PS = PSSV
         TS = TSSV
         RS = RSSV
         ESTORE = ESTORESV
         V = VSV
         HTT0 = HTT0SV
         HPP0 = HPP0SV
         HLL0 = HLL0SV
         HRR0 = HRR0SV
         HPO = HPOSV
         HTO = HTOSV
         HRO = HROSV
         HLO = HLOSV
         HDO = HDOSV
         HCOMPP = HCOMPPSV
         HSS = HSSSV
         BL = BLSV
         DAGE = DAGESV
         DDAGE = DDAGESV
         DELTS = DELTSSV
         DELTS0 = DELTS0SV
         DELTSH = DELTSHSV
         FTRI = FTRISV
         HSTOT = HSTOTSV
         SJTOT = SJTOTSV
         SKEROT = SKEROTSV
         SMASS = SMASSSV
         TEFFL = TEFFLSV
         VEL = VELSV
         SENVOLD = SENVOLDSV
         TEFFLO = TEFFLOSV
         HLSURO = HLSUROSV
         MXZONE = MXZONESV
         MXZON0 = MXZON0SV
         MRZONE = MRZONESV
         ISTORE = ISTORESV
         JCORE = JCORESV
         JENV = JENVSV
         M = MSV
         MODEL = MODELSV
         NZONE = NZONESV
         NRZONE = NRZONESV
         JXBEG = JXBEGSV
         JXEND = JXENDSV
         JXMID = JXMIDSV
         LC = LCSV
         LCO = LCOSV
         LCZO = LCZOSV
         LNEW = LNEWSV
         LSHELL = LSHELLSV
         JCZ = JCZSV
         TAUCZ = TAUCZSV
         SAGE = SAGESV
         LMDOT = LMDOTSV
         LDIFY = LDIFYSV
         LRESET = LRESETSV
      ENDIF

      RETURN
      END
