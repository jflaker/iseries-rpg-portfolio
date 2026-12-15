     F* -------------------------------------------------------- */            |
     F*        DATE WRITTEN        :  |05|11|2001|               */            |
     F*        WRITTEN BY          :  JEFF FLAKER                */            |
     F*        PROGRAM FUNCTION    :  REORGANIZE A FILE          */            |
     F*                                                          */            |
     F*        INTERFACE SECTION:                                */            |
     F*    RGZINQR     - MAIN PROGRAM                            */            |
     F*    RGZSBMCL    - SUBMIT REORG                            */            |
     F*    RGZINQD     - DISPLAY FILE                            */
     F*    RGZMONPF    - FILES WHICH MAY QUALIFY FOR REORG       */
     F*    RGZWRKPF    - WORK FILE ONLY                          */
     F*    RGZWRKLF    - WORK FILE ONLY (LOGICAL)                */
     F*************************************************************            |
     FRGZLIBPF  IF   E             DISK    USROPN
     F                                     INFDS(LIBINF)
     FRGZMONPF  IF   E           K DISK    USROPN
     F                                     INFDS(MONINF)
     FRGZWRKPF  UF A E           K DISK    USROPN
     F                                     RENAME(RGZWRKF:WRKPFM)
     FRGZWRKLF  IF   E           K DISK    USROPN
     F                                     RENAME(RGZWRKF:WRKLFM)
     FRGZINQD   CF   E             WORKSTN MAXDEV(*FILE)
     F                                     SFILE(BYMEMSFL:RRNMEM)
     F                                     SFILE(BYDELSFL:RRNPCT)
     D*************************************************************    ***     |
     D ARA             S             70    DIM(7) CTDATA PERRCD(1)
     D*************************************************************    ***     |
     D                SDS
     D*                     USER PROFILE
     D  USER                 254    263
     D*                     PROGRAM NAME
     D  PROG                   1     10
     D*
     D                 DS
     D  LIBFIL                 1     20
     D  LIBNAM                 1     10
     D  FILNAM                11     20
     D                 DS
     D  BRKDS                  1     20
     D  LIB                    1     10
     D  FIL                   11     20
     D MONINF          DS
     D  MONRCD               156    159B 0
     D LIBINF          DS
     D  LIBRCD               156    159B 0
     I*************************************************************    ***     |
     IWRKPFM
     I              DELRCD                      WKRCD
     I              LIBNAM                      WKLIBN
     I              FILNAM                      WKFILN
     I              MBRNAM                      WKMBRN
     IWRKLFM
     I              DELRCD                      WKRCD
     I              LIBNAM                      WKLIBN
     I              FILNAM                      WKFILN
     I              MBRNAM                      WKMBRN
     C********************************************************************     |
     C     WRKKEY        KLIST
     C                   KFLD                    WKLIBN
     C                   KFLD                    WKFILN
     C                   KFLD                    WKMBRN
     C*
     C     UPDKEY        KLIST
     C                   KFLD                    LNAME
     C                   KFLD                    FNAME
     C********************************************************************     |
     C* FIRST TIME ROUTINE
     C********************************************************************     |
     C                   MOVEL     ARA(6)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C*
     C                   MOVEL     ARA(7)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C*
     C                   MOVEL     ARA(1)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C*
     C     *IN99         IFEQ      *ON
     C                   MOVEL     ARA(5)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C                   ENDIF
     C*
     C                   MOVEL     ARA(2)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C*
     C                   OPEN      RGZLIBPF
     C     LIBRCD        IFEQ      0
     C                   CLOSE     RGZLIBPF
     C                   CALL      'RGZLIBR'
     C                   ENDIF
     C*
     C                   OPEN      RGZMONPF
     C                   OPEN      RGZWRKPF
     C                   OPEN      RGZWRKLF
     C                   EXSR      CHKUSR
     C********************************************************************     |
     C* MAIN LINE
     C********************************************************************     |
     C     *IN03         DOWEQ     *OFF
     C*
     C                   EXSR      CHKRBD
     C                   SETON                                        43
     C*
     C     RESLT         IFEQ      'R'
     C                   SETOFF                                       42
     C                   EXFMT     REBUILD
     C                   EXSR      ENDIT
     C                   ENDIF
     C*
     C                   EXSR      FILSFL
     C*          -------------------------
     C                   WRITE     BYANYK
     C*
     C                   EXSR      DSPSFL
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C                   ENDCS
     C*          -------------------------
     C     *IN08         IFEQ      *ON
     C*
     C     *IN26         IFEQ      *OFF
     C                   SETON                                        26
     C                   EXSR      FILSFL
     C*
     C                   ELSE
     C                   SETOFF                                       26
     C                   EXSR      FILSFL
     C                   ENDIF
     C*
     C                   ENDIF
     C*          -------------------------
     C     *IN17         IFEQ      *ON
     C                   CLOSE     RGZLIBPF
     C                   OPEN      RGZLIBPF
     C     LIBRCD        IFEQ      0
     C                   CALL      'RGZLIBR'
     C                   ELSE
     C                   CLOSE     RGZMONPF
     C                   CALL      'RGZSBMCL'
     C                   PARM      'BLD'         HOW
     C                   PARM                    LNAME
     C                   PARM                    FNAME
     C                   PARM                    RESLT             1
     C                   ENDIF
     C                   ENDIF
     C*          -------------------------
     C     *IN18         IFEQ      *ON
     C                   CLOSE     RGZLIBPF
     C                   CALL      'RGZLIBR'
     C                   OPEN      RGZLIBPF
     C                   ENDIF
     C*          -------------------------
     C                   EXSR      SELMEM
     C*
     C     ENDLOP        TAG
     C                   ENDDO
     C********************************************************************     |
     C* DISPLAY SUBFILE
     C********************************************************************     |
     C     DSPSFL        BEGSR
     C     *IN26         IFEQ      *ON
     C*
     C     RRNMEM        IFEQ      0
     C                   WRITE     NOREORG
     C                   ELSE
     C                   Z-ADD     1             RRNMEM
     C                   ENDIF
     C*
     C                   EXFMT     BYMEMCTL
     C*
     C                   ELSE
     C*
     C     RRNPCT        IFEQ      0
     C                   WRITE     NOREORG
     C                   ELSE
     C                   Z-ADD     1             RRNPCT
     C                   ENDIF
     C*
     C                   EXFMT     BYDELCTL
     C                   ENDIF
     C*
     C                   ENDSR
     C********************************************************************     |
     C* VALIDATE USER'S ABILITY TO REORGANIZE FILES
     C********************************************************************     |
     C     CHKUSR        BEGSR
     C                   CALL      'GETSYSNM'
     C                   parm                    sysname           8
     c     sysname       cabne     '*COMPANY*'      endchkusr
     C*
     C                   CALL      'CHKAUTHR'
     C                   PARM                    PROG
     C                   PARM                    USER
     C                   PARM                    ALLOW             1
     C                   PARM      'G'           APPL              1
     C*
     C     ALLOW         IFEQ      'N'
     C                   SETON                                        78
     C                   ENDIF
     C*
     C     endchkusr     ENDSR
     C********************************************************************     |
     C*--- FILL WORKFILE
     C********************************************************************     |
     C     WRKFIL        BEGSR
     C                   CLOSE     RGZWRKPF
     C                   CLOSE     RGZWRKLF
CLEARC                   MOVEL     ARA(5)        CMD              70
WORK C                   CALL      'QCMDEXC'                            99
FILE C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C                   CLEAR                   SAVRCD
     C                   OPEN      RGZWRKPF
     C                   OPEN      RGZWRKLF
     C                   OPEN      RGZMONPF                             89
     C*
     C     *LOVAL        SETLL     RGZMONPF
     C                   READ      RGZMONPF                               99
     C     *IN99         IFEQ      *OFF
     C                   MOVEL     LIBFIL        BRKDS
     C                   ENDIF
     C*
     C     *IN99         DOWEQ     *OFF
     C*
     C     SUBMT         IFNE      'Y'
     C*
     C     LIBFIL        IFNE      BRKDS
     C                   MOVEL(P)  LIB           WKLIBN
     C                   MOVEL(P)  FIL           WKFILN
     C                   MOVEL(P)  SAVMBR        WKMBRN
     C                   Z-ADD     SAVRCD        WKRCD
     C                   WRITE     WRKPFM
     C                   MOVEL(P)  LIBFIL        BRKDS
     C                   MOVEL(P)  MBRNAM        SAVMBR
     C                   CLEAR                   SAVRCD
     C                   ENDIF
     C*
     C                   CLEAR                   TOTRCD
     C                   CLEAR                   TOTSZE
     C                   CLEAR                   DLTSZE
     C                   CLEAR                   NEWSZE
     C                   CLEAR                   TMPPCT
     C*
     C     NUMRCD        ADD       DLTRCD        TOTRCD
     C     FILLEN        MULT      TOTRCD        TOTSZE           12 0
     C     FILLEN        MULT      DLTRCD        DLTSZE
     C     TOTSZE        SUB       DLTSZE        NEWSZE           12 0
     C     DLTSZE        DIV       TOTSZE        TMPPCT            8 5
     C     TMPPCT        MULT      100           PERCNT            5 2
     C*
     C     DLTRCD        IFGT      SAVRCD
     C                   Z-ADD     DLTRCD        SAVRCD           10 0
     C                   MOVEL(P)  MBRNAM        SAVMBR           10
     C                   ENDIF
     C*
     C                   ENDIF
     C*
     C                   READ      RGZMONPF                               99
     C                   ENDDO
     C*          -------------------------
     C                   MOVEL(P)  LIB           WKLIBN
     C                   MOVEL(P)  FIL           WKFILN
     C                   MOVEL(P)  SAVMBR        WKMBRN
     C                   Z-ADD     SAVRCD        WKRCD
     C                   WRITE     WRKPFM
     C                   ENDSR
     C********************************************************************     |
     C* FILL SUBFILE
     C********************************************************************     |
     C     FILSFL        BEGSR
     C                   EXSR      WRKFIL
     C                   SETOFF                                       90
     C* INITIALIZE SUBFILE
     C                   Z-ADD     0             RRNMEM
     C                   Z-ADD     0             RRNPCT
     C                   SETON                                        45
     C                   SETOFF                                       4243
     C                   WRITE     BYMEMCTL
     C                   WRITE     BYDELCTL
     C                   SETOFF                                       45
     C                   SETON                                        43
     C*
     C     *IN26         IFEQ      *ON
     C     *LOVAL        SETLL     RGZWRKLF
     C                   READ      RGZWRKLF                               90
     C                   ELSE
     C     *HIVAL        SETLL     RGZWRKPF
     C                   READ      RGZWRKPF                               90
     C                   ENDIF
     C*
     C     *IN90         DOWEQ     *OFF
     C     WRKKEY        CHAIN     RGZMONPF                           91
     C     *IN91         IFEQ      *OFF
     C                   EXSR      CALC
     C                   SETON                                        42
     C     *IN26         IFEQ      *ON
     C                   ADD       1             RRNMEM
     C                   WRITE     BYMEMSFL
     C                   ELSE
     C                   ADD       1             RRNPCT
     C                   WRITE     BYDELSFL
     C                   ENDIF
     C                   ENDIF
     C*
     C     *IN26         IFEQ      *ON
     C                   READ      RGZWRKLF                               90
     C                   ELSE
     C                   READ      RGZWRKPF                               90
     C                   ENDIF
     C*
     C                   ENDDO
     C                   ENDSR
     C********************************************************************     |
     C* CALC DISPLAYED VALUES
     C********************************************************************     |
     C     CALC          BEGSR
     C*
     C                   MOVE      SUBMT         REUSE
     C*
     C                   MOVEL(P)  WKLIBN        LNAME
     C                   MOVEL(P)  WKFILN        FNAME
     C                   MOVEL(P)  WKMBRN        MNAME
     C     NUMRCD        ADD       DLTRCD        TOTRCD
     C     FILLEN        MULT      TOTRCD        MBRSZE
     C                   Z-ADD     DLTRCD        DELETE
     C     FILLEN        MULT      DELETE        DLTSZE
     C     DLTSZE        DIV       MBRSZE        PCNT              8 5
     C     PCNT          MULT      100           PRCNT             5 2
     C                   ENDSR
     C********************************************************************     |
     C* SELECT ROUTINE
     C********************************************************************     |
     C     SELMEM        BEGSR
     C                   SETOFF                                       97
     C                   Z-ADD     1             RRNMEM
     C                   Z-ADD     1             RRNPCT
     C*
     C     *IN42         CABEQ     *OFF          ENDSEL
     C     *IN26         IFEQ      *ON
     C                   READC     BYMEMSFL                               97                    7
     C                   ELSE
     C                   READC     BYDELSFL                               97                    7
     C                   ENDIF
     C     *IN97         DOWEQ     *OFF
     C*
     C     OPTION        IFEQ      'A'
     C                   CALL      'RGZSBMCL'
     C                   PARM      'SCD'         HOW
     C                   PARM                    LNAME
     C                   PARM                    FNAME
     C                   PARM                    SBMT              1
     C     SBMT          IFEQ      'A'
     C                   EXSR      UPDMON
     C                   CLEAR                   OPTION
     C                   ENDIF
     C                   ENDIF
     C*
     C     OPTION        IFEQ      'S'
     C                   CALL      'RGZSBMCL'
     C                   PARM      'SBM'         HOW
     C                   PARM                    LNAME
     C                   PARM                    FNAME
     C                   PARM                    SBMT              1
     C     SBMT          IFEQ      'S'
     C                   EXSR      UPDMON
     C                   CLEAR                   OPTION
     C                   ENDIF
     C                   ENDIF
     C*
     C     OPTION        IFEQ      'H'
     C                   CALL      'RGZSBMCL'
     C                   PARM      'HLD'         HOW               3
     C                   PARM                    LNAME
     C                   PARM                    FNAME
     C                   PARM                    SBMT
     C     SBMT          IFEQ      'S'
     C                   EXSR      UPDMON
     C                   CLEAR                   OPTION
     C                   ENDIF
     C                   ENDIF
     C*
     C     *IN26         IFEQ      *ON
     C                   READC     BYMEMSFL                               97
     C                   ELSE
     C                   READC     BYDELSFL                               97                    7
     C                   ENDIF
     C                   ENDDO
     C*
     C     ENDSEL        ENDSR
     C********************************************************************     |
     C* CHECK IF REBUILD OF RGZMONPF IS STILL RUNNING
     C********************************************************************     |
     C     CHKRBD        BEGSR
     C*
     C                   CALL      'RGZSBMCL'
     C                   PARM      'CHK'         HOW
     C                   PARM      *BLANK        LNAME
     C                   PARM      *BLANK        FNAME
     C                   PARM                    RESLT             1
     C*
     C                   ENDSR
     C********************************************************************     |
     C* UPDATE RGZMONPF
     C********************************************************************     |
     C     UPDMON        BEGSR
     C/EXEC SQL
     C+ UPDATE RGZMONPF SET SUBMT = 'Y' WHERE LIBNAM = :LNAME AND
     C+ FILNAM = :FNAME
     C/END-EXEC
     C                   ENDSR
     C********************************************************************     |
     C* END OF JOB ROUTINE
     C********************************************************************     |
     C     ENDIT         BEGSR
     C                   CLOSE     RGZWRKPF
     C                   CLOSE     RGZWRKLF
     C                   SETON                                        LR
     C                   MOVEL     ARA(3)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C                   MOVEL     ARA(4)        CMD              70
     C                   CALL      'QCMDEXC'                            99
     C                   PARM                    CMD
     C                   PARM      70            LEN              15 5
     C                   RETURN
     C                   ENDSR
     C********************************************************************     |
     C* DUMMY
     C********************************************************************     |
     C     NOUSE         BEGSR
     C                   READ      RGZLIBPF                               99
     C                   ENDSR
     C********************************************************************     |
**
CRTDUPOBJ OBJ(RGZWRKPF) FROMLIB(*LIBL) OBJTYPE(*FILE) TOLIB(QTEMP)
CRTDUPOBJ OBJ(RGZWRKLF) FROMLIB(*LIBL) OBJTYPE(*FILE) TOLIB(QTEMP)
DLTF FILE(QTEMP/RGZWRKLF)
DLTF FILE(QTEMP/RGZWRKPF)
CLRPFM FILE(QTEMP/RGZWRKPF)
OVRDBF FILE(RGZWRKPF) TOFILE(QTEMP/RGZWRKPF)
OVRDBF FILE(RGZWRKLF) TOFILE(QTEMP/RGZWRKLF)
