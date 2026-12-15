      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RF7014A                                   |*
      *   DATE CREATED..:  05-17-96                                  |*
      *   S. R. NUMBER..:  5659                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  ASN INBOUND AUDIT                         |*
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *****************************************************************
      *                                                               *
      *   DATE MODIFIED.: 1999-09-08                                 |*
      *   S. R. NUMBER..: 9101                                       |*
      *   CHANGED BY....: SXC                                        |*
      *   DESCRIPTION...: ADD RETAIL $ TO REPORT                     |*
      *                                                               *
      *   DATE MODIFIED.: 1999-12-06                                 |*
      *   S. R. NUMBER..: 9587                                       |*
      *   CHANGED BY....: DXV                                        |*
      *   DESCRIPTION...: MODIFY REPORT TO SHOW ---INVALID--- WHEN   |*
      *                   UPC IS INVALID                             |*
      *                                                               *
      *   DATE MODIFIED.: 2000-02-17                                 |*
      *   S. R. NUMBER..: 9885                                       |*
      *   CHANGED BY....: SXC                                        |*
      *   DESCRIPTION...: DON'T SHOW UPC ERROR FOR A SET SKU         |*
      *                                                               *
      *   DATE MODIFIED.: 2000-03-03                                 |*
      *   S. R. NUMBER..: 9972                                       |*
      *   CHANGED BY....: SXC                                        |*
      *   DESCRIPTION...: CLEAR SHIPID IF NO HIT IN ASNSUM           |*
      *                                                               *
      *   DATE MODIFIED.: 2000-03-22                                 |*
      *   S. R. NUMBER..: 10083                                      |*
      *   CHANGED BY....: SXC                                        |*
      *   DESCRIPTION...: ADD COST ERROR FIELD                       |*
      *
      *   DATE MODIFIED.: 2002-04-22
      *   S. R. NUMBER..: STONE
      *   CHANGED BY....: JEFF FLAKER
      *   DESCRIPTION...: STORE NUMBER EXPANSION
      *                                                               *
      *   DATE MODIFIED.: 2003-02-20                                 |*
      *   S. R. NUMBER..: 00066                                      |*
      *   CHANGED BY....: KXH                                        |*
      *   DESCRIPTION...: PRINT BY SHIFT                             |*
      *                                                               *
      *   DATE MODIFIED.: 2003-07-23                                 |*
      *   S. R. NUMBER..: KH00082                                    |*
      *   CHANGED BY....: KXH                                        |*
      *   DESCRIPTION...: PRINT ERROR TYPE                           |*
      *
      *   DATE MODIFIED.: 2004-02-02                                 |*
      *   S. R. NUMBER..: UPCCONV                                    |*
      *   CHANGED BY....: *REDACTED*                                 |*
      *   DESCRIPTION...: UPC EXPANSION - SUNRISE 2005               |*
      *
      *   DATE MODIFIED.: 2004-04-15                                 |*
      *   S. R. NUMBER..: lxs1                                       |*
      *   CHANGED BY....: *REDACTED*                                   |*
      *   DESCRIPTION...: Change report to pull data from AUDQCDTMP1 |*
      *                   instead of AUDQCDWK. Convert program to ILE|*
      *                                                               *
      *   DATE MODIFIED.: 2004-05-17                                 |*
      *   S. R. NUMBER..: MHAHN-4 (lxs2)                             |*
      *   CHANGED BY....: *REDACTED*                                   |*
      *   DESCRIPTION...: Check WRPCC field for an 'S' - Price change|*
      *                   in progress.                               |*
      *                                                               *
      *   DATE MODIFIED.: 2005-03-18                                 |*
      *   S. R. NUMBER..: SPOKEJDA                                   |*
      *   CHANGED BY....: SB01                                       |*
      *   DESCRIPTION...: TRANSFER NUMBER EXPANSION. RECOMPILE ONLY. |*
      *                                                               *
      *****************************************************************
     FINWRKDPF  IP   E           K DISK
     FASNDETLG  IF   E           K DISK
     FASNDETHG  IF   E           K DISK
lxs1 F** AUDQCDWKIF  E           K        DISK
     F**             RAUDQCD                           KRENAMEWQC
lxs1 FAUDQCDTMP1IF   E           K DISK
     FAUDQCDL1  IF   E           K DISK
     F                                     RENAME(RAUDQCD:PQC)
     FINVSETL1  IF   E           K DISK
     FINVUPCLA  IF   E           K DISK
     FINVMST    IF   E           K DISK
     FTBLSTR    IF   E           K DISK
     FAPSUPP    IF   E           K DISK
9101 F*CTNSELPFIF  E           K        DISK
     FWHN071LF  IF   E           K DISK
     FREPORT    O    F  132        PRINTER OFLIND(*INOV)
     F                                     USROPN
     D TXT             S             16    DIM(1) CTDATA PERRCD(1)
     D                 DS
     D  WRLBR                  1     20
     D  THREE                  1      1
     D  CRT3                   1      7  0
     D  CRT79                 11     19  0
     D                 DS
     D  WRUSR                  1     10
     D  USR5                   1      5
     D                 DS
UPCEXD  TSTUPC                 1     15  0
     D  FIRST                  1      1  0
     D                 DS
     D  WRDAT                  1      8  0
     D  YYYY                   3      4
     D  MMDD                   5      8
     IRINWRKD
     I                                          WRWHS         L1
     I                                          WRBOL         L1
     I                                          WRVNO         L1
     I                                          WRLBR         L1
     C     *INL1         IFEQ      '1'
     C                   CLEAR                   SH
     C                   CLEAR                   OV
     C                   CLEAR                   SU
     C                   ADD       1             NOCRT             5 0
     C                   MOVE      WRLBR         LCTN             20
     C     ASNKY1        CHAIN     RASNDET                            49
     C     *IN49         IFEQ      '1'
     C     ASNKY1        CHAIN     RASNDETH                           49
     C                   END
     C     *IN49         IFEQ      '1'
     C                   CLEAR                   VCTN
     C                   CLEAR                   SHIPID
     C                   ELSE
     C                   MOVE      ASVBR         VCTN             20
     C                   MOVE      ASNNO         SHIPID           30
     C                   END
     C                   CLEAR                   CAQT
     C                   CLEAR                   CEQT
     C                   CLEAR                   COVER
     C                   CLEAR                   CSHRT
     C                   CLEAR                   CSUBB
     C                   CLEAR                   CTNAR
     C                   CLEAR                   CTNER
     C                   CLEAR                   CRTERR
     C                   CLEAR                   COVRET
     C                   CLEAR                   CSHRET
     C                   CLEAR                   CSURET
     C                   CLEAR                   CCSERR
     C                   CLEAR                   COVCST
     C                   CLEAR                   CSHCST
     C                   CLEAR                   CSUCST
     C                   CLEAR                   UERROR
     C                   END
     C*
     C                   CLEAR                   PTK
     C                   CLEAR                   CRT
     C                   CLEAR                   UPC
     C                   CLEAR                   RTL
     C                   CLEAR                   QTY
     C                   CLEAR                   SUB
     C*
     C     WRAPT         IFEQ      'Y'
     C     WREPT         ANDEQ     'N'
     C                   MOVE      '*'           PTK               1
     C                   ENDIF
     C*
     C     ASNKY1        SETLL     RASNDET                                49
     C     *IN49         IFEQ      '0'
     C     ASNKY1        SETLL     RASNDETH                               49
     C                   END
     C     *IN49         IFEQ      '0'
     C                   MOVE      '*'           CRT               1
     C                   END
     C*
     C                   EXSR      CHKUPC
     C*
     C     WRERT         IFNE      0
     C     WRART         IFNE      WRERT
     C                   MOVE      '*'           RTL               1
     C                   END
     C                   END
     C*
9101 C                   CLEAR                   SUBRET
9101 C                   CLEAR                   SHTRET
9101 C                   CLEAR                   OVRRET
0083 C                   CLEAR                   SUBCST
0083 C                   CLEAR                   SHTCST
0083 C                   CLEAR                   OVRCST
     C*
     C                   CALL      'GETCST'
     C                   PARM                    WRSKU
STONEC                   PARM                    WRWHS
     C                   PARM                    COSTX            11 4
     C*
     C                   SELECT
     C     WRAQT         WHENEQ    0
     C                   MOVE      '*'           SUB               1
     C                   MOVE      'Y'           SU                1
     C                   Z-ADD     WREQT         SUBB              5 0
9101 C     WRERT         MULT      SUBB          SUBRET            7 2
9101 C                   ADD       SUBRET        CSURET            7 2
9101 C                   ADD       SUBRET        ASURET            7 2
0083 C     COSTX         MULT      SUBB          SUBCST            7 2
0083 C                   ADD       SUBCST        CSUCST            7 2
0083 C                   ADD       SUBCST        ASUCST            7 2
     C     WRAQT         WHENGT    WREQT
     C                   MOVE      '*'           QTY               1
     C                   MOVE      'Y'           SH                1
     C     WRAQT         SUB       WREQT         SHRT              7 0
9101 C     WRART         MULT      SHRT          SHTRET            7 2
9101 C                   ADD       SHTRET        CSHRET            7 2
9101 C                   ADD       SHTRET        ASHRET            7 2
0083 C     COSTX         MULT      SHRT          SHTCST            7 2
0083 C                   ADD       SHTCST        CSHCST            7 2
0083 C                   ADD       SHTCST        ASHCST            7 2
     C     WRAQT         WHENLT    WREQT
     C                   MOVE      '*'           QTY
     C                   MOVE      'Y'           OV                1
     C     WREQT         SUB       WRAQT         OVER              7 0
9101 C     WRERT         MULT      OVER          OVRRET            7 2
9101 C                   ADD       OVRRET        COVRET            7 2
9101 C                   ADD       OVRRET        AOVRET            7 2
0083 C     COSTX         MULT      OVER          OVRCST            7 2
0083 C                   ADD       OVRCST        COVCST            7 2
0083 C                   ADD       OVRCST        AOVCST            7 2
     C                   ENDSL
     C*
9101 C                   ADD       SUBRET        CRTERR           11 2
9101 C                   ADD       SHTRET        CRTERR
9101 C                   ADD       OVRRET        CRTERR
     C*
0083 C                   ADD       SUBCST        CCSERR           11 2
0083 C                   ADD       SHTCST        CCSERR
0083 C                   ADD       OVRCST        CCSERR
     C*
9101 C                   ADD       SUBRET        ARTERR           11 2
9101 C                   ADD       SHTRET        ARTERR
9101 C                   ADD       OVRRET        ARTERR
     C*
0083 C                   ADD       SUBCST        ACSERR           11 2
0083 C                   ADD       SHTCST        ACSERR
0083 C                   ADD       OVRCST        ACSERR
     C*
9101 C     WRART         MULT      WRAQT         ASNRET           11 2
9101 C     WRERT         MULT      WREQT         ENTRET           11 2
     C*
9101 C                   ADD       ASNRET        CTNAR            11 2
9101 C                   ADD       ENTRET        CTNER            11 2
     C*
9101 C                   ADD       ASNRET        AUDAR            11 2
9101 C                   ADD       ENTRET        AUDER            11 2
     C*
     C     WRSKU         CHAIN     RINVMST                            49
     C     *IN49         IFEQ      '1'
     C                   CLEAR                   IDEPT
     C                   CLEAR                   DESC60
9587 C                   MOVEL     INVAL         DESC60
     C                   ELSE
     C     IDESCR        CAT(P)    ', ':0        DESC60           60
     C                   CAT       IMLAB1:0      DESC60
     C                   CAT       ', ':0        DESC60
     C                   CAT       IMLAB2:0      DESC60
     C                   END
     C*
     C                   ADD       WRAQT         CAQT              7 0
     C                   ADD       WREQT         CEQT              7 0
     C                   ADD       OVER          COVER             7 0
     C                   ADD       SHRT          CSHRT             7 0
     C                   ADD       SUBB          CSUBB             5 0
     C*
     C     MMDD          CAT       YYYY:0        WRK6              6
     C                   MOVE      WRK6          DAT               6 0
     C*
     C     THREE         IFEQ      '3'
     C                   Z-ADD     CRT3          CARTON            9 0
     C                   ELSE
     C                   Z-ADD     CRT79         CARTON
     C                   END
     C*
     C     PTK           IFEQ      '*'
     C     CRT           OREQ      '*'
     C     UPC           OREQ      '*'
     C     RTL           OREQ      '*'
     C     QTY           OREQ      '*'
     C     SUB           OREQ      '*'
     C*----->>   WRAPT     ORNE WREPT
     C                   MOVE      '1'           *IN69
     C     *IN77         IFEQ      '0'
     C                   OPEN      REPORT
     C                   EXCEPT    HEAD
     C                   MOVE      '1'           *IN77
     C                   END
     C     LCTN          IFNE      *BLANKS
     C                   EXCEPT    VCART
     C                   CLEAR                   LCTN
     C                   END
     C     ERRKEY        CHAIN     PQC                                49
     C     *IN49         IFEQ      '0'
     C     ADERR         ANDNE     *BLANKS
     C                   MOVE      '1'           *IN35
     C                   ELSE
lxs1 C***  ERRKEY        CHAIN     WQC                                49
lxs1 C     ERRKEY        CHAIN     TAUDQCD                            49
     C     *IN49         IFEQ      '0'
lxs1 C***  ADERR         ANDNE     *BLANKS
lxs1 C     TDERR         ANDNE     *BLANKS
     C                   MOVE      '1'           *IN35
     C                   ENDIF
     C                   ENDIF
     C                   MULT      10000.0001    WRDAT
     C     WRSPL         IFEQ      'Y'
     C                   MOVE      '*'           WRSPL
     C                   ELSE
     C                   MOVE      ' '           WRSPL
     C                   ENDIF
lxs2 C*****WRPCC         IFEQ      '1'
lxs2 C     WRPCC         IFEQ      'S'
     C                   EXCEPT    PRCMSG
     C                   ENDIF
     C*__________________
KH082C* KS71 LABEL SPECI ERROR
|    C                   MOVE      *BLANKS       IBTYPE            2
|    C     WRAPT         IFEQ      'Y'
|    C     WREPT         ANDEQ     'N'
|    C                   MOVE      'PT'          IBTYPE
|    C                   ENDIF
|    C*
|    C* LS ERROR
|    C     LSEKEY        CHAIN     RWHN071                            79
|    C     *IN79         IFEQ      *OFF
|    C                   MOVE      *BLANKS       IBTYPE            2
|    C                   MOVE      'LS'          IBTYPE
KH082C                   ENDIF
|    C*
     C                   EXCEPT    DETL
     C*
     C     PTK           IFEQ      '*'
     C                   EXCEPT    DETLPT
     C                   ENDIF
     C                   EXCEPT    SPACE
     C   OV              EXCEPT    HEAD
     C                   MOVE      '0'           *IN35
     C                   END
     C*
     C                   CLEAR                   OVER
     C                   CLEAR                   SHRT
     C                   CLEAR                   SUBB
     C*
     CL1                 EXSR      L1TIME
     CLR 77              EXSR      LRTIME
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C*--- CHECK FOR A VALID UPC
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C     CHKUPC        BEGSR
     C*
     C                   MOVE      '*'           UPC               1
     C                   CLEAR                   SUBSKU
     C*
     C                   Z-ADD     WRUPC         TSTUPC           15 0
     C*
     C     WRSKU         CHAIN     RINVSET                            49
     C     *IN49         IFEQ      '0'
     C     INUMBR        CHAIN     RINVUPC                            49
     C     *IN49         IFEQ      '1'
9885 C                   CLEAR                   UPC
     C                   GOTO      ENDCHK
     C                   ELSE
     C                   MOVE      'Y'           SUBSKU            1
     C                   Z-ADD     IUPC          TSTUPC
     C                   END
     C                   END
     C*
     C                   CLEAR                   FIRST
     C     ASNKY2        CHAIN     RASNDET                            49
     C     *IN49         IFEQ      '1'
     C     ASNKY2        CHAIN     RASNDETH                           49
     C                   END
     C     *IN49         IFEQ      '0'
     C                   CLEAR                   UPC
     C                   GOTO      ENDCHK
     C                   END
     C*
     C                   Z-ADD     1             FIRST
     C     FIRST         DOUEQ     9
     C     ASNKY2        CHAIN     RASNDET                            49
     C     *IN49         IFEQ      '1'
     C     ASNKY2        CHAIN     RASNDETH                           49
     C                   END
     C     *IN49         IFEQ      '0'
     C                   CLEAR                   UPC
     C                   GOTO      ENDCHK
     C                   END
     C                   ADD       1             FIRST
     C                   END
     C*
     C     SUBSKU        IFEQ      'Y'
     C*
     C                   Z-ADD     WRUPC         TSTUPC
     C*
     C                   CLEAR                   FIRST
     C     ASNKY2        CHAIN     RASNDET                            49
     C     *IN49         IFEQ      '1'
     C     ASNKY2        CHAIN     RASNDETH                           49
     C                   END
     C     *IN49         IFEQ      '0'
     C                   CLEAR                   UPC
     C                   GOTO      ENDCHK
     C                   END
     C*
     C                   Z-ADD     1             FIRST
     C     FIRST         DOUEQ     9
     C     ASNKY2        CHAIN     RASNDET                            49
     C     *IN49         IFEQ      '1'
     C     ASNKY2        CHAIN     RASNDETH                           49
     C                   END
     C     *IN49         IFEQ      '0'
     C                   CLEAR                   UPC
     C                   GOTO      ENDCHK
     C                   END
     C                   ADD       1             FIRST
     C                   END
     C*
     C                   END
     C*
     C     ENDCHK        ENDSR
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C*--- L1 TOTAL TIME
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C     L1TIME        BEGSR
     C*
     C                   ADD       CAQT          FAQT              7 0
     C                   ADD       CEQT          FEQT              7 0
     C                   ADD       COVER         FOVER             7 0
     C                   ADD       CSHRT         FSHRT             7 0
     C                   ADD       CSUBB         FSUBB             5 0
     C*
9101 C                   ADD       COVER         CUEROR            7 0
9101 C                   ADD       CSHRT         CUEROR
9101 C                   ADD       CSUBB         CUEROR
     C*
9101 C                   ADD       CUEROR        TUEROR           11 2
     C*
9101 C     CAQT          IFNE      0
9101 C     CUEROR        DIV       CAQT          CTNERR            7 4
9101 C     CTNERR        MULT      100           UERROR            7 1
9101 C                   ENDIF
     C*
     C     UERROR        COMP      0                                  7171
     C*
     C     SH            IFEQ      'Y'
     C                   ADD       1             NOSHRT            5 0
     C                   END
     C     OV            IFEQ      'Y'
     C                   ADD       1             NOOVER            5 0
     C                   END
     C     SU            IFEQ      'Y'
     C                   ADD       1             NOSUBS            5 0
     C                   END
     C*
     C     *IN69         IFEQ      '1'
     C                   EXCEPT    L1TOT
     C   OV              EXCEPT    HEAD
     C                   END
     C*
     C                   MOVE      '0'           *IN69
     C                   CLEAR                   CAQT
     C                   CLEAR                   CEQT
     C                   CLEAR                   COVER
     C                   CLEAR                   CSHRT
     C                   CLEAR                   CUEROR
     C*
     C                   ENDSR
9101 C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
 ||  C*--- LR TOTAL TIME
 ||  C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
 ||  C     LRTIME        BEGSR
 ||  C*
 ||  C     FAQT          IFNE      0
 ||  C     TUEROR        DIV       FAQT          AUDERR            7 4
 ||  C     AUDERR        MULT      100           TERROR            7 1
 ||  C                   ENDIF
 ||  C*
 ||  C     CART          IFNE      0
 ||  C     NOCRT         DIV       CART          PCTN              7 4
 ||  C     PCTN          MULT      100           PRCCTN            7 2
 ||  C                   ENDIF
 ||  C*
 ||  C     UNITS         IFNE      0
 ||  C     FAQT          DIV       UNITS         PUNIT             7 4
 ||  C     PUNIT         MULT      100           PRCUNT            7 2
 ||  C                   ENDIF
 ||  C*
     C     PRCUNT        COMP      0                                  7474
     C     PRCCTN        COMP      0                                  7373
     C     TERROR        COMP      0                                  7272
 ||  C*
 ||  C                   EXCEPT    LRTOT
 ||  C   OV              EXCEPT    HEAD
 ||  C*
9101 C                   ENDSR
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C*--- ONE TIME ROUTINE
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     C     *INZSR        BEGSR
     C*
     C     *ENTRY        PLIST
     C                   PARM                    AWHS              4
     C                   PARM                    ABOL             30
     C                   PARM                    AVNO              6
     C                   PARM                    CART              7 0
     C                   PARM                    FDAT              8
     C                   PARM                    TDAT              8
     C                   PARM                    DORS              1
9101 C                   PARM                    UNITS             9 0
9101 C                   PARM                    RETAIL           11 2
00066C                   PARM                    SHIFT             1
     C*
9587 C                   MOVEL     '---INV'      INVAL            13
9587 C                   MOVE      'ALID---'     INVAL
     C     ASNKY1        KLIST
     C**************       KFLD           WRWHS
     C                   KFLD                    WRLBR
     C*
     C     ASNKY2        KLIST
     C**************       KFLD           WRWHS
     C                   KFLD                    WRLBR
     C                   KFLD                    TSTUPC
     C*
9101 C*          PRCKEY    KLIST
9101 C*                    KFLD           WRWHS
9101 C*                    KFLD           WRVNO
     C*
     C     ERRKEY        KLIST
     C                   KFLD                    WRWHS
     C                   KFLD                    WRVNO
     C                   KFLD                    WRBOL
     C                   KFLD                    VCTN
     C                   KFLD                    WRUPC
     C*
     C* LABEL SPECIFICATION OR EAS
     C     LSEKEY        KLIST
     C                   KFLD                    WRWHS
     C                   KFLD                    WRBOL
     C                   KFLD                    WRVNO
     C                   KFLD                    WRLBR
     C                   KFLD                    WRSKU
     C*
     C                   MOVE      AWHS          WRWHS
     C                   MOVE      ABOL          WRBOL
     C                   MOVE      AVNO          WRVNO
     C*
     C                   MOVE      FDAT          FDATE             8 0
     C                   MOVE      TDAT          TDATE             8 0
     C*
     C                   TIME                    HHMMSS            6 0
     C                   MOVEL     HHMMSS        HHMM              4 0
     C*
STONEC     WRWHS         CHAIN     RTBLSTR                            49
     C                   MOVE      STRNAM        WHSNAM           30
     C*
     C     WRVNO         CHAIN     RAPSUPP                            49
     C                   MOVEL     ASNAME        VNAME            25
     C*
     C     FDATE         COMP      0                                      99
     C*
9101 C*          PRCKEY    CHAINRCTNSEL              47
     C                   ENDSR
     OREPORT    E            HEAD           1 01
     O                                            7 'RF7014A'
     O                       TXT(1)              73
     O                       WHSNAM             115
     O                                          124 'PAGE'
     O                       PAGE               130
     O          E            HEAD           1
     O                       UDATE         Y      8
     O                                           74 'ASN INBOUND AUDIT'
     O                                          124 'TIME'
     O                       HHMM               130 '  :  '
     O          E            HEAD           1
     O                                           57 'DATE RANGE:'
     O               99                          76 'ALL DATES SELECTED'
     O              N99      FDATE               68 '    -  -  '
     O              N99                          73 'THRU'
     O              N99      TDATE               84 '    -  -  '
     O          E            HEAD           1
     O                                           13 'B.O.L..:'
     O                       WRBOL               44
00066O                                           66 'SHIFT..:'
00066O                       SHIFT               69
     O          E            HEAD           1
     O                                           13 'VENDOR.:'
     O                       WRVNO         Z     20
     O                       VNAME               47
     O          E            HEAD           1
     O                                           13 'CARTONS:'
     O                       CART          Z     20
     O                                           31 'UNITS:'
     O                       UNITS         Z     40
     O                                           52 'RETAIL:'
     O                       RETAIL        4     64 '$'
00082O                                          111 'ERROR'
     O          E            HEAD           1
     O                                           32 'P'
     O                                           41 '*------'
     O                                           48 'RETAIL'
     O                                           56 '------*'
     O                                           74 '*--------------'
     O                                           90 'Q U A N T I T Y'
     O                                          106 '--------------*'
     O*                                 126 'R'
     O*                                 128 'P'
     O*                                 130 'T'
     O*                                 132 'T'
     O                                          131 '*------- AUDIT -------*'
     O          E            HEAD           1
     O                                            6 'UPC'
     O                                           23 'PO NUM'
     O                                           28 'STR'
     O                                           32 'DPT'
     O                                           34 'T'
     O                                           43 'ASN'
     O                                           57 'ENTERED'
     O                                           68 'ASN'
     O                                           78 'ENT'
     O                                           88 'OVER'
     O                                           98 'SHORT'
00082O                                          104 'SUB'
00082O*                                 108 'SUB'
00082O                                          112 'TYPE'
     O                                          120 'USER'
     O                                          129 'DATE'
     O          E            HEAD           2
     O                                           20 '--------------------'
     O                                           40 '--------------------'
     O                                           60 '--------------------'
     O                                           80 '--------------------'
     O                                          100 '--------------------'
     O                                          120 '--------------------'
     O                                          132 '------------'
     O          E            VCART          1
     O                                            7 'SHIPID:'
     O                       SHIPID              38
     O          E            VCART          1
     O                                            7 'V-BAR.:'
     O                       VCTN                28
     O          E            VCART          2
     O                                            7 'L-BAR.:'
     O                       WRLBR               28
     O          E            PRCMSG         1
     O                                          118 '* PRICE CHANGE'
     O                                          132 'IN PROGRESS *'
     O          E            SPACE          1
     O          E            DETL           1
     O                       WRUPC               15
     O                       WRSPL               16
     O                       WRPOT               18
     O                       WRPON               24
     O                       WRPOS         Z     28
     O                       IDEPT         Z     32
     O                       WREPT               34
     O                       WRART         4     45 '$'
     O                       WRERT         4     58 '$'
     O                       WRAQT         Z     68
     O                       WREQT         Z     78
KH082O*                        OVER  ZB  88
KH082O                       OVER          ZB    89
KH082O*                        SHRT  ZB  98
KH082O                       SHRT          ZB    99
KH082O*                        SUBB  ZB 108
     O                       SUBB          ZB   106
KH082O                       IBTYPE             110
KH082O                       USR5               119
KH082O*                        WRUSR    118
     O                       WRDAT              132 '  -  -    '
      *
      *
     O          E            DETL           1
     O                       WRSKU         Z      6
     O                       DESC60              68
     O               35                         106 'ERROR CODE:'
lxs1 O                       TDERR          B   114
lxs1 O                       TDUSR          B   130
lxs1 O***                    ADERR          B   114
lxs1 O***                    ADUSR          B   130
     O          E            DETLPT         1
     O                                           15 '*** NO PRICE ON'
     O                                           31 'MERCHANDISE ***'
     O          E            L1TOT          1
     O                                           30 'CARTON QTY TOTAL.:'
     O                       CAQT          ZB    68
     O                       CEQT          ZB    78
     O                       COVER         ZB    88
     O                       CSHRT         ZB    98
     O                       CSUBB         ZB   108
     O          E            L1TOT          1
     O                                           30 'CARTON RTL TOTAL.:'
     O                       CTNAR         4B    45 '$'
     O                       CTNER         4B    58 '$'
     O          E            L1TOT          1
     O                                           30 'RTL ERROR TOTAL..:'
     O                       CRTERR        4B    45 '$'
     O                       COVRET        4B    88 '$'
     O                       CSHRET        4B    98 '$'
     O                       CSURET        4B   108 '$'
     O          E            L1TOT          1
     O                                           30 'COST ERROR TOTAL.:'
     O                       CCSERR        4B    45 '$'
     O                       COVCST        4B    88 '$'
     O                       CSHCST        4B    98 '$'
     O                       CSUCST        4B   108 '$'
     O          E            L1TOT          3
     O                                           30 'UNIT ERROR %.....:'
     O                       UERROR        4B    42
     O               71                          43 '%'
     O          E            LRTOT          1
     O                                           30 '*** AUDITED QTY TOTAL:'
     O                       FAQT          Z     68
     O                       FEQT          Z     78
     O                       FOVER         Z     88
     O                       FSHRT         Z     98
     O                       FSUBB         Z    108
     O          E            LRTOT          1
     O                                           30 'AUDITED RTL TOTAL:'
     O                       AUDAR         4B    45 '$'
     O                       AUDER         4B    58 '$'
     O          E            LRTOT          1
     O                                           30 'RTL ERROR TOTAL..:'
     O                       ARTERR        4B    45 '$'
     O                       AOVRET        4B    88 '$'
     O                       ASHRET        4B    98 '$'
     O                       ASURET        4B   108 '$'
     O          E            LRTOT          1
     O                                           30 'COST ERROR TOTAL.:'
     O                       ACSERR        4B    45 '$'
     O                       AOVCST        4B    88 '$'
     O                       ASHCST        4B    98 '$'
     O                       ASUCST        4B   108 '$'
     O          E            LRTOT          2
     O                                           30 'UNIT ERROR %.....:'
     O                       TERROR        4B    42
     O               72                          43 '%'
     O          E            LRTOT          1
     O                                           30 'TOTAL CARTONS AUDITED.:'
     O                       NOCRT         Z     40
     O          E            LRTOT          1
     O                                           30 'PERCENT CARTONS TO BOL:'
     O                       PRCCTN        4     40
     O               73                          41 '%'
     O          E            LRTOT          1
     O                                           30 'PERCENT UNITS TO BOL..:'
     O                       PRCUNT        4     40
     O               74                          41 '%'
     O          E            LRTOT          1
     O                                           75 '*** END OF REPORT ***'
**   TXT
*COMPANY*       
