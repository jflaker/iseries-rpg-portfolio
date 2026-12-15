     F********************************************************************
     F*  Program:                                                        |
     F*  Name:                                                           |
     F*  Application:  NEW STORE IP ADDRESS MAINTENANCE                  |
     F*  Written By:   JEFF FLAKER                                       |
     F*  Date Written: |06|15|2000|                                      |
     F*  Program Type:                                                   |
     F*  Frequency:                                                      |
     F*  Description:                                                    |
     F*                                                                  |
     F*  Called By:                                                      |
     F*  Calls To:                                                       |
     F********************************************************************
     FINPIPL    IF   E           K DISK
     FSTRIPPF   IF   E           K DISK
     FTBLSTR    IF   E           K DISK
     FIPSTRTPF  UF   E           K DISK
     F                                     INFDS(INFO)
     FIPSTRTLF  IF   E           K DISK
     F                                     RENAME(IPSTRTFM:IPSTRT)
     FIPSTRTD   CF   E             WORKSTN
     F                                     SFILE(IPSTRT1S:RRN)
     F                                     SFILE(IPSTRT2S:RRN2)
     F                                     SFILE(IPSTRT3S:RRN3)
     D********************************************************************
     D ERRS            S             75    DIM(9) CTDATA PERRCD(1)
     D DIGITS          S              1    DIM(10) CTDATA PERRCD(10)
     D*----------------
     D                 ds
     D Str_daysout                    8  0 dim(200) ascend
     D   daysout                      3  0 OVERLAY(Str_daysout:1)
     d                                     inz(*hival)
     D   Store                        5  0 OVERLAY(Str_daysout:4)
     d                                     inz(0)
     D********************************************************************
     D S               s              3  0
     D********************************************************************
     D                SDS
     D*                     PROGRAM NAME
     D  PROG                   1     10
     D*                     USER PROFILE
     D  USER                 254    263
     D*                     IPSTRTPF FILE INFO
     D INFO            DS
     D  #RCDS                156    159B 0
     D********************************************************************
     D                 DS
     D  IPADD                  1     12  0
     D  ADD1A                  1      3  0 INZ(0)
     D  ADD2A                  4      6  0 INZ(0)
     D  ADD3A                  7      9  0 INZ(0)
     D  ADD4A                 10     12  0 INZ(0)
     C********************************************************************
     C     IPKEY         KLIST
     C                   KFLD                    #ADD1
     C                   KFLD                    #ADD2
     C                   KFLD                    #ADD3
     C                   KFLD                    #ADD4
     C********************************************************************
     C     *DTAARA       DEFINE    NEWSTRCRT     NEWCRT            2 0
     C     *DTAARA       DEFINE    NEWSTRIP      NEWIP             3 0
     C     *DTAARA       DEFINE    PRESTRCRT     PRESTR            3 0
     C********************************************************************
     C     *LIKE         DEFINE    ISADD1        #ADD1
     C     *LIKE         DEFINE    ISADD2        #ADD2
     C     *LIKE         DEFINE    ISADD3        #ADD3
     C     *LIKE         DEFINE    ISADD4        #ADD4
     C********************************************************************
     C* FIRST TIME ROUTINE
     C********************************************************************
     C*
     C* *--CHECK USER AUTHORIZATIONS--*
     C*
     C                   CALL      'CHKAUTHR'
     C                   PARM                    PROG
     C                   PARM                    USER
     C                   PARM                    ALLOW             1
     C                   PARM      'G'           APPL              1
     C*
     C     ALLOW         IFEQ      'N'
     C                   SETON                                        41
     C                   ENDIF
     C* *--END USER AUTHORIZATION--*
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   MOVE      UDATE         SYSDAT            8 0
     C*---------------------------------------------------------
     C                   CALL      'DATCHG'
     C                   PARM                    SYSDAT
     C                   PARM      'MDY'         INFMT             3
     C                   PARM      'YMD'         OUTFMT            3
     C                   PARM                    SYSYMD            8 0
     C*---------------------------------------------------------
     C                   EXSR      RtvStrt
     C*
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     IPSTRT1K
     C                   SETON                                        21
     C*
     C     #RCDS         IFEQ      0
     C                   WRITE     IPSTRT1R
     C                   ENDIF
     C*
     C                   EXFMT     IPSTRT1C
     C                   SETOFF                                       2122
     C                   READ      IPSTRT1K                               90
     C                   CLEAR                   ERROR
     C*
     C                   EXSR      VFM01
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C     *IN04         CASEQ     *ON           PNDSTR
     C     *IN05         CASEQ     *ON           RtvStrt
     C     *IN06         CASEQ     *ON           CHG
     C     *IN10         CASEQ     *ON           outSTR
     C     *IN18         CASEQ     *ON           CHGDTA
     C                   ENDCS
     C*
     C                   ENDDO
     C********************************************************************
     C* PNDSTR - DISPLAY PENDING STORE SCREEN
     C********************************************************************
     C     PNDSTR        BEGSR
     C*
     C                   EXSR      RtvPND
     C*
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     IPSTRT2K
     C*
     C     rrn2          IFEQ      0
     c                   eval      xdays = ' WITHIN ' + %CHAR(STRCRT) +
     C                             ' DAYS '
     C                   WRITE     IPSTRT2R
     C                   ENDIF
     C*
     C                   SETON                                        21
     C                   EXFMT     IPSTRT2C
     C                   SETOFF                                       2122
     C                   READ      IPSTRT2K                               90
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C     *IN05         CASEQ     *ON           RTVPND
     C     *IN18         CASEQ     *ON           CHGST#
     C                   ENDCS
     C*
     C     *IN12         IFEQ      *ON
     C                   EXSR      RtvStrt
     C                   GOTO      PEND
     C                   ENDIF
     C*
     C                   ENDDO
     C     PEND          TAG
     C*
     C     ENDPND        ENDSR
     C********************************************************************
     C* VALIDATE NUMBER OF DAYS FIELDS
     C********************************************************************
     C     VFM01         BEGSR
     C                   CLEAR                   ERRFLG
     C*--------------------
     C* CANNOT BE 0
     C     PRSTR         IFEQ      0
     C     IPCRT         OREQ      0
     C     STRCRT        OREQ      0
     C                   MOVEL     ERRS(5)       ERROR
     C                   MOVEL     'Y'           ERRFLG            1
     C                   ENDIF
     C*--------------------
     C* NEW STORE CREATE MUST BE LT IP ADDRESS CREATE
     C     STRCRT        IFGE      IPCRT
     C                   MOVEL     'Y'           ERRFLG            1
     C                   MOVEL     ERRS(8)       ERROR
     C                   ELSE
     C                   ENDIF
     C*--------------------
     C* IP ADDRESS CREATION MUST BE LT IP ADDRESS FILE UPATE
     C     IPCRT         IFGE      PRSTR
     C                   MOVEL     'Y'           ERRFLG            1
     C                   MOVEL     ERRS(9)       ERROR
     C                   ELSE
     C                   ENDIF
     C*
     C                   ENDSR
     C********************************************************************
     C* RtvStrt - RETRIEVE from IPSTRTPF
     C********************************************************************
     C     Rtvstrt       BEGSR
     C*
     C                   IN        *DTAARA
     C                   Z-ADD     NEWIP         #IPCRT            3 0
     C                   Z-ADD     NEWCRT        #NWCRT            2 0
     C                   Z-ADD     PRESTR        #PRSTR            3 0
     C*
     C                   MOVE      #IPCRT        IPCRT
     C                   MOVE      #NWCRT        STRCRT
     C                   MOVE      #PRSTR        PRSTR
     C*
     c                   clear                   str_daysout
     c                   clear                   s
     c                   move      *hival        daysout
     c     #rcds         cabeq     0             endrtv

     C     *LOVAL        SETLL     IPSTRTPF
     C                   READ(n)   IPSTRTPF                               95
     C     *IN95         DOWEQ     *OFF
     C*
     C                   Z-ADD     isstr         STR40             4 0
     C     STR40         CHAIN     TBLSTR                             88
     C                   CLEAR                   MONTHS
     C                   CLEAR                   DAYS
     C*
     C     STSDAT        IFNE      0
     C                   CALL      'DATE02'
     C                   PARM      SYSYMD        SYSY              8 0
     C                   PARM                    STSDAT
     C                   PARM                    DAYDIF            6 0
     C                   PARM                    MONTHS            4 0
     C                   PARM                    DAYS              6 0
     C                   PARM      'YMD'         OUTFMT
     C                   ENDIF
     C*
     c                   eval      s = s + 1
     c                   eval      store(s) = ISSTR
     c                   eval      daysout(s) = days
     C*
     C                   READ(n)   IPSTRTPF                               95
     C                   ENDDO
     C*
     C                   exsr      filsfl

     C     ENDrtv        ENDSR
     C********************************************************************
     C* FILSFL - RETRIEVE SCREEN
     C********************************************************************
     C     FILSFL        BEGSR
     C*
     C                   CLEAR                   ADD1A
     C                   CLEAR                   ADD2A
     C                   CLEAR                   ADD3A
     C                   CLEAR                   ADD4A
     C*
     C                   CLEAR                   RRN
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     IPSTRT1C
     C                   SETOFF                                       23
     C*
     c                   sorta     Str_daysout
     c                   eval      s = 1

     C                   DOW       store(s) > 0

     c     store(s)      chain(n)  ipstrtpf
     C                   MOVE      ISSTR         STR#
     C                   MOVE      ISADD1        ADD1
     C                   MOVE      ISADD2        ADD2
     C                   MOVE      ISADD3        ADD3
     C                   MOVE      ISADD4        ADD4
     C*
     C                   Z-ADD     STR#          STR40             4 0
     C     STR40         CHAIN     TBLSTR                             88
     C*
     C     1             SUBST     STRNAM:1      TEST              1
     C     TEST          LOOKUP    DIGITS                                 65
     C     *IN65         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     25            SUBST     STRNAM:X      NAME
     C                   ELSE
     C                   MOVEL(P)  STRNAM        NAME
     C                   ENDIF
     c                   eval      %subst(Name:24:2) = %subst(stadd3:22:2)
     C     10000.0001    MULT      STSDAT        OPDAT
     C*
     c                   eval      opdays = daysout(s)
     C*
     C                   SETON                                        22
     C                   ADD       1             RRN
     C                   WRITE     IPSTRT1S
     C*
     C                   eval      s = s + 1
     C                   ENDDO
     C*
     C     RRN           IFGT      1
     C                   Z-ADD     1             RRN
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* READ CHANGE
     C********************************************************************
     C     CHG           BEGSR
     C     #RCDS         CABEQ     0             ENDCHG
     C*
     C                   READC     IPSTRT1S                               90
     C     *IN90         DOWEQ     *OFF
     C                   SETOFF                                       32
     C*
     C                   CLEAR                   ADDCTR
     C                   Z-ADD     ADD1          #ADD1
     C                   Z-ADD     ADD2          #ADD2
     C                   Z-ADD     ADD3          #ADD3
     C                   Z-ADD     ADD4          #ADD4
     C     IPKEY         SETLL     IPSTRTLF
     C     IPKEY         READE     IPSTRTLF                               81
     C     *IN81         DOWEQ     *OFF
     C                   ADD       1             ADDCTR            1 0
     C     IPKEY         READE     IPSTRTLF                               81
     C                   ENDDO
     C*
     C     ADDCTR        IFGT      1
     C                   SETON                                        32
     C                   MOVEL     ERRS(3)       ERROR
     C                   GOTO      ENDRE
     C                   ENDIF
     C*
     C     STR#          CHAIN     IPSTRTPF                           80
     C     *IN80         IFEQ      *OFF
     C                   Z-ADD     ADD1          ISADD1
     C                   Z-ADD     ADD2          ISADD2
     C                   Z-ADD     ADD3          ISADD3
     C                   Z-ADD     ADD4          ISADD4
     C                   UPDATE    IPSTRTFM
     C                   ENDIF
     C*
     C     ENDRE         TAG
     C                   READC     IPSTRT1S                               90
     C                   ENDDO
     C*
     C     ENDCHG        ENDSR
     C********************************************************************
     C* CHANGE DATA AREAS
     C********************************************************************
     C     CHGDTA        BEGSR
     C     ERRFLG        CABEQ     'Y'           ENDDTA
     C*
     C                   Z-ADD     STRCRT        NEWCRT
     C                   Z-ADD     IPCRT         NEWIP
     C                   Z-ADD     PRSTR         PRESTR
     C*
     C     *LOCK         IN        *DTAARA
     C                   Z-ADD     IPCRT         NEWIP
     C                   Z-ADD     STRCRT        NEWCRT
     C                   Z-ADD     PRSTR         PRESTR
     C                   OUT       *DTAARA
     C*
     C                   EXSR      CHG
     C*
     C                   EXSR      FILSFL
     C                   MOVEL     ERRS(7)       ERROR
     C*
     C     ENDDTA        ENDSR
     C********************************************************************
     C* RTVPND - RETRIEVE SCREEN
     C********************************************************************
     C     RTVPND        BEGSR
     C*
     C                   CLEAR                   STRCRT
     c                   clear                   s
     c                   clear                   store
     c                   MOVE      *HIVAL        daysout
     C*
     C                   IN        *DTAARA
     C                   MOVE      #NWCRT        STRCRT
     C*
     C     *LOVAL        SETLL     TBLSTR
     C                   READ      TBLSTR                                 95
     C     *IN95         DOWEQ     *OFF
     C*
     C     STSDAT        IFGT      SYSYMD
     C                   Z-ADD     STRNUM        STR50             5 0
     C     STR50         CHAIN     INPIPL                             91
     C     STR50         CHAIN(n)  IPSTRTPF                           92
     C     STR50         CHAIN     STRIPPF                            93
     C*
     C     *IN91         IFEQ      *ON
     C     *IN92         ANDEQ     *ON
     C     *IN93         ANDEQ     *OFF
     C*
     C                   CALL      'DATE02'
     C                   PARM      SYSYMD        SYSY              8 0
     C                   PARM                    STSDAT
     C                   PARM                    DAYDIF            6 0
     C                   PARM                    MONTHS            4 0
     C                   PARM                    DAYS              6 0
     C                   PARM      'YMD'         OUTFMT
     C*
     c                   eval      s = s + 1
     c                   eval      store(s) = strnum
     c                   eval      daysout(s) = days
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C                   READ      TBLSTR                                 95
     C                   ENDDO
     C*
     c                   exsr      FILPND
     c
     C                   ENDSR
     C********************************************************************
     C* FILPND - RETRIEVE SCREEN
     C********************************************************************
     C     FILPND        BEGSR
     C*
     c                   eval      s = 1
     C                   CLEAR                   RRN2

     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     IPSTRT2C
     C                   SETOFF                                       23
     C*
     c                   sorta     Str_daysout

     C                   dow       store(s) > 0
     c                   eval      strnum = store(s)

     C     strnum        chain     TBLSTR
     C*
     C                   Z-ADD     Store(s)      STR50             5 0
     C                   eval      str#2 = store(s)
     C*
     C     10000.0001    MULT      STSDAT        OPDAT2
     C     10000.0001    MULT      STbact        trnovr2
     C*
     C     1             SUBST     STRNAM:1      TEST                            1
     C     TEST          LOOKUP    DIGITS                                 81                   81
     C     *IN81         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     18            SUBST     STRNAM:X      NAME2
     C                   ELSE
     C                   MOVEL(P)  STRNAM        NAME2
     C                   ENDIF
     c                   eval      %subst(Name2:24:2) = %subst(stadd3:22:2)

     C*
     C                   CALL      'DATE02'
     C                   PARM      SYSYMD        SYSY              8 0
     C                   PARM                    STSDAT
     C                   PARM                    DAYDIF            6 0
     C                   PARM                    MONTHS            4 0
     C                   PARM                    DAYS              6 0
     C                   PARM      'YMD'         OUTFMT
     C*
     c                   eval      opdys2 = daysout(s)
     C*
     C                   ADD       1             RRN2
     C                   SETON                                        22
     C                   WRITE     IPSTRT2S
     C*
     C                   eval      s = s + 1
     C                   ENDDO
     C*
     C     RRN2          IFGE      1
     C                   Z-ADD     1             RRN2
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* CHANGE DATA AREA FOR STORE CREATE DAYS
     C********************************************************************
     C     CHGST#        BEGSR
     C*
     C     STRCRT        IFGT      0
     C                   Z-ADD     STRCRT        NEWCRT
     C                   ELSE
     C                   MOVEL     ERRS(5)       ERROR
     C                   ENDIF
     C*
     C     STRCRT        IFGT      0
     C     *LOCK         IN        *DTAARA
     C                   Z-ADD     IPCRT         NEWIP
     C                   Z-ADD     STRCRT        NEWCRT
     C                   Z-ADD     PRSTR         PRESTR
     C                   OUT       *DTAARA
     C                   ENDIF
     C*
     C                   MOVEL     ERRS(7)       ERROR
     C                   ENDSR
     C********************************************************************
     C* OUTSTR - DISPLAY outstanding STORE SCREEN
     C********************************************************************
     C     OUTSTR        BEGSR
     C*
     C                   EXSR      Rtvout
     C*
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     IPSTRT3K
     C*
     C     rrn3          IFEQ      0
     c                   eval      xdays = ' WITHIN ' + %CHAR(prstr) +
     C                             ' DAYS '
     C                   WRITE     IPSTRT2R
     C                   ENDIF
     C*
     C                   SETON                                        21
     C                   EXFMT     IPSTRT3C
     C                   SETOFF                                       2122
     C                   READ      IPSTRT3K                               90
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C     *IN05         CASEQ     *ON           RTVPND
     C     *IN18         CASEQ     *ON           CHGST#
     C                   ENDCS
     C*
     C     *IN12         IFEQ      *ON
     C                   EXSR      RtvStrt
     C                   GOTO      endout
     C                   ENDIF
     C*
     C                   ENDDO
     C*
     C     ENDOUT        ENDSR
     C********************************************************************
     C* RTVout - RETRIEVE SCREEN
     C********************************************************************
     C     RTVout        BEGSR
     C*
     C                   CLEAR                   STRCRT
     c                   clear                   s
     c                   clear                   store
     c                   MOVE      *HIVAL        daysout
     C*
     C                   IN        *DTAARA
     C                   MOVE      #NWCRT        STRCRT
     C*
     C     *LOVAL        SETLL     TBLSTR
     C                   READ      TBLSTR                                 95
     C     *IN95         DOWEQ     *OFF
     C*
     C                   IF        (stsdat > SYSYMD or stsdat = 0) and
     c                             strhdo = 'S' and
     c                             strnum > 10  and
     c                             REGNUM <> 999
     C                   Z-ADD     STRNUM        STR50             5 0
     C     STR50         CHAIN     INPIPL                             91
     C     STR50         CHAIN(n)  IPSTRTPF                           92
     C     STR50         CHAIN     STRIPPF                            93
     C*
     C     *IN91         IFEQ      *ON
     C     *IN92         ANDEQ     *ON
     C     *IN93         ANDEQ     *On
     C*
     C                   IF        stsdat <> 0
     C                   CALL      'DATE02'
     C                   PARM      SYSYMD        SYSY              8 0
     C                   PARM                    STSDAT
     C                   PARM                    DAYDIF            6 0
     C                   PARM                    MONTHS            4 0
     C                   PARM                    DAYS              6 0
     C                   PARM      'YMD'         OUTFMT
     c                   else
     c                   clear                   days
     c                   endif
     C*
     c                   eval      s = s + 1
     c                   eval      store(s) = strnum
     c                   eval      daysout(s) = days
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C                   READ      TBLSTR                                 95
     C                   ENDDO
     C*
     c                   exsr      FILout
     c
     C                   ENDSR
     C********************************************************************
     C* FILout - RETRIEVE SCREEN
     C********************************************************************
     C     FILout        BEGSR
     C*
     c                   eval      s = 1
     C                   CLEAR                   RRN3

     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     IPSTRT3C
     C                   SETOFF                                       23
     C*
     c                   sorta     Str_daysout

     C                   dow       store(s) > 0
     c                   eval      strnum = store(s)

     C     strnum        chain     TBLSTR
     C*
     C                   Z-ADD     Store(s)      STR50             5 0
     C                   eval      str#2 = store(s)
     C*
     C     10000.0001    MULT      STSDAT        OPDAT2
     C     10000.0001    MULT      STbact        trnovr2
     C*
     C     1             SUBST     STRNAM:1      TEST                            1
     C     TEST          LOOKUP    DIGITS                                 81                   81
     C     *IN81         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     18            SUBST     STRNAM:X      NAME2
     C                   ELSE
     C                   MOVEL(P)  STRNAM        NAME2
     C                   ENDIF
     c                   eval      %subst(Name2:24:2) = %subst(stadd3:22:2)

     C                   CALL      'DATE02'
     C                   PARM      SYSYMD        SYSY              8 0
     C                   PARM                    STSDAT
     C                   PARM                    DAYDIF            6 0
     C                   PARM                    MONTHS            4 0
     C                   PARM                    DAYS              6 0
     C                   PARM      'YMD'         OUTFMT
     C*
     c                   eval      opdys2 = daysout(s)
     C*
     C                   ADD       1             RRN3
     C                   SETON                                        22
     C                   WRITE     IPSTRT3S
     C*
     C                   eval      s = s + 1
     C                   ENDDO
     C*
     C     RRN3          IFGE      1
     C                   Z-ADD     1             RRN3
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
     C********************************************************************
**
INVALID STORE PER TBLSTR
STORE NUMBER ALREADY IN USE
START IP ADDRESS ALREADY IN USE
STORE TYPE IS FOR INTERNAL USE
THIS FIELD MUST NOT BE ZERO
STORE IP INFORMATION UPDATED
STORE IP & CREATION DAYS HAVE BEEN UPDATED
NEW STORE CREATION DAYS MUST BE LESS THAN IP ADDRESS CREATION
IP CREATION DAYS MUST BE LESS THAN IP FILE UPDATE DAYS
**
0123456789
