     F********************************************************************
     F*  Program:     ELIMINATE UNNEC. GETSALES TASKS BY CHECKING FOR    |
     F*               SALES THAT ARE ALREADY HERE
     F*  Name:        GOTSALESR                                          |
     F*  Written By:  JEFF FLAKER                                        |
     F*  Date Written:|10|27|2000|                                       |
     F********************************************************************
     FTBLSTR    IF   E           K DISK
     FINVCAL    IF   E           K DISK
     F*
     FCSHSTS    IF   E           K DISK
     FCSHREP    IF   E           K DISK
     FLLPJRNLH  IF   E           K DISK
     FFSPLUG    IF   E           K DISK
     FMISSLSPF  UF A E           K DISK
     D********************************************************************
     D                 DS                  INZ
     D  ENDDAT                 1      8  0
     D  YY                     3      4
     D  XYEAR                  1      4  0
     D  XMONTH                 5      6  0
     D  XDAY                   7      8  0
     D*
     D                 DS                  INZ
     D  DTHMS                  1     12  0
     D  HH                     1      2  0
     D  HH@                    1      2
     D  MM                     3      4  0
     D  SS                     5      6  0
     D  HHMM                   1      4  0
     D  DATE                   7     12  0

     d ValidYN         s              1
     I********************************************************************
     IRLPJRNLH
     I              EJSTORE                     EJSTR
     I              EJMEMBER                    EJMBR
     I              EJDAY01                     EJDY01
     I              EJDAY02                     EJDY02
     I              EJDAY03                     EJDY03
     I              EJDAY04                     EJDY04
     I              EJDAY05                     EJDY05
     I              EJDAY06                     EJDY06
     I              EJDAY07                     EJDY07
     I              EJDAY08                     EJDY08
     I              EJDAY09                     EJDY09
     I              EJDAY10                     EJDY10
     I              EJMOREDAY                   EJMORE
     I              EJRECORDS                   EJRCDS
     I              EJCREATED                   EJCTDT
     I              EJCREATET                   EJCTTM
     C********************************************************************
     C     *ENTRY        PLIST
     C                   PARM                    GOTSLS            1
     C********************************************************************
     C     STSKEY        KLIST
     C                   KFLD                    STR#4
     C                   KFLD                    XYEAR
     C                   KFLD                    XMONTH
     C                   KFLD                    XDAY
     C*
     C     MISKEY        KLIST
     C                   KFLD                    ENDDAT
     C                   KFLD                    STR#4
     C*
     C     FSKEY         KLIST
     C                   KFLD                    STR#4
     C                   KFLD                    ENDDAT
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   TIME                    DTHMS
     C*--------------------
     C* CHECK FOR PREVIOUS DAY'S MISSING SALES
     C                   READ      MISSLSPF                               95
     C     *IN95         DOWEQ     *OFF
     C* CHEKC TO SEE IF STORE DID A CLOSING
     C                   Z-ADD     MSDATE        #DATE
     C*
     C                   CALL      'CHKSODR'
     C                   PARM                    MSSTOR
     C                   PARM                    MSDATE
     C                   PARM      0             #time             4 0
     C                   PARM                    SODSTS            1
     C*
     C                   IF        sodsts = 'A'                                 CLOSED SAME DAT
     C                   GOTO      NEXT
     C                   ENDIF
     C*
     C                   Z-ADD     MSSTOR        STR#5             5 0
     C                   MOVE      STR#5         STR5@             5
     C                   Z-ADD     MSSTOR        STR#4             4 0
     C                   Z-ADD     MSDATE        ENDDAT
     C*
     C                   EXSR      CHKPLG
     C*
     C                   EXSR      CHKSLS
     C                   EXSR      CHKEJ
     C*
     C     NEXT          TAG
     C                   READ      MISSLSPF                               95
     C                   ENDDO
     C********************************************************************
     C                   CALL      'DATE05'
     C                   PARM      DATE          BEGDAT            8 0
     C                   PARM                    PENDDT            8 0
     C                   PARM                    DIFF              6 0
     C*
     C     PENDDT        MULT      10000.0001    #DATE             8 0
     C                   Z-ADD     #DATE         ENDDAT
     C*
     C     ENDDAT        SETLL     INVCAL
     C*
     C                   READP     INVCAL                                 92
     C     *IN92         IFEQ      *ON
     C                   EXSR      ENDIT
     C                   ELSE
     C                   Z-ADD     DATBAK        ENDDAT
     C                   Z-ADD     DATBAK        HOLDAT            8 0
     C                   ENDIF
     C*
     C                   READ      TBLSTR                                 90
     C     *IN90         DOWEQ     *OFF
     c     strnum        cablt     10            read

     c                   call      'CHKSTR#'
     c                   parm                    STRNUM
     c                   parm                    ValidYN
     c                   if        ValidYN = 'N'
     c                   goto      read
     c                   endif

     C                   if        stsdat > ENDDAT
     c                   goto      read
     c                   endif

     C* CHEck TO SEE IF STORE DID A CLOSING
     C                   z-add     hhmm          #time             4 0
     C                   CALL      'CHKSODR'
     C                   PARM                    STRNUM
     C                   PARM                    DATBAK
     C                   PARM                    #time
     C                   PARM                    SODSTS            1
     C*    --------------------------------------
     c                   if        SODSTS <> 'C' and SODSTS <> 'B'
     C                   Z-ADD     STRnum        STR#4             4 0
     C*
     C     *INU1         IFEQ      *ON
     C     MISKEY        CHAIN     MISSLSFM                           90
     C     *IN90         IFEQ      *ON
     C                   Z-ADD     ENDDAT        MSDATE
     C                   Z-ADD     STR#4         MSSTOR
     C                   WRITE     MISSLSFM
     C                   ENDIF
     C                   ENDIF

     C                   GOTO      READ
     C                   ENDIF
     C*    --------------------------------------
     C     STRHDO        IFEQ      'S'
     C     STPOLL        ANDEQ     'Y'
     C                   Z-ADD     STRNUM        STR#5             5 0
     C                   MOVE      STR#5         STR5@             5
     C                   Z-ADD     STR#5         STR#4             4 0
     C*
     c                   move      str#5         p@store
     c                   move      holdat        p@ymd
     c                   call      'CHKHOLIDYR'
     c                   parm                    p@store           5
     c                   parm                    p@YMD             8
     c                   parm                    @holiday          1
     c                   parm                    @dayweek          1
     C*
     C                   IF        @holiday = 'Y'
     C                   GOTO      READ
     C                   ENDIF
     C*    ------------------------
     C                   EXSR      CHKSLS
     C*
     C                   EXSR      CHKEJ
     C                   ENDIF
     C*
     C     READ          TAG
     C                   READ      TBLSTR                                 90
     C*
     C                   ENDDO
     C*
     C                   EXSR      ENDIT
     C********************************************************************
     C* CHECK IF WE HAVE THE SALES
     C********************************************************************
     C     CHKSLS        BEGSR
     C                   Z-ADD     *HIVAL        CNT               5 0
     C                   MOVE      *BLANK        @GETSL            1
     C*
     C                   SETOFF                                       95
     C                   SETOFF                                       96
     C                   EXSR      INET
     C*------------------
     C* INCLUDE ZERO SALES
     C*
     C     STSKEY        CHAIN     CSHSTS                             95
     C     *IN95         IFEQ      *ON
     C     CNT           ANDEQ     0
     C*
     C                   CALL      'CHKSLSCL'
     C                   PARM                    STR5@
     C                   PARM                    EXIST             1
     C                   PARM      ' '           DAY               2
     C     EXIST         CABNE     'N'           ENDSLS
     C*
     C                   MOVE      'Y'           @GETSL
     C*
     C                   ELSE
     C     STSKEY        SETLL     CSHREP                                 96
     C     *IN96         IFEQ      *OFF
     C     CNT           ANDEQ     0
     C*
     C                   CALL      'CHKSLSCL'
     C                   PARM                    STR5@
     C                   PARM                    EXIST             1
     C                   PARM      ' '           DAY               2
     C     EXIST         CABNE     'N'           ENDSLS
     C*
     C                   MOVE      'Y'           @GETSL
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C     @GETSL        IFEQ      'Y'
     C                   EXSR      GETSLS
     C                   ELSE
     C                   Z-ADD     STR#5         STR#4             4 0
     C     MISKEY        CHAIN     MISSLSFM                           90
     C     *IN90         IFEQ      *OFF
     C                   DELETE    MISSLSFM
     C     'LATE'        CAT       'SLSCL':0     PGM              10
     C                   MOVE      MSDATE        @DATE             8
     C                   CALL      PGM
     C                   PARM                    STR5@
     C                   PARM                    @DATE
     C                   ENDIF
     C                   ENDIF
     C*
     C     ENDSLS        ENDSR
     C********************************************************************
     C* GET THE SALES
     C********************************************************************
     C     GETSLS        BEGSR
     C                   MOVE      XMONTH        XMNTH@            2
     C                   MOVE      XDAY          XDAY@             2
     C     XMNTH@        CAT       XDAY@         DATE@@            4
     C     DATE@@        CAT       YY            DATE@             6
     C                   MOVE      'Y'           GOTSLS
     C*
     C     *INU1         IFEQ      *ON
     C                   Z-ADD     STR#5         STR#4             4 0
     C     MISKEY        CHAIN     MISSLSFM                           90
     C     *IN90         IFEQ      *ON
     C                   Z-ADD     ENDDAT        MSDATE
     C                   Z-ADD     STR#4         MSSTOR
     C                   WRITE     MISSLSFM
     C                   ENDIF
     C*
     C                   ELSE
     C*
     C                   EXSR      PING
     C     PASS          IFEQ      'Y'
     C                   CALL      'MISSLSCL'
     C                   PARM                    STR5@
     C                   PARM                    DATE@
     C                   ENDIF
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* CHECK  FOR EJ
     C********************************************************************
     C     CHKEJ         BEGSR
     C*
     C                   Z-ADD     0             EJCNT             3 0
     C                   CLEAR                   @DAY
     C                   MOVE      XDAY          XDAY@
     C                   MOVE      XMONTH        XMNTH@            2
     C*
     C     XMNTH@        CAT       '-':0         @DAY              8
     C                   CAT       XDAY@:0       @DAY
     C                   CAT       '-':0         @DAY
     C                   CAT       YY:0          @DAY
     C*
     C/EXEC SQL
     C+ SELECT COUNT(*) INTO :EJCNT FROM PLPJRNLH WHERE ((EJSTORE =
     C+ :STR#5) and (EJDAY01 = :@DAY or EJDAY02 = :@DAY or EJDAY03 =
     C+ :@DAY or EJDAY04 = :@DAY or EJDAY05 = :@DAY or EJDAY06 = :@DAY or
     C+ EJDAY07 = :@DAY or EJDAY08 = :@DAY or EJDAY09 = :@DAY or EJDAY10
     C+ = :@DAY))
     C/END-EXEC
     C*
     C     EJCNT         IFEQ      0
     C*
     C                   MOVE      'E'           EXIST
     C                   CALL      'CHKSLSCL'
     C                   PARM                    STR5@
     C                   PARM                    EXIST             1
     C                   PARM                    DAY
     C*
     C     EXIST         IFEQ      'N'
     C*
     C     STR#5         SETGT     LLPJRNLH
     C     STR#5         READPE    LLPJRNLH                               90
     C     *IN90         IFEQ      *OFF
     C     EJMORE        ANDNE     '+'
     C*
     C                   EXSR      PING
     C     PASS          IFEQ      'Y'
     C     XMNTH@        CAT       XDAY@         DATE@
     C                   CAT       YY:0          DATE@             6
     C     'GETEJ'       CAT       'NTCLA'       @PGM             10
     C                   CALL      @PGM
     C                   PARM                    STR5@
     C                   PARM                    DATE@
     C                   MOVE      'Y'           GOTSLS
     C                   ENDIF
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C                   ENDIF
     C*
     C     ENDEJ         ENDSR
     C********************************************************************
     C* PING STORE TO SEE IF IT IS UP
     C********************************************************************
     C     PING          BEGSR
     C                   CLEAR                   PASS
     C                   CLEAR                   TYPE
     C                   MOVE      'SVR'         TYPE              3
     C*
     C                   CALL      'PINGRW'
     C                   PARM                    STR#5
     C                   PARM      TYPE          TYPE              3
     C                   PARM                    PASS              1
     C*
     C                   ENDSR
     C********************************************************************
     C* CHECK  FOR INTERNET ONLY SALES
     C********************************************************************
     C     INET          BEGSR
     C/EXEC SQL
     C+ SELECT COUNT(*) INTO :CNT FROM CSHREP WHERE (STRNUM = :STR#5 AND
     C+ TYEAR = :XYEAR AND TMONTH = :XMONTH AND TDAY = :XDAY) AND (REGSTR
     C+ between 1 and 20)
     C/END-EXEC
     C                   ENDSR
     C********************************************************************
     C* CHECK FOR PLUGGED SALES
     C********************************************************************
     C     CHKPLG        BEGSR
     C                   SETOFF                                       50
     C                   Z-ADD     0             FSALES            8 0
     C     FSKEY         SETLL     FSPLUG
     C     FSKEY         READE     FSPLUG                                 50                   50
     C     *IN50         DOWEQ     *OFF
     C                   ADD       PLUG$         FSALES
     C     FSKEY         READE     FSPLUG                                 50                   50
     C                   ENDDO
     C*
     C     FSALES        IFEQ      0
     C                   Z-ADD     STR#5         STR#4             4 0
     C     MISKEY        CHAIN     MISSLSFM                           90
     C     *IN90         IFEQ      *OFF
     C                   DELETE    MISSLSFM
     C                   ENDIF
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
