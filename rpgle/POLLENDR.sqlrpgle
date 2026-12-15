     F********************************************************************
     F*  Program:     ELIMINATE UNNEC. GETSALES TASKS BY CHECKING FOR    |
     F*               SALES THAT ARE ALREADY HERE
     F*  Name:        GOTSALESR                                          |
     F*  Written By:  JEFF FLAKER                                        |
     F*  Date Written:|10|27|2000|                                       |
     F********************************************************************
     FINPIPL    IF   E           K DISK
     FTBLSTR    IF   E           K DISK
     FINVCAL    IF   E           K DISK
     F*
     FFSTBLFLD  IF   E           K DISK
     F*
     FCSHSTS    IF   E           K DISK
     FCSHREP    IF   E           K DISK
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
     D  TIMNOW                 1      6  0
     D  HH                     1      2  0
     D  HH@                    1      2
     D  MM                     3      4  0
     D  SS                     5      6  0
     D  DATE                   7     12  0
     C********************************************************************
     C     *ENTRY        PLIST
     C                   PARM                    PRCNT             3 0
     C                   PARM                    SLSCNL            4 0
     C********************************************************************
     C     STSKEY        KLIST
     C                   KFLD                    STR#4
     C                   KFLD                    XYEAR
     C                   KFLD                    XMONTH
     C                   KFLD                    XDAY
     C*
     C     EXCPTN        KLIST
     C                   KFLD                    WHY
     C                   KFLD                    STR@6
     C                   KFLD                    DESC
     C********************************************************************
     C     *DTAARA       DEFINE    PROCCANCEL    PRCCNL            4 0
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   TIME                    DTHMS
     C*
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
     C     TIMNOW        IFGT      180000
     C                   READ      INVCAL                                 92
     C                   ELSE
     C                   READP     INVCAL                                 92
     C                   ENDIF
     C*
     C     *IN92         IFEQ      *ON
     C                   EXSR      ENDIT
     C                   ELSE
     C                   Z-ADD     DATBAK        ENDDAT
     C                   Z-ADD     DATBAK        HOLDAT            8 0
     C                   ENDIF
     C*
     C                   READ      TBLSTR                                 90
     C*
     C     *IN90         DOWEQ     *OFF
     C*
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
     C                   If        @holiday = 'Y'
     C                   GOTO      READ
     C                   ENDIF
     C*
     C     STR#5         CHAIN     INPIPL                             91
     C     STSDAT        IFNE      0
     C     STSDAT        ANDLE     ENDDAT
     C     STEDAT        ANDEQ     0
     C     STEDAT        ORGT      ENDDAT
     C*
     C                   EXSR      CHKSLS
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C     READ          TAG
     C                   READ      TBLSTR                                 90
     C*
     C                   ENDDO
     C*
     C*-----------START-CALC-PERCENTAGE-AND-RETURN---------
     C*
     C                   IN        PRCCNL
     C                   Z-ADD     PRCCNL        SLSCNL
     C*
     C     TTLCNT        SUB       MISSED        NETMIS            4 0
     C                   SUB       PRCCNL        NETMIS
     C     NETMIS        IFLT      0
     C                   Z-ADD     0             NETMIS
     C                   ENDIF
     C*
     C     TTLCNT        IFNE      0
     C     NETMIS        DIV(H)    TTLCNT        #TEMP             5 4
     C                   ELSE
     C                   Z-ADD     1             #TEMP
     C                   END
     C*
     C     #TEMP         MULT      100           PRCNT             3 0
     C*-----------END---CALC-PERCENTAGE-AND-RETURN---------
     C*
     C                   EXSR      ENDIT
     C********************************************************************
     C* CHECK IF WE HAVE THE SALES
     C********************************************************************
     C     CHKSLS        BEGSR
     C                   ADD       1             TTLCNT            5 0
     C                   Z-ADD     *HIVAL        CNT               5 0
     C                   SETOFF                                       95
     C                   SETOFF                                       96
     C                   EXSR      INET
     C*
     C                   CLEAR                   WHY
     C                   CLEAR                   STR@6
     C                   CLEAR                   DESC
     C*
     C                   MOVEL     'SPECIL'      WHY               6
     C                   MOVEL     STR#4         STR@6             6
     C*
     C                   MOVEL     ENDDAT        DESC             35
     C     EXCPTN        CHAIN     FSTBLFLD                           77
     C     *IN77         CABEQ     *OFF          ENDSLS
     C*------------------
     C* INCLUDE ZERO SALES
     C*
     C     STSKEY        CHAIN     CSHSTS                             95
     C     *IN95         IFEQ      *ON
     C     CNT           ANDEQ     0
     C                   ADD       1             MISSED            5 0
     C*
     C                   ELSE
     C     STSKEY        SETLL     CSHREP                                 96
     C     *IN96         IFEQ      *OFF
     C     CNT           ANDEQ     0
     C                   ADD       1             MISSED            5 0
     C                   ENDIF
     C                   ENDIF
     C     ENDSLS        ENDSR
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
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
