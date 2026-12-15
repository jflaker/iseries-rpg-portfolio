     F********************************************************************
     F*                                                               *
     F* PROGRAM NAME : PRTMISSLSR                                     *
     F* PROGRAM USE  : MISSING STORES REPORT W/REASONS FROM MISSING   *
     F* DATE WRITTEN : |03|16|2001|                                   *
     F* AUTHOR:      : JEFF FLAKER                                    *
     F* CLONE OF CSH044P FOR MODIFICATION                             *
     F********************************************************************
     FTBLSTR    IF   E           K DISK
     FICLCTL    IF   E           K DISK
     FCSHSTS    IF   E           K DISK
     FCSHREP    IF   E           K DISK
     FCSHRCT    IF   E           K DISK
     FINVCAL    IF   E           K DISK
     FFSPLUG    IF   E           K DISK
     FIPSTSPF   IF   E           K DISK
     FINPIPL    IF   E           K DISK
     FHOLIDYPF  IF   E           K DISK
     Fpossodpf  IF   E           K DISK
     Fpolldate  IF   E             DISK
     ferrusrpf  if   e           k disk

     FREPORT    O    F  132        PRINTER OFLIND(*INOF)  usropn
     D********************************************************************
     D DIGITS          S              1    DIM(10) CTDATA PERRCD(10)
     D CY              S              4    DIM(100)
     D CY2             S              2    DIM(100)
     d A               s              3  0 inz(1)
     D********************************************************************
     d stotal          s              4  0
     d smissing        s              4  0
     d smisspct        s              3  0
     d sretieved       s              4  0
     D********************************************************************
     D                 DS                  INZ
     D  XXDATE                 1      8  0
     D  XYEAR                  1      4  0
     D  XMONTH                 5      6  0
     D  XDAY                   7      8  0
     D  DAY@                   7      8
     D*
     D                 DS                  INZ
     D  XDATE                  1      8  0
     D  MONTH                  1      2  0
     D  DAY                    3      4  0
     D  YEAR                   5      8  0

     d Q               s              1    inz('''')
     d Keyed           s             10    inz('MISSSALES')
     d DSTD            s             40    inz('Missing Sales')
     d Exist           s              1

      /COPY lntsrc/lntsrcile,QCMDEXCPR
     C********************************************************************
     C     KEYS          KLIST
     C                   KFLD                    #STR4             4 0
     C                   KFLD                    YEAR              4 0
     C                   KFLD                    MONTH             2 0
     C                   KFLD                    DAY               2 0
     C                   KFLD                    REGSTR            3 0

     C     STSKEY        KLIST
     C                   KFLD                    STRNUM
     C                   KFLD                    XYEAR
     C                   KFLD                    XMONTH
     C                   KFLD                    XDAY

     C     IPSTS1        KLIST
     C                   KFLD                    #STR5
     C                   KFLD                    TYPE              3

     C     FSKEY         KLIST
     C                   KFLD                    STRNUM
     C                   KFLD                    XXDATE

     C     CLOKEY        KLIST
     C                   KFLD                    STRNUM
     C                   KFLD                    XXDATE

     C     HOLKEY        KLIST
     C                   KFLD                    HOLDAT
     C                   KFLD                    STCNTR
     C                   KFLD                    @STPR
     C********************************************************************
     C     *LIKE         DEFINE    REPAMT        ZSALES
     C     *LIKE         DEFINE    STEDAT        $STEDT
     C     *LIKE         DEFINE    STSDAT        $STSDT
     C********************************************************************
     C     *ENTRY        PLIST
     C                   PARM                    FDATE@            8
     C                   PARM                    TDATE@            8
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     c                   time                    hhmmss            6 0
     c                   open      report
     c                   if        %parms = 2
     C                   MOVEL     FDATE@        FRTEMP            8 0
     C                   MOVEL     TDATE@        TOTEMP            8 0

     C                   CALL      'DATCHG'
     C                   PARM                    FRTEMP
     C                   PARM      'MDY'         INFRM             3
     C                   PARM      'YMD'         OUTFRM            3
     C                   PARM                    FRDATE            8 0

     C                   CALL      'DATCHG'
     C                   PARM                    TOTEMP
     C                   PARM      'MDY'         INFRM
     C                   PARM      'YMD'         OUTFRM
     C                   PARM                    TODATE            8 0
     c                   else
     c                   read      polldate
     c                   eval      FrDate = DatCur
     C                   CALL      'DATCHG'
     C                   PARM                    FRDATE
     C                   PARM      'YMD'         INFRM             3
     C                   PARM      'MDY'         OUTFRM            3
     C                   PARM                    FRTEMP            8 0

     c                   eval      TODate = DatCur
     C                   CALL      'DATCHG'
     C                   PARM                    TODATE
     C                   PARM      'YMD'         INFRM             3
     C                   PARM      'MDY'         OUTFRM            3
     C                   PARM                    TOTEMP            8 0
     c                   endif

     C                   EXSR      FILRPT
     C                   EXCEPT    LRDONE
     c                   close     report

     c                   if        %parms = 0
     c                   eval      cmd = 'CD DIR(/)'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c                   eval      cmd = 'CD DIR(' + Q + '/QDLS' + Q + ')'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c                   eval      cmd = 'MD DIR(MISSSALE)'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c                   eval      cmd = 'CD DIR(MISSSALE)'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c                   eval      cmd = 'ADDLIBLE LIB(SPLAMATIC)'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c                   eval      Cmd = 'SPLCONVERT FILE(REPORT)' +
     c                                   ' TOOBJ(MISSSALE.PDF)' +
     c                                   ' TRANSFORM(*PDF)'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)

     c     Keyed         setll     ERRUSRPF
     c     Keyed         reade     ERRUSRPF
     c                   dow       not %eof
     c                   eval      cmd = 'SNDDST TYPE(*DOC)' +
     c                             ' TOINTNET((' + %trim(INTADR) + '))' +
     c                             ' DSTD(' + Q + %trim(DSTD) + Q + ')'+
     c                             ' DOC(MISSSALE.PDF) FLR(MISSSALE)' +
     c                             ' DOCID(*NONE)'
     c                   callp     qcmdexc(Cmd:CmdLen)

     c     Keyed         reade     ERRUSRPF
     c                   enddo

     c                   eval      cmd='DEL OBJLNK(MISSSALE.PDF)'
     c                   callp     qcmdexc(Cmd:CmdLen)
     c                   eval      cmd = 'CD DIR(' + Q + '/QDLS' + Q + ')'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)
     c                   eval      cmd='RD DIR(MISSSALE) RMVLNK(*YES)'
     c                   callp     qcmdexc(Cmd:CmdLen)
     c                   endif

     C                   EXSR      ENDIT
     C********************************************************************
     C*--- LOAD SUBFILE
     C********************************************************************
     C     FILRPT        BEGSR
     C                   EXCEPT    HEAD
     C** Read invcal here
     C                   SETOFF                                       98
     C     FRDATE        SETLL     INVCAL
     C                   READ      INVCAL                                 98                   98
     C     *IN98         DOWEQ     *OFF

     C     DATBAK        IFGT      TODATE
     C                   SETON                                        98
     C                   GOTO      ENDFIL
     C                   END

     C                   Z-ADD     DATBAK        XXDATE
     C                   Z-ADD     DATBAK        HOLDAT            8 0
     C     DATBAK        MULT      10000.0001    XDATE
     C                   MOVEL     XDATE         XDATE6            6 0
     C                   MOVE      XDATE         @YY               2
     C                   MOVE      @YY           XDATE6
     C                   EXCEPT    DTHEAD
     C*------------------
     C                   CLEAR                   CY
     C                   CLEAR                   CY2
     C                   EXSR      GETSTR
     C*------------------
     C                   READ      INVCAL                                 98                   98
     C                   ENDDO

     C     ENDFIL        ENDSR
     C********************************************************************
     C* GET NEXT STORE
     C********************************************************************
     C     GETSTR        BEGSR
     C                   SETOFF                                       21
     C     *LOVAL        SETLL     TBLSTR
     C                   READ      TBLSTR                                 21
     C     *IN21         DOWEQ     *OFF
     C                   Z-ADD     STEDAT        $STEDT

     C     STRHDO        IFNE      'S'
     C     $STEDT        ORNE      0
     C     $STEDT        ANDLT     TODATE
     C                   GOTO      READ
     C                   ENDIF

     C     STPOLL        IFNE      'Y'
     C                   GOTO      READ
     C                   ENDIF

     c                   clear                   namstr           30
     C                   Z-ADD     STRNUM        #STR5             5 0
     C     1             SUBST     STRNAM:1      TEST              1
     C     TEST          LOOKUP    DIGITS                                 65
     C     *IN65         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     25            SUBST     STRNAM:X      NAMSTR
     C                   ELSE
     C     25            SUBST     STRNAM:1      NAMSTR
     c                   endif

     c                   eval      %subst(namstr:29:2) = %subst(stadd3:22:2)

     C* IF SUNDAY, CHECK IF THAT STORE IS OPEN ON SUNDAY

     C     DATDAY        IFEQ      1
     C     STSNDY        ANDEQ     'N'
     C                   GOTO      READ
     C                   ENDIF
     C*
     C* CHECK IF STORE IS OPEN DURING THIS PERIOD
     C*
     C                   Z-ADD     STSDAT        $STSDT
     C*
     C     $STSDT        IFEQ      0
     C     $STSDT        ORGT      XXDATE
     C                   GOTO      READ
     C                   END
     C*
     C                   EXSR      OFF
     C     BYPASS        IFEQ      'Y'
     C                   GOTO      READ
     C                   ELSE
     C                   EXSR      CHKSLS
     C                   ENDIF
     C*
READ C     READ          TAG
     C*
     C     *INOF         IFEQ      *ON
     C                   EXCEPT    HEAD
     C                   EXCEPT    DTHEAD
     C                   ENDIF
     C*
     C                   READ      TBLSTR                                 21
     C                   ENDDO
     C*
     C     ENDGET        ENDSR
     C*****************************************************************-----
     C* CHECK FOR PLUGGED SALES
     C*****************************************************************-----
     C     CHKSLS        BEGSR
     C                   SETOFF                                       949596
     C*--------------------
     C* CHECK IF STORE WAS PLUGGED
     C                   SETOFF                                       50
     C                   Z-ADD     0             FSALES            8 0
     C     FSKEY         SETLL     FSPLUG
     C     FSKEY         READE     FSPLUG                                 50                   50
     C     *IN50         DOWEQ     *OFF
     C                   ADD       PLUG$         FSALES
     C     FSKEY         READE     FSPLUG                                 50                   50
     C                   ENDDO
     C*
     C     FSALES        IFNE      0
     C                   SETON                                        94
     C                   ENDIF
     C*------------------
     C                   Z-ADD     STRNUM        #STR5             5 0
     C                   MOVE      #STR5         STR5@             5
     C*
     C                   CLEAR                   REASON           16
     C     STSKEY        CHAIN     CSHSTS                             95
     C     *IN95         IFEQ      *ON
     C                   EXSR      SLSSTS
     C                   ENDIF
     C*------------------
     C* INCLUDE ZERO SALES IN REPORT
     C* AND PUT AN '*' NEXT TO THE STORE #
     C                   Z-ADD     *HIVAL        CNT               5 0
     C                   SETOFF                                       96
     C*
     C     *IN95         IFEQ      *OFF
     C     STSKEY        SETLL     CSHREP                                 96
     C                   ENDIF
     C     *IN96         IFEQ      *OFF
     C                   EXSR      SLSSTS
     C                   ELSE
     C/EXEC SQL
     C+ SELECT COUNT(*) INTO :CNT FROM CSHREP WHERE (STRNUM = :#STR5 AND
     C+ TYEAR = :XYEAR AND TMONTH = :XMONTH AND TDAY = :XDAY) AND (REGSTR
     C+ between 1 and 20)
     C/END-EXEC
     C     CNT           IFEQ      0
     C                   SETOFF                                       94
     C                   EXSR      SLSSTS
     C                   ENDIF
     C*                  *********
     C                   ENDIF
     C*
     C     FSALES        IFEQ      0
     C     CNT           ANDGT     0
     C                   CLEAR                   REASON
     C                   ENDIF
     C*------------------
     C     *IN95         IFEQ      *ON
     C     *IN96         OREQ      *OFF
     C     *IN94         OREQ      *ON
     C     CNT           OREQ      0
     C     STRNUM        CHAIN     ICLCTL                             88                    8
     C*
     C     STPOLL        IFEQ      'F'
     C                   CLEAR                   ACTSLS
     C                   CLEAR                   REASON
     C                   Z-ADD     STRNUM        #STR5             5 0
     C                   MOVE      #STR5         STR5@             5
     c                   eval      reason = 'Inv Frozen'
     C                   ENDIF
     C*
     C                   EXSR      CALSLS

     c                   add       1             stotal
     c                   if        actsls > 0
     c                   add       1             sretrieved
     C                   else
     c                   add       1             smissing
     c                   endif

     C                   EXCEPT    DETAIL
     C                   ENDIF
     C*
     C     ENDSLS        ENDSR
     C*****************************************************************-----
     C* CHECK SALES STATUS
     C*****************************************************************-----
     C     SLSSTS        BEGSR
     C                   CLEAR                   REASON
     C*
     C                   CALL      'CHKSLSCL'
     C                   PARM                    STR5@
     C                   PARM                    EXIST             1
     C                   PARM                    DAY@
     C* * * * * * * * * * * * * * * * * * * * * * * * * * *
     C     EXIST         IFEQ      'N'
     C*                  ********
     C     CNT           IFEQ      0
     c                   eval      reason = 'I-NET Only'
     C                   ENDIF
     C*                  ********
     c                   eval      reason = 'MISSING'
     C*
     C                   MOVE      'RTR'         TYPE
     C     IPSTS1        CHAIN     IPSTSPF                            50
     C     *IN50         IFEQ      *OFF
     C     IPSTS         IFEQ      'FAILED'
     c                   eval      reason = 'NO COMMS'
     C                   GOTO      ENDSTS
     C                   ENDIF
     C                   ELSE
     c                   eval      reason = 'No Status'
     C                   GOTO      ENDSTS
     C                   ENDIF
     C*
     C                   MOVE      'SVR'         TYPE
     C*
     C     IPSTS1        CHAIN     IPSTSPF                            50
     C     IPSTS         IFEQ      'FAILED'
     c                   eval      reason = 'No Communication'
     C                   GOTO      ENDSTS
     C                   ENDIF
     C*
     C     #STR5         CHAIN     INPIPL                             51
     C     INJOBM        IFEQ      'ALT'
     C     INDIRE        ANDEQ     'DIR'
     c                   eval      reason = 'Alt Server'
     C                   GOTO      ENDSTS
     C                   ENDIF
     C*
     C                   IF        Reason =  'MISSING'
     c                   call      'CHKSODR'
     c                   parm      #str5         #str4
     c                   parm      datbak        #date             8 0
     c                   parm      0             #time             4 0
     c                   parm                    SODSTS            1
     C*
     c                   if        SODSTS <> 'C' and SODSTS <> 'B'
     c                   eval      reason = 'No Closing'
     C                   ENDIF
     C                   ENDIF
     C*
     C                   ENDIF
     C* * * * * * * * * * * * * * * * * * * * * * * * * * *
     C     EXIST         IFEQ      'D'
     c                   eval      reason = 'UNPROCESSED'
     C                   SETON                                        72
     C                   ENDIF

     C     EXIST         IFEQ      'P'
     c                   eval      reason = 'PROCESSING'
     C                   SETON                                        73
     C                   ENDIF

     C     EXIST         IFEQ      'C'
     c                   eval      reason = 'CHECKING'
     C                   SETON                                        74
     C                   ENDIF

     C     EXIST         IFEQ      'S'
     c                   eval      reason = 'RETRIEVING'
     C                   SETON                                        75
     C                   ENDIF

     C     EXIST         IFEQ      'E'
     c                   eval      reason = 'Processing Error'
     C                   SETON                                        75
     C                   ENDIF
     C     ENDSTS        ENDSR
     C********************************************************************
     C* CALC ACTUAL SALES
     C********************************************************************
     C     CALSLS        BEGSR
     C                   Z-ADD     #STR5         #STR4
     C                   Z-ADD     0             ACTSLS            8 0
     C     KEYS          SETLL     CSHREP
     C     KEYS          READE     CSHREP                                 90
     C     *IN90         DOWEQ     *OFF
     C*
     C     RCTLIN        IFLT      100
     C     RCTLIN        CHAIN     CSHRCT                             91
     C     RCTCD         IFEQ      '+'
     C                   ADD       REPAMT        ACTSLS
     C                   ELSE
     C                   SUB       REPAMT        ACTSLS
     C                   ENDIF
     C*
     C                   ENDIF
     C*
     C     KEYS          READE     CSHREP                                 90
     C                   ENDDO
     C                   ENDSR
     C********************************************************************
     C* CHECK HOLIDAY
     C********************************************************************
     C     OFF           BEGSR
     C                   CLEAR                   BYPASS
     C*
     C     2             SUBST     STADD3:22     @STPR             2
     C     STCNTR        CAT       @STPR         @CNST             4
     C                   if        %lookup(@cnst:cy) <> 0
     C                   MOVE      'Y'           BYPASS            1
     C                   GOTO      ENDOFF
     C                   ENDIF
     C*
     C                   if        %lookup(STCNTR:cy2) <> 0
     C                   MOVE      'Y'           BYPASS            1
     C                   GOTO      ENDOFF
     C                   ENDIF
     C*--------------------
     C* CHECK THE HOLIDAY SCHEDULE BECAUSE IT MAY BE A HOLIDAY
     C*
     C                   SETOFF                                       8688
     C     HOLKEY        CHAIN     HOLIDYPF                           86
     C     *IN86         IFEQ      *ON
     C                   CLEAR                   @STPR
     C     HOLKEY        CHAIN     HOLIDYPF                           88
     C                   ENDIF
     C*
     C     *IN86         IFEQ      *OFF
     C     *IN88         OREQ      *OFF
     C*--------------------
     C     *IN86         IFEQ      *OFF
     C     STCNTR        CAT       @STPR         @CNST             4
     C     *BLANKS       LOOKUP    CY(A)                                  87
     C                   MOVE      'Y'           BYPASS            1
     C                   MOVE      @CNST         CY(A)
     C                   ENDIF
     C*--------------------
     C     *IN88         IFEQ      *OFF
     c     @stpr         andeq     *blanks
     C     *BLANKS       LOOKUP    CY2(A)                                 86
     C                   MOVE      'Y'           BYPASS            1
     C                   MOVE      STCNTR        CY2(A)
     C                   ENDIF
     C*--------------------
     C                   Z-ADD     0             STRNUM
     C                   CLEAR                   STRNAM
     C     @STPR         IFNE      *BLANKS
     C     STCNTR        CAT       @STPR:1       STRNAM
     C                   CAT       DESCR:1       STRNAM
     C                   ELSE
     C     STCNTR        CAT       DESCR:1       STRNAM
     C                   ENDIF
     C*
     C                   CLEAR                   ACTSLS
     C                   CLEAR                   FSALES
     c                   eval      reason = 'HOLIDAY'

     c                   add       1             stotal            4 0
     c                   if        actsls > 0
     c                   add       1             sretrieved        4 0
     C                   else
     c                   add       1             smissing          4 0
     c                   endif

     C                   EXCEPT    DETAIL
     C                   ENDIF
     C*
     C     ENDOFF        ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
     O********************************************************************
     OREPORT    E            HEAD           1 02
     O                                           10 'PRTMISSLSR'
     O                                          120 'Date:'
     O                       *DATE         Y    130
     O********************************************************************
     OREPORT    E            HEAD           2
     O                                            5 'Page:'
     O                       PAGE          Z     10
     O                                           65 'Missing Stores From'
     O                       FRTEMP        y     76
     O                                           79 'To'
     O                       TOTEMP        y     90
     O                                          120 'Time:'
     O                       hhmmss             130 ' 0:  :  '
     O********************************************************************
     OREPORT    E            HEAD           2
     O                                           19 'STORE #'
     O                                           35 'STORE NAME'
     O                                           70 'FLASH SALES'
     O                                           91 'ACTUAL SALES'
     O                                          111 'REASON MISSING'
     O********************************************************************
     OREPORT    E            DTHEAD         2
     O                       XDATE         Y     20
     O*
     O********************************************************************
     OREPORT    E            DETAIL         1
     O                       STRNUM        Z     19
     O                       namstr              55
     O                       FSALES        JB    71
     O                       ACTSLS        JB    92
     O                       REASON         B   113
     O********************************************************************
     OREPORT    E            LRDONE      1  1
     o                                           46 'Total:'
     o                       stotal        z     51
     o                                           64 'Missing:'
     o                       smissing      z     69
     o                                           84 'Retrieved:'
     o                       sretrieved    z     89
     OREPORT    E            LRDONE      1
     O                                           78 ' '
     O                                           78 '**** END OF REPORT ****'
**
0123456789
