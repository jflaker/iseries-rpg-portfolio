     F********************************************************************
     F*  Application:  REORG LIBRARY LIST                                |
     F*  Written By:   JEFF FLAKER                                       |
     F*  Date Written: |  |  |    |                                      |
     F********************************************************************
     FRGZLIBD   CF   E             WORKSTN SFILE(ADDLIBS:ADDRRN)
     f                                     SFILE(CURRLIBS:LIBRRN)
     f
     FRGZLIBPF  UF A E           K DISK
     D********************************************************************
     d/COPY lntsrc/lntsrcile,QCMDEXCPR
     D********************************************************************
     d Added           s              1
     d #rcds           s              5  0

     D                SDS
     D*-------------------->PROGRAM NAME
     D  PROG                   1     10
     D*-------------------->USER PROFILE
     D  USER                 254    263
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   EXSR      UserAuth

     C                   DOW       *in03 = *OFF
     C                   EXSR      CurrLibSfl
     C                   WRITE     CurrLibR
     C                   SETON                                        21
     C                   IF        #RCDS <> 0
     C                   SETON                                        22
     C                   ENDIF
     C                   EXFMT     CURRLIBC
     C                   SETOFF                                       2122
     C                   READ      CurrLibR                               91
     C                   CLEAR                   ERROR
     C     *IN03         CASEQ     *ON           ENDIT
     C     *IN05         CASEQ     *ON           CurrLibSfl
     C     *IN06         CASEQ     *ON           CurrLibChg
     C     *IN18         CASEQ     *ON           FilLibSfl
     C                   ENDCS
     C                   ENDDO
     C********************************************************************
     C* USER AUTHORIZATION
     C********************************************************************
     C     UserAuth      BEGSR
     C                   CALL      'GETSYSNM'
     C                   parm                    sysname           8
     c     sysname       cabne     '*COMPANY*'      enduserauth
     C*
     C                   CALL      'CHKAUTHR'
     C                   PARM                    PROG
     C                   PARM                    USER
     C                   PARM                    ALLOW             1
     C                   PARM      'G'           APPL              1
     C                   IF        ALLOW = 'N'
     C                   eval      *in41 = *on
     C                   ENDIF
     C     enduserauth   ENDSR
     C********************************************************************
     C* CurrLibSfl - RETRIEVE SCREEN
     C********************************************************************
     C     CurrLibSfl    BEGSR
     C/EXEC sql
     C+ SELECT count(*) INTO :#rcds FROM rgzlibpf
     C/end-exec
     C     #RCDS         IFEQ      0
     C                   WRITE     NOLIBR
     C                   GOTO      ENDSFL
     C                   ENDIF
     C                   CLEAR                   LIBRRN
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     CURRLIBC
     C                   SETOFF                                       23
     C     *LOVAL        SETLL     RGZLIBPF
     C                   READ      RGZLIBPF
     C                   DOW       not %eof
     C                   ADD       1             LIBRRN
     C                   MOVEL(P)  LIBNAM        CurrLib
     C                   WRITE     CurrLibS
     C                   SETON                                        22
     C                   READ      RGZLIBPF
     C                   ENDDO
     C     LIBRRN        IFGT      1
     C                   Z-ADD     1             LIBRRN
     C                   ENDIF
     C     ENDSFL        ENDSR
     C********************************************************************
     C* READ CHANGE
     C********************************************************************
     C     CurrLibChg    BEGSR

     C                   EXSR      ManualAdd

     C                   IF        LIBRRN <> 0
     C                   READC     CurrLibS
     C                   DOW       not %eof
     C     OPTION        IFEQ      'D'
     C     CurrLib       CHAIN     RGZLIBPF
     C                   IF        %found
     C                   DELETE    RGZLIBPF
     C                   IF        added = 'Y'
     C                   eval      error = 'LIBRARY WAS ADDED TO THE FILE' +
     c                                     ' AND YOU DELETED ENTRIES'
     C                   ELSE
     C                   eval      error =
     C                              'LIBRARY OR LIBRARIES WERE DELETED'
     C                   ENDIF
     C                   CLEAR                   OPTION
     C                   ENDIF
     C                   ENDIF
     C                   READC     CurrLibS                               90
     C                   ENDDO
     C                   ENDIF

     C                   ENDSR
     C********************************************************************
     C* ADD NEW ENTRY
     C********************************************************************
     C     ManualAdd     BEGSR

     C                   IF        InLib <> *BLANKS
     C     InLib         CHAIN     RGZLIBPF
     C                   IF        %found
     c                   eval      error = 'LIBRARY ALREADY IN FILE'
     c                   goto      EndAdd
     C                   ENDIF

     c                   eval      CMD = 'CHKOBJ OBJ(' + InLib + ')' +
     c                                     ' OBJTYPE(*LIB)'
     c                   callp(e)  qcmdexc(cmd:cmdlen)
     C                   IF        not %error
     C                   eval      libnam = InLib
     C                   WRITE     RGZLIBF
     C                   CLEAR                   InLib
     C                   eval      added = 'Y'
     C                   eval      error = 'LIBRARY ADDED'
     C                   ELSE
     C                   eval      Added = 'N'
     C                   eval      error = 'LIBRARY DOES NOT EXIST!'
     C                   ENDIF
     C                   ENDIF

     C     ENDADD        ENDSR
     C********************************************************************
     C* Get a list of libs for add
     C********************************************************************
     C     FilLibSfl     BEGSR
     C/EXEC sql
     C+ DELETE FROM LIBLST
     C/end-exec
     C/EXEC sql
     C+ DECLARE LIBCURSOR CURSOR FOR SELECT ODOBNM FROM liblst WHERE
     C+ substr(ODOBNM,1,2) <> '$$' and substr(ODOBNM,1,4) <> 'ACMS' and
     C+ substr(ODOBNM,1,1) <> '#' and substr(ODOBNM,1,1) <> 'Q'
     C/end-exec

     c                   eval      cmd =
     c                             'DSPOBJD OBJ(*ALL/*ALL) OBJTYPE(*LIB)' +
     c                             ' OUTPUT(*OUTFILE) OUTFILE(QTEMP/LIBLST)'
     c                   callp(e)  qcmdexc(cmd:cmdlen)

     C                   CLEAR                   ADDRRN
     C                   CLEAR                   SELECT
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     ADDLIBC
     C                   SETOFF                                       23

     C/EXEC sql
     C+ Open LibCursor
     C/end-exec
     C/EXEC sql
     C+ Fetch LibCursor into :LibName
     C/end-exec
     C                   DOW       SQLCOD = 0
     c     LibName       chain     Rgzlibpf
     c                   if        not %found
     C                   ADD       1             ADDRRN
     C                   WRITE     ADDLIBS
     C                   SETON                                        22
     c                   endif
     C/EXEC sql
     C+ Fetch LibCursor into :LibName
     C/end-exec
     C                   ENDDO
     C/EXEC sql
     C+ close LibCursor
     C/end-exec
     c                   exsr      DspLibSfl

     C                   ENDSR
     C********************************************************************
     C* Display lib subfile
     C********************************************************************
     C     DspLibSfl     BEGSR

     C                   DOW       *in06 = *off
     c                   eval      AddRRN = 1
     C                   WRITE     AddLibR
     C                   SETON                                        21
     C                   EXFMT     AddLibC
     C                   SETOFF                                       2122
     C                   READ      AddLibR                                91
     C                   CLEAR                   ERROR

     C     *IN06         CASEQ     *ON           ChgLibSfl
     C                   ENDCS
     c                   if        *in12 = *on
     c                   goto      EndDspLib
     c                   endif
     C                   ENDDO

     C     EndDspLib     ENDSR
     C********************************************************************
     C* Add selections from libraries screen
     C********************************************************************
     C     ChgLibSfl     BEGSR

     C                   READC     AddLibS
     C                   DOW       not %eof
     C                   IF        Select = 'X'
     C     LibName       CHAIN     RGZLIBPF
     C                   IF        not %found
     C                   eval      LibNam = LibName
     c                   write     RGZLIBF
     C                   eval      error = 'LIBRARY OR LIBRARIES SELECTED' +
     c                                     ' WERE ADDED'
     C                   CLEAR                   Select
     C                   ENDIF
     C                   ENDIF

     C                   READC     AddLibS
     C                   ENDDO

     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
