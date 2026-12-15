     F********************************************************************
     F*  Program:      STRFILR                                           |
     F*  Application:  NEW STORE FILE MAINTENANCE                        |
     F*  Written By:   JEFF FLAKER                                       |
     F********************************************************************
     FTBLSTR    IF   E           K DISK
     FINPIPL    IF   E           K DISK
     FDIRLSTPF  IF   E             DISK
     FSTRFILFM  CF   E             WORKSTN
     F                                     SFILE(STRFIL1S:RRN1)
     F                                     SFILE(STRFIL2S:RRN2)
     F                                     SFILE(STRFIL3S:RRN3)
     F                                     SFILE(STRFIL4S:RRN4)
     FNTCMD     O    F  256        DISK    USROPN
     D********************************************************************
     D ARA             S             62    DIM(2) CTDATA PERRCD(1)
     D CMD             S              1    DIM(80)

     d dir             s             10
     d Fileintadr      s             40
     D********************************************************************
     D                SDS
     D*                     USER PROFILE
     D   JOB                 244    253
     D   USER                254    263
     C********************************************************************
     c     *entry        PLIST
     c                   parm                    filsys            2
     C********************************************************************
     C/EXEC SQL
     C+ DECLARE GETEMAIL CURSOR FOR SELECT INTADR FROM errusrpf WHERE
     C+ USERID = user and INTADR like '%@*REDACTED*%'
     C/END-EXEC
      *                                                                        |
     C/EXEC SQL
     C+ OPEN GetEmail
     C/END-EXEC
      *                                                                        |
     C/EXEC SQL
     C+ FETCH NEXT FROM GETEMAIL INTO :fileintadr
     C/END-EXEC
      *                                                                        |
     C     SQLCOD        IfEq      0
     C                   Eval      sintadr = fileintadr
     C                   EndIf                                                  End SQLCOD = 0
      *                                                                        |
     C/EXEC SQL
     C+ CLOSE GetEmail
     C/END-EXEC
     C********************************************************************
     c                   eval      sdocd = job

     c                   if        filsys = 'NT'
     c                   eval      dir = 'STRMAINT'
     C                   ENDIF

     c                   if        filsys = 'GR'
     c                   eval      dir = 'GRMAINT'
     C                   ENDIF
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   EXSR      FILSFL
     C*
     C     *INLR         DOWEQ     *OFF
     C*
     C                   WRITE     STRFIL1K
     C                   SETON                                        2122
     C                   EXFMT     STRFIL1C
     C                   SETOFF                                       2122
     C                   READ      STRFIL1K                               90
     c                   eval      ErrMsg = ' '
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C                   ENDCS
     C*
     c                   exsr      vfm01
     C*
     c                   if        errMsg = *blanks
     C                   EXSR      CHG1
     c                   endif
     C*
     C                   ENDDO
     C********************************************************************
     C* FILSFL1 - RETRIEVE SCREEN
     C********************************************************************
     C     FILSFL        BEGSR
     C                   CLEAR                   RRN1
     C                   CLEAR                   FILEN
     C*
     C                   CLEAR                   RRN1
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     STRFIL1C
     C                   SETOFF                                       23
     C*
     C     11            SETLL     DIRLSTPF
     C                   READ      DIRLSTPF                               95
     C     *IN95         DOWEQ     *OFF
     C*
     c                   if        type = 'DIR '
     C                   MOVEL     NAME          FILEN
     C                   ADD       1             RRN1
     C                   WRITE     STRFIL1S
     C                   ENDIF
     C*
     C                   READ      DIRLSTPF                               95
     C                   ENDDO
     C*
     C     RRN1          IFGT      1
     C                   Z-ADD     1             RRN1
     C                   ENDIF
     C*----------
     C                   CLOSE     DIRLSTPF
     C*
     C                   MOVEA(P)  ARA(2)        CMD80            80
     C*
     C                   CALL      'QCMDEXC'
     C                   PARM                    CMD80
     C                   PARM      80            LEN              15 5
     C*
     C                   ENDSR
     C********************************************************************
     C* Validate Directory selection srceen
     C********************************************************************
     C     vfm01         BEGSR

     c                   if        sintadr = ' '
     c                   eval      ErrMsg = 'Invalid E-mail Address'
     c                   goto      endvfm01
     c                   endif

     c                   if        sdocd   = ' '
     c                   eval      ErrMsg = 'Enter distribution description'
     c                   endif

     C     endvfm01      ENDSR
     C********************************************************************
     C* READ CHANGE  ON SUBFILE1
     C********************************************************************
     C     CHG1          BEGSR
     C                   Z-ADD     1             RRN1
     C*
     C                   READC     STRFIL1S                               90
     C     *IN90         DOWEQ     *OFF
     C                   SETOFF                                       32
     C*
     C     SEL1          IFEQ      'X'
     C                   CLEAR                   SEL1
     C                   UPDATE    STRFIL1S
     C                   EXSR      FILSL2
     C                   ENDIF
     C*
     C                   READC     STRFIL1S                               90
     C                   ENDDO
     C*
     C                   ENDSR
     C********************************************************************
     C* FILL SUBFILE2
     C********************************************************************
     C     FILSL2        BEGSR
     C                   CLOSE     DIRLSTPF
     C                   CLEAR                   RRN2
     C                   CLEAR                   MEMBER
     C                   CLEAR                   PCPATH
     C                   CLEAR                   FRMPTH
     C*
     c                   eval      cmd80 = %trim(ara(1)) +
     c                              %trim(filen) + ')'
     C*
     C                   CALL      'QCMDEXC'
     C                   PARM                    CMD80
     C                   PARM      80            LEN              15 5
     C*
     C                   OPEN      DIRLSTPF
     C*
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     STRFIL2C
     C                   SETOFF                                       23
     C*
     C     11            SETLL     DIRLSTPF
     C                   READ      DIRLSTPF                               95
     C     *IN95         DOWEQ     *OFF
     C                   IF        type = 'STMF'
     C                   MOVEL     NAME          MEMBER
     C                   CLEAR                   PCPATH
     C                   CLEAR                   FRMPTH

     c                   eval      frmpth = '/' + %trim(dir) + '/' +
     c                             %trim(filen) + '/' + %trim(member)
     C*
     C     FILEN         IFNE      'ROOT'
     c                   eval      pcpath = '/' + %trim(filen) + '/' +
     c                             %trim(member)
     C                   ELSE
     c                   eval      pcpath = '/' + %trim(member)
     C                   ENDIF
     C*
     C                   IF        filsys = 'GR' and
     c                             filen  = 'MARCRECV'
     c                   eval      pcpath = '/MARCOLE/' + %TRIM(FILEN) +
     C                             '/' + %TRIM(MEMBER)
     C                   ENDIF
     C*
     C                   IF        filsys = 'NT' and
     c                             filen  = 'POS'
     c                   eval      pcpath = '/NETDRIVE/' + %TRIM(FILEN) +
     C                             '/' + %TRIM(MEMBER)
     C                   ENDIF

     C                   ADD       1             RRN2
     C                   WRITE     STRFIL2S
     C*
     C                   ENDIF
     C                   READ      DIRLSTPF                               95
     C                   ENDDO
     C*
     C     RRN2          IFEQ      0
     C                   ADD       1             RRN2
     C                   MOVE      'NO FILE!'    PCPATH
     C                   WRITE     STRFIL2S
     C                   ENDIF
     C*
     C                   CLOSE     DIRLSTPF
     C     RRN2          IFGT      1
     C                   Z-ADD     1             RRN2
     C                   ENDIF
     C*----------
     C                   CLOSE     DIRLSTPF
     C*
     C                   MOVEA(P)  ARA(2)        CMD80
     C*
     C                   CALL      'QCMDEXC'
     C                   PARM                    CMD80
     C                   PARM      80            LEN              15 5
     C*----------
     C                   EXSR      DSPSL2
     C     ENDADD        ENDSR
     C********************************************************************
     C* DISPLAY SUBFILE2
     C********************************************************************
     C     DSPSL2        BEGSR
     C*
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     STRFIL2K
     C                   SETON                                        2122
     C                   EXFMT     STRFIL2C
     C                   SETOFF                                       2122
     C*
     C     *IN06         CASEQ     *ON           CHG2
     C                   ENDCS
     C*
     C     *IN12         CABEQ     *ON           ENDSL2
     C*
     C                   ENDDO
     C*
     C     ENDSL2        ENDSR
     C********************************************************************
     C* READ CHANGE  ON SUBFILE2
     C********************************************************************
     C     CHG2          BEGSR
     C                   Z-ADD     1             FLAG              1 0
     C                   CALL      'STRFILCL2'
     C                   PARM      0             STR50
     C                   PARM      *BLANK        FTPMBR           10
     C                   PARM      'A'           ACTION            1
     C                   PARM                    SDOCD
     C                   PARM                    SINTADR

     C                   OPEN      NTCMD
     C*
     C                   Z-ADD     1             RRN2
     C                   MOVE      *BLANK        VALCHK            1
     C*
     C                   READC     STRFIL2S                               90
     C     *IN90         DOWEQ     *OFF
     C                   SETOFF                                       32
     C*
     C     SEL2          IFEQ      'X'
     C                   MOVE      'Y'           VALCHK
     C                   EXSR      CRTPUT
     C                   ENDIF
     C*
     C                   READC     STRFIL2S                               90
     C                   ENDDO
     C*
     C     VALCHK        IFEQ      'Y'
     C                   EXSR      CRTQUT
     C*
     C                   CLOSE     NTCMD
     C*
     C                   EXSR      FILSL3
     C                   ENDIF
     C*
     C                   ENDSR
     C********************************************************************
     C* FILL SUBFILE3
     C********************************************************************
     C     FILSL3        BEGSR
     C*
     C                   CLEAR                   RRN3
     C                   CLEAR                   LOCNAM
     C*
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     STRFIL3C
     C                   SETOFF                                       2341
     C*
     C     *LOVAL        SETLL     INPIPL
     C                   READ      INPIPL                                 79
     C     *IN79         DOWEQ     *OFF
     C*
     C     INJOBM        IFNE      'NEW'
     C     INIPIN        ANDNE     'N'
     C                   Z-ADD     INSTOR        STR4              4 0
     C*
     C     STR4          CHAIN     TBLSTR                             80
     C     *IN80         IFEQ      *OFF
     C                   CLEAR                   LOCNAM
     C                   Z-ADD     STR4          STR50
     C                   MOVEL     STRNAM        LOCNAM
     C*
     c                   if        inproc = 'C'
     c                   eval      posrel = 'CRS'
     c                   endif
     c                   if        inproc = 'N'
     c                   eval      posrel = 'NCR'
     c                   seton                                        41
     c                   endif
     c
     C                   ADD       1             RRN3
     C                   WRITE     STRFIL3S
     c                   setoff                                       41
     C                   ENDIF
     C*
     C                   ENDIF
     C*
     C                   READ      INPIPL                                 79
     C                   ENDDO
     C                   EXSR      DSPSL3
     C                   ENDSR
     C********************************************************************
     C* DISPLAY SUBFILE3
     C********************************************************************
     C     DSPSL3        BEGSR
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     STRFIL3K
     C                   SETON                                        2122
     C                   EXFMT     STRFIL3C
     C                   SETOFF                                       2122
     C*
     C     *IN05         CASEQ     *ON           SELECT
     C     *IN06         CASEQ     *ON           CHG3
     C                   ENDCS
     C*
     C     *IN12         IFEQ      *ON
     C                   CALL      'STRFILCL2'
     C                   PARM                    #STR50
     C                   PARM                    FTPMBR
     C                   PARM      'R'           ACTION
     C                   PARM                    SDOCD
     C                   PARM                    SINTADR
     C                   LEAVE
     C                   ENDIF
     C*
     C                   ENDDO
     C*
     C     ENDSL3        ENDSR
     C********************************************************************
     C* READ CHANGE  ON SUBFILE3
     C********************************************************************
     C     CHG3          BEGSR
     C                   Z-ADD     0             RRN3
     C                   CLEAR                   RRN4
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     STRFIL4C
     C                   SETOFF                                       23
     C*
     C                   READC     STRFIL3S                               90
     C                   CLEAR                   ACTION
     C                   MOVEL     'S'           ACTION
     C     *IN90         DOWEQ     *OFF
     C*
     C     SEL3          IFEQ      'X'
     C                   EXSR      SBMFTP
     C                   EXSR      FILSL4
     C                   ENDIF
     C*
     C                   READC     STRFIL3S                               90
     C                   ENDDO
     C*
     C     *IN90         IFEQ      *ON
     C                   CLEAR                   ACTION
     C                   MOVE      'R'           ACTION
     C                   EXSR      SBMFTP
     C                   ENDIF
     C*
     C     RRN4          IFGT      0
     C                   EXSR      DSPSL4
     C                   ENDIF
     C                   ENDSR
     C********************************************************************
     C* FILL SUBFILE4
     C********************************************************************
     C     FILSL4        BEGSR
     C*
     c                   if        inproc = 'C'
     c                   eval      posrel = 'CRS'
     c                   endif
     c                   if        inproc = 'N'
     c                   eval      posrel = 'NCR'
     c                   seton                                        41
     c                   endif

     C                   ADD       1             RRN4
     C                   WRITE     STRFIL4S
     c                   setoff                                       41
     C*
     C                   ENDSR
     C********************************************************************
     C* DISPLAY SUBFILE4
     C********************************************************************
     C     DSPSL4        BEGSR
     C*
     C     *INLR         DOWEQ     *OFF
     C                   WRITE     STRFIL4K
     C                   SETON                                        2122
     C                   EXFMT     STRFIL4C
     C                   SETOFF                                       2122
     C*
     C     *IN03         CASEQ     *ON           ENDIT
     C                   ENDCS
     C*
     C     *IN12         IFEQ      *ON
     C                   SETOFF                                       12
     C                   LEAVE
     C                   ENDIF
     C*
     C                   ENDDO
     C*
     C     ENDSL4        ENDSR
     C********************************************************************
     C* CREATE THE "PUT" STRING
     C********************************************************************
     C     CRTPUT        BEGSR
     C*
     C                   EXSR      CRTPWD
     C*
     C                   CLEAR                   CMDTXT
     C*
     C     'put'         CAT       FRMPTH:1      CMDTXT          128
     C                   CAT       PCPATH:1      CMDTXT          128
     C*
     C                   EXCEPT    WRTCMD
     C*
     C                   ENDSR
     C********************************************************************
     C* CREATE FTP PASSWORD (FIRST LINE OF FTPCMD)
     C*    AND PROPER NAMEFMT
     C********************************************************************
     C     CRTPWD        BEGSR
     C                   CLEAR                   CMDTXT
     C*
     C     FLAG          IFLE      1
     C     'REDACT'      CAT       'REDACT':1    CMDTXT          128
     C                   EXCEPT    WRTCMD
     C                   CLEAR                   CMDTXT
     C     'NAMEFMT'     CAT       '1':1         CMDTXT          128
     C                   EXCEPT    WRTCMD
     C                   CLEAR                   CMDTXT
     C                   MOVEL     'BINARY'      CMDTXT          128
     C                   EXCEPT    WRTCMD
     C                   ADD       1             FLAG
     C                   ENDIF
     C*
     C                   ENDSR
     C********************************************************************
     C* CREATE FTP QUIT     (LAST LINE OF FTPCMD)
     C********************************************************************
     C     CRTQUT        BEGSR
     C                   CLEAR                   CMDTXT
     C*
     C                   MOVEL     'QUIT'        CMDTXT          128
     C                   EXCEPT    WRTCMD
     C*
     C                   ENDSR
     C********************************************************************
     C* SUBMIT FTP JOB
     C********************************************************************
     C     SBMFTP        BEGSR
     C                   Z-ADD     STR50         #STR50            5 0
     C*
     C                   CALL      'STRFILCL2'
     C                   PARM                    #STR50
     C                   PARM                    FTPMBR
     C                   PARM                    ACTION
     C                   PARM                    SDOCD
     C                   PARM                    SINTADR
     C*
     C                   ENDSR
     C****************************************************************
     C*  SELECT - SELECT/UN-SELECT ALL STORES
     C****************************************************************
     C     SELECT        BEGSR
     C*
     C     $SELAL        IFEQ      'X'
     C                   CLEAR                   $SELAL
     C                   ELSE
     C                   MOVE      'X'           $SELAL            1
     C                   ENDIF
     C*
     C                   Z-ADD     1             RRN3
     C     RRN3          CHAIN     STRFIL3S                           91
     C     *IN91         DOWEQ     *OFF
     C*
     C                   MOVE      $SELAL        SEL3
     C                   UPDATE    STRFIL3S
     C*
     C                   ADD       1             RRN3
     C     RRN3          CHAIN     STRFIL3S                           91
     C                   ENDDO
     C*
     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
     C********************************************************************
     ONTCMD     E            WRTCMD
     O                       CMDTXT             128
**
OVRDBF FILE(DIRLSTPF) TOFILE(QTEMP/DIRLSTPF) mbr(
DLTOVR FILE(*ALL) LVL(*JOB)
