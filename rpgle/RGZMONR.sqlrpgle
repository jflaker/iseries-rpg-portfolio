     F* -------------------------------------------------------- */            |
     F*        DATE WRITTEN        :  |05|11|2001|               */            |
     F*        WRITTEN BY          :  JEFF FLAKER                */            |
     F*        PROGRAM FUNCTION    :  REORGANIZE A FILE          */            |
     F*                                                          */            |
     F*        INTERFACE SECTION:                                */            |
     F*    RGZMONR     - MAIN PROGRAM                            */            |
     F*    RGZLIBPF    - MONITORED LIBRARIES                     */            |
     F*    RGZMONPF    - FILES WHICH MAY QUALIFY FOR REORG       */
     F*    RGZWRKPF    - WORK FILE ONLY                          */
     F*************************************************************    ***     |
     FRGZMONPF  UF A E           K DISK    USROPN
     F                                     INFDS(INFO)
     FRGZLIBPF  IF   E           K DISK
     F********************************************************************     |
     d/COPY lntsrc/lntsrcile,QCMDEXCPR
     D********************************************************************     |
     D INFO            DS
     D  FILNM                 83     92
     D  LIBNM                 93    102
     D  RECDL                125    126B 0
     D  MBRNM                129    138
     D  #RCDS                156    159B 0
     C********************************************************************     |
     C     MONKEY        KLIST
     C                   KFLD                    LIBNAM
     C                   KFLD                    FILNAM
     C********************************************************************     |
     C* FIRST TIME ROUTINE (CLR RGZMONPF)                                      |
     C********************************************************************     |
     c                   eval      cmd = 'CLRPFM FILE(RGZMONPF)'
     c                   callp(e)  qcmdexc(cmd:cmdlen)
     C********************************************************************     |
     C* MAIN PROGRAM                                                           |
     C********************************************************************     |
     C                   READ      RGZLIBPF                               80
     C*
     C                   DOW       not %eof
     C                   EXSR      DSPFD
     C                   READ      RGZLIBPF                               80
     C                   ENDDO
     C*
     C                   EXSR      FILPF
     C                   EXSR      ENDIT
     C********************************************************************     |
     C*   BUILD CMD FOR DSPFD                                          ***     |
     C********************************************************************     |
     C     DSPFD         BEGSR
     C*--------------------
     C* *MBRLIST
     c                   eval      cmd = 'DSPFD FILE(' + %trim(libnam) +
     c                             '/*ALL ) TYPE(*MBR)' +
     c                             ' OUTPUT(*OUTFILE)' +
     c                             ' OUTFILE(QTEMP/DSPFDFILE)'

     C     *IN99         IFEQ      *OFF
     c                   eval      cmd = %trim(cmd) +
     c                             ' OUTMBR(*FIRST *REPLACE)'
     C                   ELSE
     c                   eval      cmd = %trim(cmd) +
     c                             ' OUTMBR(*FIRST *ADD)'
     C                   ENDIF
     C*
     c                   callp(e)  qcmdexc(cmd:cmdlen)
     c                   if        %error
     c                   goto      EndDspFd
     c                   endif
     C*--------------------
     C* *ATR FILEATR(*PHY)
     c                   eval      cmd = 'DSPFD FILE(' + %trim(LIBNAM) +
     c                             '/*ALL ) TYPE(*ATR) FILEATR(*PF)' +
     c                             ' OUTPUT(*OUTFILE)' +
     c                             ' OUTFILE(QTEMP/DSPFDPHY)'
     C*
     C     *IN99         IFEQ      *OFF
     c                   eval      cmd = %trim(cmd) +
     c                             ' OUTMBR(*FIRST *REPLACE)'
     C                   ELSE
     c                   eval      cmd = %trim(cmd) +
     c                             ' OUTMBR(*FIRST *ADD)'
     C                   ENDIF
     C*
     c                   callp(e)  qcmdexc(cmd:cmdlen)
     C*
     C                   eval      *in99 = *on
     C*
     C     EndDspFd      ENDSR
     C********************************************************************     |
     C* FILL RGZFILE                                                   ***     |
     C********************************************************************     |
     C     FILPF         BEGSR
     C                   MOVE      *BLANK        RUSE              1
     C                   OPEN      RGZMONPF
     C*
     C/EXEC SQL
     C+ DECLARE C1 CURSOR FOR SELECT MBLIB, MBFILE, MBNAME, MBMXRL,
     C+ MBNRCD, MBNDTR FROM DSPFDFILE WHERE MBNDTR > 0
     C/END-EXEC
     C*
     C/EXEC SQL
     C+ OPEN C1
     C/END-EXEC
     C*
     C/EXEC SQL
     C+ FETCH NEXT FROM C1 INTO :LIBNAM, :FILNAM, :MBRNAM, :FILLEN,
     C+ :NUMRCD, :DLTRCD
     C/END-EXEC
     C                   DOW       SQLCOD = 0
     C                   WRITE     RGZFMT
     C/EXEC SQL
     C+ FETCH NEXT FROM C1 INTO :LIBNAM, :FILNAM, :MBRNAM, :FILLEN,
     C+ :NUMRCD, :DLTRCD
     C/END-EXEC
     C                   ENDDO
     C*-----------------------------------
     C/EXEC SQL
     C+ DECLARE C2 CURSOR FOR SELECT PHLIB, PHFILE, PHRUSE FROM DSPFDPHY
     C+ ORDER BY phlib, phfile
     C/END-EXEC
     C*
     C/EXEC SQL
     C+ OPEN C2
     C/END-EXEC
     C*
     C/EXEC SQL
     C+ FETCH NEXT FROM C2 INTO :LIBNAM, :FILNAM, :RUSE
     C/END-EXEC
     C                   DOW       SQLCOD = 0
     C*
     C                   eval      *in99 = *off
     C     MONKEY        SETLL     RGZFMT
     C     MONKEY        READE     RGZFMT
     C                   DOW       not %eof
     C                   IF        RUSE = 'Y'
     C                   eval      submt = 'R'
     C                   ENDIF
     C                   UPDATE    RGZFMT
     C     MONKEY        READE     RGZFMT
     C                   ENDDO
     C*
     C/EXEC SQL
     C+ FETCH NEXT FROM C2 INTO :LIBNAM, :FILNAM, :RUSE
     C/END-EXEC
     C                   ENDDO
     C*-----------------------------------
     C                   CLOSE     RGZMONPF
     C*--------------------
     C                   ENDSR
     C********************************************************************     |
     C* END OF JOB ROUTINE                                                     |
     C********************************************************************     |
     C     ENDIT         BEGSR
     C                   eval      *inlr = *on
     C                   RETURN
     C                   ENDSR
