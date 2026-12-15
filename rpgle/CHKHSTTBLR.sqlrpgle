      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..: CHKHSTTBLR                                 |*
      *   DATE CREATED..: 07/12/2004                                 |*
      *   WRITTEN BY....: Jeff Flaker                                |*
      *   DESCRIPTION...: Check host table entries against STRIPPF
      *                                                               *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *****************************************************************
     F*
      *****************************************************************
     d Quote           c                   const(x'7d')

     d Type            s              3    inz('SVR')
     D SqlCode#        s              4  0
     d StoreNumber     s              5  0
     d StoreNumber@    s              5
     d StoreName       s              8
     d HostTblIP       s             15
     D FileIP          s             15

      /COPY lntsrc/lntsrcile,QCMDEXCPR
     C*****************************************************************
     C*    First Time Routine
     C*****************************************************************
     C/EXEC SQL
     C+ DECLARE READIPFILE CURSOR FOR SELECT INPIPL.INSTOR FROM inpipl
     C+ INNER JOIN strippf ON inpipl.instor=strippf.ipstr
     C+ where STRIPPF.IPTYPE = 'SVR'
     C/END-EXEC

     C/EXEC SQL
     C+ DECLARE READHOSTFILE CURSOR FOR
     C+  SELECT INTERNET FROM  QATOCHOST WHERE HOSTNME1 = :StoreName
     C/END-EXEC
     C*****************************************************************
     C*    Main Line
     C*****************************************************************
     C/EXEC SQL
     C+ OPEN READIPFILE
     C/END-EXEC
     C/EXEC SQL
     C+ FETCH FROM READIPFILE into :StoreNumber
     C/END-EXEC
     c                   dow       sqlcod = 0
     c                   eval      sqlcode# = sqlcod
     c                   move      StoreNumber   StoreNumber@
     c                   eval      StoreName = 'LNT' + StoreNumber@
     c                   exsr      ChkHstTblEnt
     c                   eval      sqlcod = sqlcode#
     C/EXEC SQL
     C+ FETCH FROM READIPFILE INTO :StoreNumber
     C/END-EXEC
     c                   enddo

     c                   exsr      EndIt
     C*****************************************************************
     C*    Check Host Table Entry
     C*****************************************************************
     c     ChkHstTblEnt  begsr

     c                   call      'GETIPR'
     c                   parm                    StoreNumber@
     c                   parm                    Type
     c                   parm      ' '           FileIP
     C/EXEC SQL
     C+ OPEN READHOSTFILE
     C/END-EXEC
     C/EXEC SQL
     C+ FETCH FROM READHOSTFILE INTO :HostTblIP
     C/END-EXEC
     c                   if        SQLCOD = 0  and HostTblIP <> FileIP
     c                   exsr      RmvHstTblEnt
     c                   exsr      AddHstTblEnt
     c                   endif

     c                   if        SQLCOD <> 0
     c                   exsr      AddHstTblEnt
     c                   endif
     C/EXEC SQL
     C+ CLOSE READHOSTFILE
     C/END-EXEC
     C                   endsr
     C*****************************************************************
     C*    Add Host Table Entry
     C*****************************************************************
     c     AddHstTblEnt  begsr

     c     RetryAdd      tag
     c                   eval      cmd = 'ADDTCPHTE INTNETADR('+ Quote +
     c                             FileIP + Quote + ')' +
     c                             ' HOSTNAME((' +
     c                             'LNT' + StoreNumber@ + '))'
     c                   callp(e)  qcmdexc(Cmd:CmdLen)
     c                   if        %error
     c                   exsr      RmvDupHst
     c                   goto      RetryAdd
     c                   endif

     C                   endsr
     C*****************************************************************
     C*    Remove Host Table Entry
     C*****************************************************************
     c     RmvHstTblEnt  begsr

     c                   eval      cmd = 'RMVTCPHTE INTNETADR('+
     c                             Quote + HostTblIP + Quote + ')'
     c                   callp     qcmdexc(Cmd:CmdLen)

     C                   endsr
     C*****************************************************************
     C*    Remove Host Table Entry
     C*****************************************************************
     c     RmvDupHst     begsr

     c                   eval      cmd = 'RMVTCPHTE INTNETADR('+
     c                             Quote + FileIP + Quote + ')'
     c                   callp     qcmdexc(Cmd:CmdLen)

     C                   endsr
     C*****************************************************************
     C*    End Routine
     C*****************************************************************
     c     EndIt         begsr
     C                   eval      *inlr=*on
     C                   return
     C                   endsr
