      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  PCDIRPROCR                                |*
      *   DATE CREATED..:  2004/03/16                                |*
      *   WRITTEN BY....:  Jeff Flaker                               |*
      *   DESCRIPTION...: process raw directory listings from NT or XP
      *****************************************************************
     FPOSDIRPF  O    E           K DISK
     FPOSPATHSPFO    E           K DISK
      *****************************************************************
     d Failure         s              1
     d DateTemp        s             10
     d Temp            s             22
     d Str#            s              5  0
     d Str@            s              5
     d System          s             10
     d CurrentDir      s            117
     d TimeNow         s               t
     d DateNow         s               d   datfmt(*iso)

     d UCase           c                   'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
     d LCase           c                   'abcdefghijklmnopqrstuvwxyz'

     d                 ds
     dNTDirLayout              1    133
     d  NTDirectoryOf          2     13
     d  NTNextDir             15    133
     d  NTObjMonth             1      2
     d  NTObjDay               4      5
     d  NTObjYear              7      8
     d  NTObjHour             11     12
     d  NTObjMinute           14     15
     d  NTAmPm                16     16
     d  NTDirFlag             25     29
     d  NTObjSize             30     38  0
     d  NTObjName             40    133

     d                 ds
     dXPDirLayout              1    133
     d  XPDirectoryOf          2     13
     d  XPNextDir             15    133
     d  XPObjMonth             1      2
     d  XPObjDay               4      5
     d  XPObjYear              7     10
     d  XPObjHour             13     14
     d  XPObjMinute           16     17
     d  XPAmPm                19     19
     d  XPDirFlag             25     29
     d  XPObjSize             30     38  0
     d  XPObjName             40    133
     C*****************************************************************     ****
     C* First time
     C*****************************************************************     ****
     c                   time                    DateNow
     c                   time                    TimeNow


     C     *entry        PLIST
     C                   PARM                    Str@
     C                   PARM                    Failure

     c                   move      Str@          Str#
     C*****************************************************************     ****
     C*  Main Line
     C*****************************************************************     ****

     c/exec sql
     C+ DECLARE READDIR CURSOR FOR SELECT UPLDPC FROM UPLDPC WHERE UPLDPC
     C+ <> ' ' and upldpc not like '%File(s)%' and substr(upldpc,25,5) <>
     C+ '<DIR>' and upldpc not like'%Total Files Listed:%' and upldpc not
     C+ like '%Dir(s)%' and upldpc not like '%bytes free%'and upldpc not
     C+ like '%Volume %' and upldpc <> x'3f'
     c/end-exec

     C/exec sql
     C+ Open ReadDir
     c/end-exec

     C/exec sql
     C+ fetch ReadDir into :System
     c/end-exec
     C/exec sql
     C+ fetch ReadDir into :Temp
     c/end-exec
     C/exec sql
     C+ DELETE FROM POSDIRPF WHERE POSSTR = :Str# and POSSYS = :System
     c/end-exec
     C/exec sql
     C+ DELETE FROM POSPATHSPF WHERE POSSTR = :Str# and POSSYS = :System
     c/end-exec
     c                   if        %subst(temp:9:2) = 'NT'
     c                   exsr      ReadNTDir
     c                   endif
     c                   if        %subst(temp:19:2) = 'XP'
     c                   exsr      ReadXPdir
     c                   endif

     c                   exsr      EndIt
     C*****************************************************************     ****
     C*  Process NT Directories
     C*****************************************************************     ****
     C     ReadNTDir     begsr

     C/exec sql
     C+ fetch ReadDir into :NTDirLayout
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   if        NTDirectoryOf = 'Directory of'
     c                   eval      CurrentDir = NTNextDir
     c                   exsr      WritePOSPATH

     c                   else
     c                   if        NTAmPm = 'p' and
     c                             %int(NTObjHour) < 12
     c                   eval      NTObjHour = %char(%int(NTObjHour) + 12)
     c                   endif

     c                   exsr      WritePOSDIR
     c                   endif
     C/exec sql
     C+ fetch ReadDir into :NTDirLayout
     c/end-exec
     c                   enddo

     C                   endsr
     C*****************************************************************     ****
     C*  Process XP Directories
     C*****************************************************************     ****
     C     ReadXPDir     begsr

     C/exec sql
     C+ fetch ReadDir into :XPDirLayout
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   if        XPDirectoryOf = 'Directory of'
     c                   eval      CurrentDir = XPNextDir
     c                   exsr      WritePOSPATH
     c                   else
     c                   if        XPAmPm = 'P' and
     c                             %int(XPObjHour) < 12
     c                   eval      XPObjHour =
     c                              %char(%int(XPObjHour) + 12)
     c                   exsr      WritePOSDIR
     c                   endif
     c                   endif
     C/exec sql
     C+ fetch ReadDir into :XPDirLayout
     c/end-exec
     c                   enddo

     C                   endsr
     C*****************************************************************     ****
     C*  Write File Detail
     C*****************************************************************     ****
     C     WritePOSDIR   begsr

     c                   move      DateNow       POSLUD
     c                   move      TimeNow       POSLUT
     c                   eval      posstr = Str#
     c                   eval      POSSYS = System

     c                   if        %subst(temp:9:2) = 'NT'
     c                   eval      DateTemp = NTObjMonth+NTObjDay+NTObjYear
     c                   eval      POSOBD =%char(%date(DateTemp:*MDY0))
     c                   eval      POSOBT = NTObjHour + ':' + NtObjMinute
     c                   eval      POSOBS = NTObjSize
     c                   eval      POSOBN = %xlate(Lcase:Ucase:NTObjName)
     c                   endif

     c                   if        %subst(temp:19:2) = 'XP'
     c                   eval      POSOBD =
     c                              XPObjMonth+'-'+XPObjDay+'-'+XPObjYear
     c                   eval      POSOBT = XPObjHour + ':' + XPObjMinute
     c                   eval      POSOBS = XPObjSize
     c                   eval      POSOBN = %xlate(Lcase:Ucase:XPObjName)
     c                   endif

     c                   write     RPOSDIR

     C                   endsr
     C*****************************************************************     ****
     C*  Write File Detail
     C*****************************************************************     ****
     C     WritePOSPATH  begsr

     c                   move      DateNow       POSLUD
     c                   move      TimeNow       POSLUT
     c                   eval      posstr = Str#
     c                   eval      POSSYS = System
     c                   eval      POSPTH = %xlate(Lcase:Ucase:CurrentDir)
     c                   write     RPOSPATH

     C                   endsr
     C*****************************************************************     ****
     C*  END
     C*****************************************************************     ****
     C     EndIt         begsr
     C                   eval      *inlr = *on
     C                   return
     C                   endsr
     C*****************************************************************     ****
     C*  Error
     C*****************************************************************     ****
     C     *pssr         begsr
     c                   eval      dstd = 'Dir Error @' + str@
     c                   eval      docd = 'Dir Error @' + str@

     c                   if        %subst(temp:9:2) = 'NT'
     c                   eval      lmsg = NTDirLayout
     c                   else
     c                   eval      lmsg = XPDirLayout
     c                   endif

     C                   CALL      'DSTMSGR'
     C                   PARM      'PCDIRERROR'  PGMERR           10
     C                   PARM                    DSTD             40
     C                   PARM                    LMSG            500
     C                   PARM                    docd             44

     C                   eval      *inlr = *on
     C                   return
     C                   endsr
