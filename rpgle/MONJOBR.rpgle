     F********************************************************************
     F*  Program:      PGMUSRR                                           |
     F*  Application:  PGMUSR file Maintenance                           |
     F*  Written By:   Jeff Flaker                                       |
     F*  Date Written: 05/05/2003                                        |
     F********************************************************************
     FmonjobD   CF   E             WORKSTN SFILE(monjob1s:RRN)

     Fmonjobpf  UF A E           K DISK    RENAME(monjobfm:monjob)
     D********************************************************************
     D                SDS
     D*-*-*-*-*-*-*-*-*-*-*>PROGRAM NAME
     D  PgmName                1     10
     D*-*-*-*-*-*-*-*-*-*-*>USER PROFILE
     D  PgmUser              254    263
      *-------------------------------------------------------------------
     D ERRS            S             77    DIM(6) CTDATA PERRCD(1)

     D @JobName        S             10
     D @ValidChg       S              1
     I********************************************************************
     IMONJOB1K
     I                                          InJobOpt                51
     I                                          InRunOpt                52
     I                                          InJobnam                53
     C********************************************************************
     c     *entry        plist
     c                   parm                    system            8
     C********************************************************************
     C                   MOVE      UDATE         SYSDAT            8 0

     C                   CALL      'DATCHG'
     C                   PARM                    SYSDAT
     C                   PARM      'MDY'         INFMT             3
     C                   PARM      'YMD'         OUTFMT            3
     C                   PARM                    SYSYMD            8 0

     c                   call      'CHKAUTHR'
     c                   Parm                    PgmName
     c                   Parm                    PgmUser
     c                   Parm      ' '           AllowYN           1
     c                   Parm      'G'           Type              1
     c                   if        AllowYN = 'N'
     c                   seton                                        60
     c                   endif
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     c     MainLine      tag

     C     *INLR         DOWEQ     *OFF

     c                   exsr      FillSubfile

     C                   IF        rrn = 0
     c                   seton                                        60
     C                   WRITE     nodata
     C                   ENDIF
     C                   WRITE     monjob1k

     C                   SETON                                        21
     C                   EXFMT     monjob1c
     C                   SETOFF                                       212234
     C                   SETOFF                                       313233
     C                   READ      monjob1K                               90
     C                   CLEAR                   ERROR             1
     C                   CLEAR                   ERRMSG

     C     *in03         caseq     *on           endit
     C     *in05         caseq     *on           FillSubfile
     c                   endcs

     c                   exsr      VAddNew
     C     *in06         caseq     *on           chg
     c                   endcs

     C                   ENDDO
     C********************************************************************
     C* Fill Subfile
     C********************************************************************
     C     FillSubfile   BEGSR

     C                   CLEAR                   RRN
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     monjob1c
     C                   SETOFF                                       23

     c                   exsr      ReadFile

     C                   IF        RRN > 1
     C                   eval      RRN = 1
     C                   ENDIF

     c                   endsr
     C********************************************************************
     C* Read By Application (PGMUSRL1)
     C********************************************************************
     C     ReadFile      BEGSR

     C     *LOVAL        SETLL     monjobpf
     C                   READ(n)   monjobpf
     C                   DOW       not %eof

     c                   exsr      FillFields

     C                   READ(n)   monjobpf
     C                   ENDDO

     c                   endsr
     C********************************************************************
     C* Fill Subfile fields
     C********************************************************************
     C     FillFields    BEGSR

     c                   eval      SflRunOpt   = runopt
     C                   eval      SflJobOpt   = option
     C                   eval      SflJobNam   = jobnam
     C                   eval      SflPROFILE  = JOBLOGPRF
     C                   eval      SflSYSTEM   = JOBLOGSYS
     C                   eval      HSflJobNam  = jobnam

     C                   SETON                                        22
     C                   ADD       1             RRN
     C                   WRITE     monjob1s

     C                   ENDSR
     C********************************************************************
     C* READ CHANGE
     C********************************************************************
     C     CHG           BEGSR

     C     RRN           IFNE      0
     C                   Z-ADD     1             RRN
     C                   READC     monjob1s                               90
     C                   DOW       not *in90

     C                   IF        SFLJOBOPT <> 'D'
     c                   exsr      VCHG
     c                   if        @ValidChg = 'Y'
     c                   eval      @JobName = HSflJobNam
     c     @JobName      chain     monjobpf
     c                   eval      RunOpt    = SflRunOpt
     C                   eval      Option    = SflJobOpt
     C                   eval      jobnam    = SflJobNam
     C                   eval      JOBLOGPRF = SflPROFILE
     C                   eval      JOBLOGSYS = SflSYSTEM
     c                   update    monjob
     c                   eval      errmsg = errs(2)
     c                   endif

     C                   else
     c                   eval      @JobName = HSflJobNam
     C     @jobName      setll     monjobpf                               99
     c                   IF        *in99
     C     @JobName      CHAIN     monjobpf
     C                   DELETE    monjobpf
     c                   eval      errmsg = errs(3)
     C                   ENDIF
     C                   ENDIF

     C                   READC     monjob1s                               90

     C                   ENDDO

     C                   ENDIF

     C                   EXSR      ADDNEW

     C                   ENDSR
     C********************************************************************
     C* ADD NEW ENTRY
     C********************************************************************
     C     ADDNEW        BEGSR

     c                   eval      @JobName = InJobNam

     c                   if        not *in53
     c     @jobName      chain     monjobpf                           85
     c                   if        Not %found
     c                   eval      Option = InJobOpt
     c                   eval      RunOpt = InRunOpt
     C                   eval      JobNam = InJobNam
     c                   write     monjob
     c                   eval      errmsg = errs(1)

     c                   clear                   InRunOpt
     c                   clear                   InJobOpt
     c                   clear                   InJobNam
     c                   endif

     c                   endif

     C                   ENDSR
     C********************************************************************
     C* VALIDATE ADD SCREEN
     C********************************************************************
     C     VAddNew       BEGSR
     C                   SETOFF                                       404142
     C                   SETOFF                                       434445

      *----Check incomplete Entries-----
     c                   if        *in53
     c                   goto      EndVAdd
     c                   endif

     c     InJobNam      chain(n)  monjobpf
     c                   if        %found
     c                   eval      errmsg = errs(4)
     c                   setoff                                       06
     c                   endif

     C     EndVAdd       ENDSR
     C********************************************************************
     C* VALIDATE CHanged Records
     C********************************************************************
     C     VCHG          BEGSR

     c                   eval      @ValidChg = 'Y'

     c                   if        SflJobNam <> HSflJobNam
     c     SflJobNam     chain(n)  monjobpf
     c                   if        %found
     c                   eval      @ValidChg = 'N'
     c                   eval      errmsg = errs(6)
     c                   endif
     c                   endif

     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   eval      *INlr = *on
     C                   RETURN
     C                   ENDSR
     C********************************************************************
**
RECORD ADDED.
CHANGES WERE FILED.
SELECTED ENTRIES HAVE BEEN DELETED.
YOU TRIED TO ENTER A RECORD THAT ALREADY EXISTS!!!
APPLICATION FIELD MUST BE FILLED BEFORE THE ENTRY WILL BE ACCEPTED!
YOU MODIFIED A RECORD,BUT IT NOW MATCHES AN EXISTING RECORD..Change Ignored.
