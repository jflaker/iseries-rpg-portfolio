     F********************************************************************
     F*  Program:      PGMUSRR                                           |
     F*  Application:  PGMUSR file Maintenance                           |
     F*  Written By:   Jeff Flaker                                       |
     F*  Date Written: 05/05/2003                                        |
     F********************************************************************
     FPGMUSRD   CF   E             WORKSTN SFILE(pgmusr1S:RRN)

     Fpgmusrpf  UF A E           K DISK    RENAME(PGMUSRFM:PGMPF)
     Fpgmusrl1  IF   E           K DISK    RENAME(PGMUSRFM:PGML1)
     D********************************************************************
     D                SDS
     D*-*-*-*-*-*-*-*-*-*-*>PROGRAM NAME
     D  PgmName                1     10
     D*-*-*-*-*-*-*-*-*-*-*>USER PROFILE
     D  PgmUser              254    263
      *-------------------------------------------------------------------
     D ERRS            S             77    DIM(6) CTDATA PERRCD(1)

     D @App            S             10
     D @User           S             10
     D ObjType         s             11
     D ValidYN         S              1
     I********************************************************************
     IPGMUSR1K
     I                                          InOption                51
     I                                          InuserID                52
     I                                          Inapp                   53
     C********************************************************************
     C* First Time Routine
     C********************************************************************
     C     KeyByUser     KLIST
     C                   KFLD                    @User
     C                   KFLD                    @App

     C     KeyByApp      KLIST
     C                   KFLD                    @App
     C                   KFLD                    @User
      ********************************************************************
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
     C                   WRITE     nousers
     C                   ENDIF
     C                   WRITE     pgmusr1k

     C                   SETON                                        21
     C                   EXFMT     pgmusr1c
     C                   SETOFF                                       212234
     C                   SETOFF                                       313233
     C                   READ      pgmusr1K                               90
     C                   CLEAR                   ERROR             1
     C                   CLEAR                   ERRMSG

      *-----------Toggle View by user or app----------
     c                   if        *in08 = *on
     c                   if        *in67 = *off
     c                   seton                                        67
     c                   else
     c                   setoff                                       67
     c                   endif
     c                   endif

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
     C                   WRITE     pgmusr1c
     C                   SETOFF                                       23

     c     *in67         caseq     *on           ReadByApp
     c     *in67         caseq     *off          ReadByUser
     c                   endcs

     C     CSRRRN        IFNE      0
     c                   if        csrrrn <= rrn
     C                   Z-ADD     CSRRRN        RRN
     c                   endif
     C                   ELSE
     C                   IF        RRN > 1
     C                   eval      RRN = 1
     C                   ENDIF
     C                   ENDIF

     c                   endsr
     C********************************************************************
     C* Read By Application (PGMUSRL1)
     C********************************************************************
     C     ReadByApp     BEGSR

     C     *LOVAL        SETLL     pgmusrl1
     C                   READ(n)   pgmusrl1
     C                   DOW       not %eof(pgmusrl1)

     c                   exsr      FillFields

     C                   READ(n)   pgmusrl1
     C                   ENDDO

     c                   endsr
     C********************************************************************
     C* Read By User (PGMUSRPF)
     C********************************************************************
     C     ReadByUser    begsr

     C     *LOVAL        SETLL     pgmusrpf
     C                   READ(n)   pgmusrpf
     C                   DOW       not %eof(pgmusrpf)

     c                   exsr      FillFields

     C                   READ(n)   pgmusrpf
     C                   ENDDO

     c                   endsr
     C********************************************************************
     C* Fill Subfile fields
     C********************************************************************
     C     FillFields    BEGSR

     c                   eval      SflOption = Allow
     C                   eval      SflApp    = Pgm
     C                   eval      SflUserID = User

     C                   SETON                                        22
     C                   ADD       1             RRN
     C                   WRITE     pgmusr1s

     C                   ENDSR
     C********************************************************************
     C* READ CHANGE
     C********************************************************************
     C     CHG           BEGSR

     C     RRN           IFNE      0
     C                   Z-ADD     1             RRN
     C                   READC     PGMusr1S                               90
     C                   DOW       not *in90

     C                   IF        SflOption <> 'D'
     c                   eval      @User = SflUserID
     c                   eval      @App  = SflApp
     C     KeyByUser     setll     pgmusrpf                             99
     c                   IF        not *in99
     c     KeyByUser     chain     pgmusrpf
     c                   eval      Allow = SflOption
     c                   update    pgmpf
     c                   endif
     c                   eval      errmsg = errs(2)

     C                   else
     c                   eval      @User  = SflUserID
     c                   eval      @App   = SflApp
     C     KeyByUser     setll     pgmusrpf                               99
     c                   IF        *in99
     C     KeyByUser     CHAIN     pgmusrpf
     C                   DELETE    pgmusrpf
     c                   eval      errmsg = errs(3)
     C                   ENDIF
     C                   ENDIF

     C                   READC     pgmusr1S                               90
     C                   ENDDO
     C                   ENDIF

     C                   EXSR      ADDNEW

     C                   ENDSR
     C********************************************************************
     C* ADD NEW ENTRY
     C********************************************************************
     C     ADDNEW        BEGSR

     c                   eval      @User  = InUserID
     c                   eval      @App   = InApp

     c                   if        not *in51 and not *in52 and not *in53
     c     KeyByUser     chain     pgmusrpf                           85
     c                   if        Not %found(pgmusrpf)
     c                   eval      Allow   = InOption
     c                   eval      User    = InUserID
     C                   eval      Pgm     = InApp
     c                   write     pgmpf
     c                   eval      errmsg = errs(1)

     c                   clear                   InOption
     c                   clear                   InUserID
     c                   clear                   InApp
     c                   endif
     c                   endif

     C                   ENDSR
     C********************************************************************
     C* VALIDATE ADD SCREEN
     C********************************************************************
     C     VAddNew       BEGSR
     C                   SETOFF                                       404142
     C                   SETOFF                                       434445

     c                   eval      @User = InUserID
     c                   eval      @App  = InApp
      *----Is there an attempt to add but all fields aren't filled
     c                   if        (not *in51 and (*in52 or *in53)) or
     c                             (not *in52 and (*in51 or *in53)) or
     c                             (not *in53 and (*in51 or *in52))
     c                   eval      errmsg = errs(6)
     C                   setoff                                       06
     c                   goto      EndVAdd
     c                   endif

      *----Check the USERID Field----
      *----Check for Valid User Profile-----
     c                   if        InUserID <> ' '
     c                   call      'CHKOBJ'
     c                   parm                    InUserID
     c                   parm      '*USRPRF'     ObjType
     c                   parm                    ValidYN
     c                   if        ValidYN = 'N'
     c                   eval      errmsg = errs(5)
     C                   setoff                                       06
     c                   endif
     c                   endif

      *----Duplicate Record-------
     c     KeyByUser     chain     pgmusrpf
     c                   if        %found
     c                   eval      errmsg = errs(4)
     C                   setoff                                       06
     c                   endif

     C     EndVAdd       ENDSR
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
USER PROFILE DOES NOT EXIST: THIS FIELD IS THE USER SIGNON, NOT NAME.
ALL FIELDS MUST BE FILLED BEFORE ENTRY IS ACCEPTED
