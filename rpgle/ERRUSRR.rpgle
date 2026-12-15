     F********************************************************************
     F*  Program:      ERRUSRR                                           |
     F*  Application:  ERRUSR file Maintenance                           |
     F*  Written By:   Jeff Flaker                                       |
     F*  Date Written: 03/20/2003                                        |
     F********************************************************************
     Ferrusrd   CF   E             WORKSTN SFILE(errusr1S:RRN)
     FPROFILELF IF   E           K DISK    USROPN
     FPRFEXCEPT IF   E           K DISK    USROPN
     Ferrusrpf  UF A E           K DISK    RENAME(ERRUSRFM:ERRPF)
     Ferrusrl1  UF A E           K DISK    RENAME(ERRUSRFM:ERRL1)
     D********************************************************************
     D                SDS
     D*-*-*-*-*-*-*-*-*-*-*>PROGRAM NAME
     D  PgmName                1     10
     D*-*-*-*-*-*-*-*-*-*-*>USER PROFILE
     D  PgmUser              254    263
      *-------------------------------------------------------------------
     D ERRS            S             77    DIM(12) CTDATA PERRCD(1)

     D ValidYN         S              1
     D ObjType         S             11
     d ErrRRN          s              4  0
     I********************************************************************
     IERRUSR1K
     I                                          InSend                  51
     I                                          InuseriD                52
     I                                          Inpgmerr                53
     I                                          Inintadr                54
     C********************************************************************
     C     ErrUsrKey     KLIST
     C                   KFLD                    @pgmerr          10
     C                   KFLD                    @Userid          10
     C                   KFLD                    @Intadr          40
     C********************************************************************
     c     *entry        plist
     c                   parm                    system            8
     C********************************************************************
     C* First Time Routine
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
     c                   eval      errmsg   = errs(11)
     c                   seton                                        60
     c                   endif

     C                   IF        %subst(system:1:6) = '*COMPANY*' or
     c                             system = 'EDI'
     c                   open      profilelf
     c                   open      PRFEXCEPT
     c                   endif
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C     *INLR         DOWEQ     *OFF

     C                   EXFMT     errusr0
     C                   SETOFF                                       4142
     c                   clear                   errmsg

     c                   if        *in03 = *on
     c                   exsr      endit
     c                   endif

     c                   exsr      Vfm0

     c                   if        errmsg = *blank
     c                   exsr      mainsfl
     c                   endif

     C                   ENDDO
     C********************************************************************
     C* MAIN subfile
     C********************************************************************
     c     mainsfl       begsr
     c                   exsr      FillSubfile
     c                   clear                   csrrrn

     C     *INLR         DOWEQ     *OFF

     C                   IF        rrn = 0
     c                   seton                                        60
     C                   ENDIF

     C                   WRITE     errusr1K

     C                   SETON                                        21
     C                   EXFMT     errusr1C
     C                   SETOFF                                       21
     C                   READ      errusr1K                               90

     c                   if        *in60 = *off
     C                   CLEAR                   ERRMSG
     c                   endif

     C                   SETOFF                                       454647
     C                   SETOFF                                       48

     c                   if        *in03 = *on
     c                   exsr      endit
     c                   endif

     c     *in12         cabeq     *on           endmain

     c                   if        *in08 = *on
     c                   if        *in88 = *on
     c                   setoff                                       88
     c                   else
     c                   seton                                        88
     c                   endif
     c                   seton                                        05
     c                   endif

     c                   if        *in05 = *on
     c                   exsr      FillSubfile
     c                   else
     c                   if        *in60 = *off
     c                   exsr      Vsfl
     c                   exsr      vaddnew
     c                   endif
     c                   endif

     c     *in06         caseq     *on           chg
     c                   endcs

     C                   ENDDO

     c     endmain       endsr
     C********************************************************************
     C* Validate selection screen
     C********************************************************************
     C     VFM0          BEGSR
     c*------------------
     c* Check the USERID Field
     C                   IF        s0all  = *blank and
     c                             s0user = *blank
     c                   eval      errmsg = errs(12)
     C                   seton                                        4142
     c                   endif
     c*------------------
     C                   ENDSR
     C********************************************************************
     C* Validate subfile
     C********************************************************************
     C     Vsfl          BEGSR

     C     RRN           cabeq     0             endvsfl
     c*------------------
     c                   clear                   ErrRRN
     C                   Z-ADD     1             RRN
     C                   READC     errusr1S
     C                   DOW       not %eof
     c                   eval      s1update = ' '
     c*---------
     C                   IF        s1send <> 'D'
     c*------------------
     c* Check the USERID Field
     C                   IF        %subst(system:1:6) = '*COMPANY*' or
     c                             system = 'EDI'
     C     S1USERID      CHAIN     PROFILELF
     C     S1USERID      CHAIN     PRFEXCEPT
     c                   if        NOT %FOUND(profilelf) and
     c                             NOT %FOUND(PRFEXCEPT)
     c                   eval      errmsg = errs(10)
     c                   eval      ErrRRN = rrn
     c                   eval      s1update = 'N'
     C                   seton                                        41
     c                   endif
     c                   endif
     c*------------------
     c* Check Email
     c                   if        S1intadr <> ' ' and
     c                             %scan('@':S1intadr) = 0
     c                   eval      ErrRRN = rrn
     c                   eval      s1update = 'N'
     C                   seton                                        42
     C                   setoff                                       06
     c                   eval      errmsg = errs(5)
     c                   endif
     C                   ENDIF
     c*---------
     c                   update    errusr1s
     c                   setoff                                       4142

     C                   READC     errusr1S
     C                   ENDDO
     c*------------------
     c                   if        rrn <> 0

     c                   if        ErrRRN <> 0
     C                   eval      RRN = ErrRRN
     c                   else
     C                   IF        csrrrn <> 0
     C                   eval      RRN = csrrrn
     c                   else
     c                   eval      rrn = 1
     C                   ENDIF
     C                   ENDIF

     C                   ENDIF
     c*------------------
     C     endvsfl       ENDSR
     C********************************************************************
     C* VALIDATE ADD SCREEN
     C********************************************************************
     C     VAddNew       BEGSR

     C                   movea     *in(51)       @4                4
     C     @4            cabeq     '1111'        EndVAdd

     c*------------------
     c* If INSEND is filled, but nothing else
     c                   if        insend = ' '
     c                   eval      errmsg = errs(9)
     C                   setoff                                       06
     C                   SETON                                        45
     c                   goto      EndVAdd
     c                   endif
     c*------------------
     c* Check the USERID Field
     C                   IF        %subst(system:1:6) = '*COMPANY*' or
     c                             system = 'EDI'
     C     INUSERID      CHAIN     PROFILELF
     c                   if        NOT %FOUND
     c                   eval      errmsg = errs(10)
     C                   setoff                                       06
     C                   SETON                                        46
     c                   goto      EndVAdd
     c                   endif
     c                   endif
     c*------------------
     C* Check App
     c                   if        Inpgmerr = ' '
     c                   eval      errmsg = errs(3)
     C                   setoff                                       06
     C                   SETON                                        47
     c                   goto      EndVAdd
     c                   endif
     c*------------------
     c* Check Email
     c                   if        Inintadr = ' '
     c                   eval      errmsg = errs(5)
     C                   SETON                                        48
     C                   setoff                                       06
     c                   goto      EndVAdd
     c                   endif

     c                   if        %scan('@':Inintadr) = 0
     c                   eval      errmsg = errs(5)
     C                   SETON                                        48
     C                   setoff                                       06
     c                   endif
     c*------------------
     c* Duplicate Record
     c                   eval      @pgmerr = inpgmerr
     c                   eval      @Userid = inuserid
     c                   eval      @Intadr = inintadr
     c     ErrUsrKey     chain     errusrpf
     c                   if        %found
     C                   setoff                                       06
     C                   SETON                                        454647
     C                   SETON                                        48
     c                   eval      errmsg = errs(8)
     c                   endif

     C     EndVAdd       ENDSR
     C********************************************************************
     C* Fill Subfile
     C********************************************************************
     C     FillSubfile   BEGSR

     C                   CLEAR                   RRN
     C                   SETOFF                                       2122
     C                   SETON                                        23
     C                   WRITE     errusr1c
     C                   SETOFF                                       23
     c*------------------
     C                   IF        S0ALL = 'X'
     c                   if        *in88 = *on
     C     *LOVAL        SETLL     errusrl1
     C                   READ(n)   errusrl1
     c                   else
     C     *LOVAL        SETLL     errusrpf
     C                   READ(n)   errusrpf
     c                   endif
     C                   ELSE

     C     S0USER        SETLL     errusrl1
     C                   READ(n)   errusrl1
     c                   endif
     c*------------------
     C                   DOW       not %eof
     c                   eval      s1send   = send
     C                   eval      s1userid = Userid
     C                   eval      Huserid  = Userid
     C                   eval      s1pgmerr = PgmErr
     C                   eval      s1intadr = IntAdr
     C                   eval      Hintadr  = IntAdr

     C                   SETON                                        22
     C                   ADD       1             RRN
     C                   WRITE     errusr1S

     C                   IF        S0ALL = 'X'
     c                   if        *in88 = *on
     C                   READ(n)   errusrl1
     c                   else
     C                   READ(n)   errusrpf
     c                   endif
     C                   ELSE
     C                   READ(N)   ERRUSRL1
     C                   ENDIF

     C                   ENDDO
     c*------------------
     c                   if        csrrrn <> 0
     c                   eval      rrn = csrrrn
     c                   else
     c                   if        rrn > 0
     c                   eval      rrn = 1
     c                   endif
     c                   endif

     c                   endsr
     C********************************************************************
     C* READ CHANGE
     C********************************************************************
     C     CHG           BEGSR

     C     RRN           cabeq     0             endchg
     c*------------------
     C                   Z-ADD     1             RRN
     C                   READC     errusr1S
     C                   DOW       not %eof

     c     s1update      cabeq     'N'           next
     c                   eval      @pgmerr = s1pgmerr
     c                   eval      @Userid = hUserID
     c                   eval      @intadr = hintadr
     c*---------
     C                   IF        s1send = 'D'
     C     ErrUsrKey     CHAIN     errusrpf
     c                   if        %found
     C                   DELETE    errusrpf
     c                   eval      errmsg = errs(7)
     C                   ENDIF
     C                   ENDIF
     c*---------
     C                   IF        s1send <> 'D'
     c*------------------
     c* Check the USERID Field
     c     ErrUsrKey     chain     errusrpf
     c                   if        %found
     c                   eval      SEND   = s1send
     c                   eval      Userid = S1UserID
     C                   eval      PgmErr = s1pgmerr
     C                   eval      IntAdr = s1intadr
     C                   update    errpf
     c                   eval      errmsg = errs(6)
     C                   ENDIF
     C                   ENDIF
     c*---------
     c     next          tag
     C                   READC     errusr1S
     C                   ENDDO
     c*------------------
     c                   if        rrn <> 0

     c                   if        ErrRRN <> 0
     C                   eval      RRN = ErrRRN
     c                   else
     C                   IF        csrrrn <> 0
     C                   eval      RRN = csrrrn
     c                   else
     c                   eval      rrn = 1
     C                   ENDIF
     C                   ENDIF

     C                   ENDIF
     c*------------------
     C                   EXSR      ADDNEW

     C     endchg        ENDSR
     C********************************************************************
     C* ADD NEW ENTRY
     C********************************************************************
     C     ADDNEW        BEGSR
     C     @4            cabeq     '1111'        EndAdd

     c                   eval      @Userid = inUserID
     c                   eval      @pgmerr = inpgmerr
     c                   eval      @intadr = inintadr
     c*------------------
     c     ErrUsrKey     chain     errusrpf
     c                   if        Not %found
     c                   eval      send    = InSend
     c                   eval      UserID  = InUserID
     C                   eval      PgmErr  = Inpgmerr
     C                   eval      IntAdr  = Inintadr

     c                   write     errpf
     c                   eval      errmsg = errs(1)
     c                   endif
     c*------------------
     c                   clear                   InSend
     c                   clear                   InUserID
     c                   clear                   Inpgmerr
     c                   clear                   Inintadr

     c     endadd        tag
     c                   exsr      FillSubfile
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
RECORD ADDED
INVALID USER ID
APP CAN NOT BE BLANK
E-MAIL CAN NOT BE BLANK
E-MAIL DOES NOT SEEM VALID
CHANGES WERE FILED
SELECTED ENTRIES HAVE BEEN DELETED
YOU TRIED TO ENTER A RECORD THAT ALREADY EXISTS!!!
SEND OPTION MUST BE Y OR N
USER PROFILE DOES NOT EXIST: THIS FIELD IS THE USER SIGNON, NOT NAME
USER HAS INSUFFICIENT AUTHORITY TO MAINTAIN FILE
SELECTION INVALID
