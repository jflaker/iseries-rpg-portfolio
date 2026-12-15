     F********************************************************************
     F*  Program:      Sales Retrieved inquiry
     F*  Name:         MISSLSR
     F*  Written By:   Jeff Flaker
     F*  Date Written: 4/05/00
     F********************************************************************
     FpollsaleD CF   E             WORKSTN MAXDEV(*FILE)
     F                                     SFILE(SCRNSFL:RRN)
     FTBLSTR    IF   E           K DISK
     FCSHREP    IF   E           K DISK
     FINPIPL    IF   E           K DISK
     F********************************************************************
     D                SDS
     D*                     PROGRAM NAME
     D  PROGM                  1     10
     D*                     USER PROFILE
     D  USER                 254    263
     F********************************************************************
     D DIGITS          S              1    DIM(10) CTDATA PERRCD(10)
     D********************************************************************
     d  DateNow        s               d   DATFMT(*ISO)
     D********************************************************************
     D                 DS                  INZ
     D  YYYYMMDD               1      8  0
     D  year                   1      4  0
     D  @year                  1      4
     D  Month                  5      6  0
     D  @Month                 5      6
     D  Day                    7      8  0
     D  @Day                   7      8
     c********************************************************************
     C     KEYS          KLIST
     C                   KFLD                    STORE4            4 0
     C                   KFLD                    YEAR              4 0
     C                   KFLD                    MONTH             2 0
     C                   KFLD                    DAY               2 0
     C********************************************************************
     C* First Time Routine
     C********************************************************************
     C                   TIME                    DateNow
     C                   move      DateNow       YYYYMMDD
     C********************************************************************
     C* Main LIne
     C********************************************************************
     c                   seton                                        25
     c                   write     ScrnKey
     c                   write     PROCESSING
     c                   write     ScrnCTL
     c                   setoFF                                       25

     c                   exsr      FillSubfile
     c*------------------
     c                   dow       *in03 = *off
     c                   seton                                        25
     c                   write     ScrnKey

     c                   if        rrn = 0
     c                   write     NoneHere
     c                   else
     c                   eval      rrn = 1
     c                   endif

     c                   write     ScrnCTL
     c                   read      pollsaleD                            0505
     c                   setoFF                                       25

     c                   if        *in03 = *on
     c                   exsr      endit
     c                   endif

     c                   if        *in05 = *on
     c                   setoff                                       05
     c                   exsr      FillSubfile
     c                   endif

     c                   enddo
     C********************************************************************
     C* End Routine
     C********************************************************************
     c     FillSubfile   begsr
     c                   clear                   rrn
     c                   clear                   s1total
     c                   clear                   s1process

     c                   seton                                        27
     c                   write     ScrnCTL
     c                   setoff                                       27

     c     *loval        setll     Inpipl
     c                   read      Inpipl
     c                   dow       not %eof(inpipl)

     C     INJOBM        CABEQ     'NEW'         NEXT

     c                   eval      s1process = s1process + 1
     c                   write     PROCESSING

     c                   z-add     instor        store4            4 0
     c                   z-add     instor        store5            5 0
     c     Store4        chain     TBLSTR

     c     Keys          chain     CSHREP
     c                   eval      Store = STRNUM

     C     1             SUBST     STRNAM:1      TEST              1
     C     TEST          LOOKUP    DIGITS                                 81
     C     *IN81         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     17            SUBST     STRNAM:X      Strname
     C                   ELSE
     C     17            SUBST     STRNAM:1      Strname
     C                   ENDIF

     c                   eval      %subst(strname:19:2) =
     c                               %subst(stadd3:22:2)
     C*
     c                   if        %found(cshrep)
     c                   eval      mflag = 'Processed'
     c                   else
     c                   move      store5        str5@
     C                   CALL      'CHKSLSCL'
     C                   PARM                    Str5@             5
     C                   PARM                    EXIST             1
     C                   PARM                    DAY
     c                   if        Exist <> 'D' and
     c                             Exist <> 'E' and
     c                             Exist <> 'p'
     c                   goto      NEXT
     c                   endif

     C                   SELECT
     C     EXIST         WHENEQ    'D'
     c                   eval      mflag = 'UNPROCESSED'
     c                   seton                                        72
     C     EXIST         WHENEQ    'E'
     c                   eval      mflag = 'PROC ERROR'
     c                   seton                                        75
     C     EXIST         WHENEQ    'P'
     c                   eval      mflag = 'PROCESSING'
     c                   seton                                        73
     c                   endsl

     c                   endif

     c                   eval      rrn = rrn +1
     c                   eval      s1total = s1total + 1
     C                   WRITE     SCRNSFL                              99
     C                   SETON                                        26
     C                   SETOFF                                       727375
     C*
     C                   WRITE     scrnkey

     c     NEXT          tag
     c                   read      Inpipl
     c                   enddo

     c     EndFill       endsr
     C********************************************************************
     C* End Routine
     C********************************************************************
     c     Endit         begsr
     c                   eval      *INLR = *on
     c                   return
     c                   endsr
     C********************************************************************
**
0123456789
