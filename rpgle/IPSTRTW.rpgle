      ********************************************************************
      *  Program:
      *  Name:
      *  Application:  NEW STORE IP ADDRESS MAINTENANCE
      *  Written By:   JEFF FLAKER
      *  Date Written: |06|15|2000|
      *  Program Type:
      *  Frequency:
      *  Description:
      *
      *  Called By:
      *  Calls To:
      ********************************************************************
      /copy lntcgisrc/ilesrc,hspecs
      /copy lntcgisrc/ilesrc,hspecsbnd
      ********************************************************************
     FINPIPL    IF   E           K DISK    usropn
     FSTRIPPF   IF   E           K DISK    usropn
     FTBLSTR    IF   E           K DISK    usropn
     FIPSTRTPF  UF   E           K DISK    usropn
     F                                     INFDS(INFO)
     FIPSTRTLF  IF   E           K DISK    usropn
     F                                     RENAME(IPSTRTFM:IPSTRT)
     FWebItmLF  if   e           k disk    usropn
     F********************************************************************
      /copy lntcgisrc/ilesrc,webcountpr
      /copy lntcgisrc/ilesrc,prototypeb
      /copy lntcgisrc/ilesrc,usec
      /copy lntcgisrc/ilesrc,variables3

     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('IPSTRTH')

     D ERRS            S             75    DIM(11) CTDATA PERRCD(1)
     D DIGITS          S              1    DIM(10) CTDATA PERRCD(10)
     D********************************************************************
     D INFO            DS
     D  #RCDS                156    159B 0
     D********************************************************************
     D                 DS
     D  IPADD                  1     12  0
     D  ADD1A                  1      3  0 INZ(0)
     D  ADD2A                  4      6  0 INZ(0)
     D  ADD3A                  7      9  0 INZ(0)
     D  ADD4A                 10     12  0 INZ(0)

     DPSSDS            DS
     D  WSID                 244    253
     D  USERID               254    263
     D  JOBNUM               264    273
     D  LOGWS                244    253
     D  LOGUSR               254    263
     D  LOGJB#               264    273

     d ProgName        s             10    inz('IPSTRTW')

     d DateNowD        s               d   datfmt(*ISO)
     d #DateNow        s              8  0
     d TimeNowT        s               t   timfmt(*ISO)
     d #TimeNow        s              6  0

     d #OutDate        s              8  0
     d RndKey          s             64
     d MenuName        s             20

     d i               s             10i 0
     d #len            s              1  0
     d ItemCnt         s              9  0
     d @ASKIP          s              3
     d @CRTSTR         s              2
     d @FILLIP         s              3

     d @str4           s              4
     d @str5           s              5
     d #str5           s              5  0
     d #str4           s              4  0

     d @add1           s              3
     d @add2           s              3
     d @add3           s              3
     d @add4           s              3
     C********************************************************************
      /copy lntcgisrc/ilesrc,prolog3
     C********************************************************************
     C     IPKEY         KLIST
     C                   KFLD                    #ADD1
     C                   KFLD                    #ADD2
     C                   KFLD                    #ADD3
     C                   KFLD                    #ADD4
     C********************************************************************
     C     *LIKE         DEFINE    ISADD1        #ADD1
     C     *LIKE         DEFINE    ISADD2        #ADD2
     C     *LIKE         DEFINE    ISADD3        #ADD3
     C     *LIKE         DEFINE    ISADD4        #ADD4

     c     *dtaara       define                  NEWSTRCRT         2 0
     c     *dtaara       define                  NEWSTRIP          3 0
     c     *dtaara       define                  PRESTRCRT         3 0

     C********************************************************************
     C* FIRST TIME ROUTINE
     C********************************************************************
     c                   open      INPIPL
     c                   open      STRIPPF
     c                   open      TBLSTR
     c                   open      IPSTRTPF
     c                   open      IPSTRTLF

     c                   exsr      RtvEnvVar

     C* *--CHECK USER AUTHORIZATIONS--*

     C                   CALL      'CHKAUTHR'
     C                   PARM      'IPSTRTR'     PROG             10
     C                   PARM                    USERID
     C                   PARM                    ALLOW             1
     C                   PARM      'G'           APPL              1

     C     ALLOW         IFEQ      'N'
     c                   callp     updhtmlvar('DISABLE':'disabled')
     c                   else
     c                   callp     updhtmlvar('DISABLE':' ')
     c*******************exsr      endit
     C                   ENDIF

     c                   eval      MenuName = ZhbGetVar('MenuName')
     c                   eval      RndKey   = ZhbGetVar('O')
     c                   call      'CHKCGIKEY'
     c                   parm                    UserID
     c                   parm                    RndKey
     c                   parm                    MenuName
     c                   if        RndKey = ' '
     c                   exsr      endit
     c                   endif
     C* *--END USER AUTHORIZATION--*

      *****Current Date and Time******
     c                   TIME                    DateNowD
     c                   movel     DateNowD      #DateNow

     c                   TIME                    TimeNowT
     c                   movel     TimeNowT      #TimeNow

     C                   eval      ItemCnt = ZhbGetVarCnt('STORE')
     c                   eval      @crtstr = ZhbGetVar('CRTSTR')
     c                   eval      @fillip = ZhbGetVar('FILLIP')
     c                   eval      @askip  = ZhbGetVar('ASKIP')
     c                   if        ItemCnt > 0 or
     c                             (@crtstr <> ' ' or @fillip <> ' ' or
     C                              @askip <> ' ')
     c                   exsr      $input
     c                   endif
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   callp     ClrHtmlBuffer
     C*
     c                   call      'DATCHG'
     c                   parm                    #DateNow
     c                   parm      'YMD'         Informat          3
     c                   parm      'MDY'         outformat         3
     c                   parm                    #OutDate

     c                   callp     updhtmlvar('DATE':
     c                               %editw(#OutDate:'  /  /    '))
     c                   callp     updhtmlvar('TIME':
     c                               %editw(#TimeNow:'  :  :  '))
     c                   callp     updhtmlvar('USER':USERID)

     c                   callp     updhtmlvar('O':RNDKEY)
     c                   callp     updhtmlvar('MenuName':%trim(MenuName))

     c                   open      WebItmLF
     c     ProgName      chain     WebItmlF

     c                   if        %found
     c                   callp     updhtmlvar('SCREENTITLE':MENTXT)
     c                   endif

     C                   callp     wrtsection('top')
     c                   exsr      IpDetail
     c                   exsr      PendDtl
     c                   exsr      CtlVals
     c                   exsr      ENDIT
     C********************************************************************
     C* FIll in IP Detail
     C********************************************************************
     C     IpDetail      BEGSR

     c                   if        #RCDS = 0
     c                   callp     wrtsection('ENDIPDETAIL')
     c                   callp     wrtsection('NOIPDETAIL')

     c                   else
     c     *loval        setll     IPSTRTPF
     C                   READ      IPSTRTPF
     c                   dow       Not %eof(IPSTRTPF)
     c                   eval      #str4  = isstr
     C     #str4         CHAIN     TBLSTR
     c                   if        %found(TBLSTR)

     C                   if        STSDAT <> 0
     c                   call      'DATCHG'
     c                   parm                    STSDAT
     c                   parm      'YMD'         Informat
     c                   parm      'MDY'         outformat
     c                   parm                    #OutDate

     C                   CALL      'DATE13'
     C                   PARM                    #DateNow
     C                   PARM                    STSDAT
     C                   PARM                    DAYS              7 0
     C                   ENDIF
     C*
     C     1             SUBST     STRNAM:1      TEST              1
     C     TEST          LOOKUP    DIGITS                                 65
     C     *IN65         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     25            SUBST     STRNAM:X      NAME             30
     C                   ELSE
     C                   MOVEL(P)  STRNAM        NAME
     C                   ENDIF
     c                   eval      %subst(Name:29:2) = %subst(stadd3:22:2)
     c                   callp     updhtmlvar('STORE':%editc(#str4:'Z'))
     c                   callp     updhtmlvar('NAME':%TRIM(NAME))
     c                   callp     updhtmlvar('IPADD1':%editc(isadd1:'3'))
     c                   callp     updhtmlvar('IPADD2':%editc(isadd2:'3'))
     c                   callp     updhtmlvar('IPADD3':%editc(isadd3:'3'))
     c                   callp     updhtmlvar('IPADD4':%editc(isadd4:'3'))
     c                   callp     updhtmlvar('OPEN':
     c                                        %editw(#OutDate:'  /  /    '))
     c                   callp     updhtmlvar('DAYS':%editc(DAYS:'J'))
     c                   callp     wrtsection('IPDETAIL')
     c                   endif
     C                   READ      IPSTRTPF
     c                   enddo
     c                   endif

     c                   callp     wrtsection('ENDIPDETAIL')
     c                   endsr
      *=====================================================================******
      *  Retrieve PENDING store
      *=====================================================================******
     c     PendDtl       begsr
     c                   callp     wrtsection('PENDHEADER')

     c     *loval        setll     tblstr
     c                   read      tblstr

     c                   dow       not %eof(tblstr)

     c                   eval      #str5 = STRNUM
     c     #str5         chain     inpipl
     c     #str5         chain     ipstrtpf
     c     #str5         chain     strippf

     c                   if        not %found(inpipl)   and
     c                             not %found(ipstrtpf) and
     c                             %found(strippf) and
     c                             STSDAT > #DateNow

     C                   CALL      'DATE13'
     C                   PARM                    #DateNow
     C                   PARM                    STSDAT
     C                   PARM                    DAYS              7 0
     c                   call      'DATCHG'
     c                   parm                    STSDAT
     c                   parm      'YMD'         Informat
     c                   parm      'MDY'         outformat
     c                   parm                    #OutDate

     C     1             SUBST     STRNAM:1      TEST              1
     C     TEST          LOOKUP    DIGITS                                 65
     C     *IN65         IFEQ      *ON
     C     ' '           SCAN      STRNAM:1      X                 2 0
     C                   ADD       1             X
     C     25            SUBST     STRNAM:X      NAME
     C                   ELSE
     C                   MOVEL(P)  STRNAM        NAME
     C                   ENDIF
     c                   eval      %subst(Name:29:2) = %subst(stadd3:22:2)
     c                   callp     updhtmlvar('STORE':%editc(#str5:'Z'))
     c                   callp     updhtmlvar('NAME':%trim(NAME))
     c                   callp     updhtmlvar('OPEN':
     c                                       %editw(#OutDate:'  /  /    '))
     c                   callp     updhtmlvar('DAYS':%editc(DAYS:'J'))
     c                   callp     wrtsection('PENDDETAIL')
     c                   endif
     c                   read      tblstr
     c                   enddo

     c                   callp     wrtsection('ENDPENDDETAIL')
     c                   endsr
      *=====================================================================******
      *  Retrieve automation values
      *=====================================================================******
     c     CtlVals       begsr
     C                   IN        *DTAARA
     c                   callp     updhtmlvar('CRTSTR':
     c                              %editc(NEWSTRCRT:'3'))
     c                   callp     updhtmlvar('FILLIP':
     c                              %editc(NEWSTRIP:'3'))
     c                   callp     updhtmlvar('ASKIP':
     c                              %editc(PRESTRCRT:'3'))
     c                   callp     updhtmlvar('O':RNDKEY)
     c                   callp     wrtsection('ENDHTML')
     c                   endsr
      *=====================================================================******
      *  Get input from web
      *=====================================================================******
     C     $input        begsr

     C                   eval      i = 1
     C                   DOU       i > ItemCnt
     C*    -----------------------------------------
     c                   eval      @str4 = ZhbGetVar('STORE':i)
     C                   eval      #len = %len(%trim(@str4))

     C                   select
     C     #len          wheneq    1
     C                   eval      @str4 = '000' + @str4
     C     #len          wheneq    2
     C                   eval      @str4 = '00' + @str4
     C     #len          wheneq    3
     C                   eval      @str4 = '0'  + @str4
     C                   endsl
     c                   move      @str4         #str4
     c                   eval      #str5 = #str4
     C*    -----------------------------------------
     c                   eval      @add1 = ZhbGetVar('ADD1':i)
     C                   eval      #len = %len(%trim(@add1))

     C                   select
     C     #len          wheneq    0
     C                   eval      @add1 = '000'
     C     #len          wheneq    1
     C                   eval      @add1 = '00' + @add1
     C     #len          wheneq    2
     C                   eval      @add1 = '0'  + @add1
     C                   endsl
     c                   move      @add1         #add1
     C*    -----------------------------------------
     c                   eval      @add2 = ZhbGetVar('ADD2':i)
     C                   eval      #len = %len(%trim(@add2))

     C                   select
     C     #len          wheneq    0
     C                   eval      @add2 = '000'
     C     #len          wheneq    1
     C                   eval      @add2 = '00' + @add2
     C     #len          wheneq    2
     C                   eval      @add2 = '0'  + @add2
     C                   endsl
     c                   move      @add2         #add2
     C*    -----------------------------------------
     c                   eval      @add3 = ZhbGetVar('ADD3':i)
     C                   eval      #len = %len(%trim(@add3))

     C                   select
     C     #len          wheneq    0
     C                   eval      @add3 = '000'
     C     #len          wheneq    1
     C                   eval      @add3 = '00' + @add3
     C     #len          wheneq    2
     C                   eval      @add3 = '0'  + @add3
     C                   endsl
     c                   move      @add3         #add3
     C*    -----------------------------------------
     c                   eval      @add4 = ZhbGetVar('ADD4':i)
     C                   eval      #len = %len(%trim(@add4))
     C*
     C                   select
     C     #len          wheneq    0
     C                   eval      @add4 = '000'
     C     #len          wheneq    1
     C                   eval      @add4 = '00' + @add4
     C     #len          wheneq    2
     C                   eval      @add4 = '0'  + @add4
     C                   endsl
     c                   move      @add4         #add4

     C*    -----------------------------------------
     c                   exsr      UpdateIP
     C                   eval      i = i + 1
     c                   enddo

     c                   exsr      UpdateCtl

     c                   endsr
      *=====================================================================******
      *  Update input values
      *=====================================================================******
     C     UpdateIP      begsr

     c     #str5         chain     ipstrtpf
     c                   if        %found(ipstrtpf)
     c                   eval      isadd1 = #add1
     c                   eval      isadd2 = #add2
     c                   eval      isadd3 = #add3
     c                   eval      isadd4 = #add4
     c                   update    ipstrtfm
     c                   endif

     c                   endsr
      *=====================================================================******
      *  Update input values
      *=====================================================================******
     C     UpdateCtl     begsr

     C*    -----------------------------------------
     c                   eval      #len = %len(%trim(@crtstr))
     C                   select
     C     #len          wheneq    0
     C                   eval      @crtstr = '00'
     C     #len          wheneq    1
     C                   eval      @crtstr = '0' + @crtstr
     C                   endsl
     C*    -----------------------------------------
     c                   eval      #len = %len(%trim(@fillip))
     C                   select
     C     #len          wheneq    0
     C                   eval      @fillip = '000'
     C     #len          wheneq    1
     C                   eval      @fillip = '00' + @fillip
     C     #len          wheneq    2
     C                   eval      @fillip = '0'  + @fillip
     C                   endsl
     C*    -----------------------------------------
     c                   eval      #len = %len(%trim(@askip))
     C                   select
     C     #len          wheneq    0
     C                   eval      @askip  = '000'
     C     #len          wheneq    1
     C                   eval      @askip  = '00' + @askip
     C     #len          wheneq    2
     C                   eval      @askip  = '0'  + @askip
     C                   endsl
     C*    -----------------------------------------
     C     *LOCK         IN        *DTAARA
     c                   move      @crtstr       NEWSTRCRT
     c                   move      @fillip       NEWSTRIP
     c                   move      @askip        PRESTRCRT
     C                   OUT       *DTAARA
     c                   endsr
      *=====================================================================******
      *  Retrieve environment variables
      *=====================================================================******
     C     RtvEnvVar     begsr

     C                   callp     gethtml(fn:lib:mbr)
      * Use getenvp to get this server's protocol and name
     C                   eval      S_Protocol =getenv('SERVER_PROTOCOL':
     C                             qusec)
     C                   eval      S_Name     =getenv('SERVER_NAME':
     C                             qusec)
     C                   eval      USERID =getenv('REMOTE_USER':qusec)
      *
     C                   eval      webprogram = 'IPSTRTW'
     C                   callp     webcountr(userid:webprogram)
     C                   endsr
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     c                   callp     wrtsection('*fini')
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
     C********************************************************************
**
0123456789
