     F********************************************************************
     F*  Program:       PMSRQSDTL                                        |
     F*  Name:          PMSRQSDTL
     F*  Written By:    Jeff Flaker                                      |
     F*  Date Written:  |06|02|2003|                                     |
     F*  Description:   Put PMSRQS detail to html
     F********************************************************************
      /COPY lntcgisrc/ilesrc,HSPECS
      /COPY lntcgisrc/ilesrc,HSPECSBND
      ********************************************************************
     Fpmsrqsl1  uf a e           k DISK    usropn rename(pmsrqsr:rqs)
     Fpmsrqstxt3uf a e           k DISK    usropn rename(pmstxtr:txt)
     Fpmsrqsnot1uf a e           k DISK    usropn rename(pmsnotr:note)
     Fpmspgmal1 if   e           k DISK    usropn
     FPMSUSRPF  if   e           k disk    usropn
     FPMSDEPTPF if   e           k disk    usropn
     FPMSAUTHPF if   e           k disk    usropn

      /copy lntcgisrc/ilesrc,webcountpr
      *--------------------------------------------------------------------
      * Prototype defintions and standard system API error structure
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prototypeb
      /copy lntcgisrc/ilesrc,usec
      *--------------------------------------------------------------------
      * Variables common to CGI programs
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,variables3
      ********************************************************************
     d Session         s             64
     d MenuName        s             64

     d MonthArray      s              3    Dim(12) ctdata perrcd(12)

     d StsArray        s              4    dim(9999) inz(*hival)
     d StsTextArray    s             10    dim(9999) inz(*hival)
     d StatusText      s             10
     d StsElement      s              2  0

     d PriorityArray   s              4    dim(4)  ctdata perrcd(4)

     d PgmrArray       s             10    dim(9999) inz(*hival) ascend
     d PgmrElem        s              4  0 inz(0)

     d UserDept        s             20
     d UserDeptArray   s             20    dim(9999) inz(*hival) ascend
     d UserDeptElem    s              4  0 inz(0)

     d DptUser         s             10

     d DeptArray       s             20    dim(9999) inz(*hival) ascend
     d DeptElem        s              4  0 inz(0)

     d MISAreaArray    s             10    dim(9999) inz(*hival) ascend
     d MISAreaElem     s              4  0 inz(0)

     d RqTypeArray     s             10    dim(9999) inz(*hival) ascend
     d RqTypeElem      s              4  0 inz(0)

     d work_iso        s               d   datfmt(*iso)
     d @WRKISO         ds
     d @YearNow                1      4
     d #YearNow                1      4  0
     d @Junk1                  5      5
     d @MonthNow               6      7
     d #MonthNow               6      7  0
     d @Junk2                  8      8
     d @DayNow                 9     10
     d #DayNow                 9     10  0

     d proju           s             15
     d UserDpt         s             20
     d $user           s             10
     d Disabled        s              8    inz('disabled')
     d Blnk            s              1    inz(' ')
     d TextLength      s              4  0
     d TextIndex       s              4  0 inz(72)
     d #RqsStrDate     s              8  0
     d #RqsEndDate     s              8  0
     d @Temp           s              8
     d Length          s              3  0


     d @RqsStrDateL    s             10d   datfmt(*iso)
     d @RqsStrDate     ds
     d StartYear               1      4
     d junk1                   5      5    inz('-')
     d StartMonth              6      7
     d junk2                   8      8    inz('-')
     d StartDay                9     10

     d @RqsEndDateL    s             10d   datfmt(*iso)
     d @RqsEndDate     ds
     d EndYear                 1      4
     d junka                   5      5    inz('-')
     d EndMonth                6      7
     d junkb                   8      8    inz('-')
     d EndDay                  9     10

     d @RqsCompDateL   s             10d   datfmt(*iso)
     d @RqsCompDate    ds
     d CompYear                1      4
     d junkc                   5      5    inz('-')
     d CompMonth               6      7
     d junkd                   8      8    inz('-')
     d CompDay                 9     10

     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('PROMISH')

     d @percent        s              3
     d #percent        s              3  0

     d StsNoteYN       s              1
     d Position        s              5  0
     d Dept            s             20
     d MISArea         s             10
     d RqType          s             10
     d i               s             10i 0
     d ReqUser         s             10
     D @REQID          s              5
     D ActType         s              6
     d ReqID           s              5  0
     d ProjText        s             50
     d Status          s              3
     d PctComp         s              3  0
     d @PctComp        s              3
     d FirstName       s             10
     d LastName        s             15
     d Department      s             20
     d RequestType     s             10
     d Sponsor         s             35
     d Programmer      s             10
     d Priority        s              1

     d ProjBusVal      s              9  0
     d @ProjBusVal     s              9
     d ActualBusVal    s              9  0
     d @ActualBusVal   s              9

     d ProjSales       s              9  0
     d @ProjSales      s              9
     d ActualSales     s              9  0
     d @ActualSales    s              9

     d ProjExpSav      s              9  0
     d @ProjExpSav     s              9
     d ActualExpSav    s              9  0
     d @ActualExpSav   s              9

     d ProjExpens      s              9  0
     d @ProjExpens     s              9
     d ActualExpens    s              9  0
     d @ActualExpens   s              9

     d ProjCaptal      s              9  0
     d @ProjCaptal     s              9
     d ActualCaptal    s              9  0
     d @ActualCaptal   s              9

     d ProjManDays     s              5  0
     d @ProjManDays    s              5
     d ActualManDays   s              5  0
     d @ActualManDays  s              5

     d ProjDesc        s           7200
     d SoftBen         s           7200
     d ProjStsNot      s           7200
     d Effort          s              1
     d AldProjNum      s             10
     d MastProjID      s             15
     d DevAssign       s             10
     d Program         s             20
      *--------------------------------------------------------------------
      * Prolog common to CGI programs
      * -Receive input from the remote browser
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prolog3
     C********************************************************************
     C* MAIN PROGRAM
     c********************************************************************
     c                   eval      ActType   = ZhbGetVar('ACTTYPE')
     c                   eval      DptUser   = ZhbGetVar('DPTUSER')
     c                   eval      Session   = ZhbGetVar('Session')
     c                   eval      MenuName  = ZhbGetVar('MenuName')
     c                   if        ActType <> 'VIEW'
     c                   call      'CHKCGIKEY'
     c                   parm                    DptUser
     c                   parm                    Session
     c                   parm                    MenuName
     c                   if        Session = ' '
     c                   seton                                        lr
     c                   return
     c                   endif
     c                   if        ActType = 'ENTRY'
     C                   call      'CRTCGIKEY'
     C                   parm                    DptUser
     C                   parm                    Session
     c                   endif
     c                   else
     C                   exsr      initsr
     c                   exsr      ViewOnly
     c                   exsr      Endit
     c                   endif

     C                   exsr      initsr

     c                   callp     updhtmlvar('folder':blnk)
     c                   callp     updhtmlvar('MISDISABLED':Blnk)

     c                   if        ActType = 'UPDATE' or ActType = 'ENTRY'
     c                   exsr      AddUpdProj
     c                   endif

     c                   if        ActType = 'MAINT'
     c                   eval      Program = 'PMS PROJ MAINTENANCE'
     c                   callp     webcountr(dptuser:program)
     c                   exsr      UpdProjScreen
     c                   endif

     c                   if        ActType = ' '
     c                   eval      Program = 'PMS PROJ ENTRY'
     c                   callp     webcountr(dptuser:program)
     c                   exsr      NewProjScreen
     c                   endif

     c                   exsr      endit

     C********************************************************************
     C* Display Project Update Screen
     C********************************************************************
     C     UpdProjScreen begsr

     c                   callp     updhtmlvar('folder':
     c                                '<a href="'     +
     c                                '\\*REDACTED*\dept\promis\'        +
     c                                 %trim(ReqUser)                   +
     c                                 %trim(%editc(ReqID:'3')) + '">'  +
     c                                 '<img border="0" src='           +
     c                                 '"../lntimages/folder.gif"'      +
     c                                 'width="40" height="31">'        +
     c                                'Project Folder</a>')

     c                   callp     updhtmlvar('DptUser':DptUser)
     c                   callp     updhtmlvar('Session':Session)
     c                   callp     updhtmlvar('MenuName':MenuName)
     c                   callp     updhtmlvar('Type':'Maintenance')
     c                   callp     updhtmlvar('ProjID':
     c                                 ReqUser + ' - ' + %editc(ReqID:'3'))
     c                   callp     updHtmlVar('PMSMargin':%char(PMSMargin))

     c     DptUser       chain     PMSUSRPF

     c     ReqKey        chain(n)  pmsrqsl1
     c                   if        %found(pmsrqsl1) and
     c                              PDDEPT = '*NO DEPT*' and PDAUTH <>'A'
     c                   callp     updhtmlvar('DISABLED':'DISABLED')
     c                   callp     updhtmlvar('NoAuth':'(Read Only)')
     c                   else
     c                   callp     updhtmlvar('DISABLED':Blnk)
     c                   callp     updhtmlvar('NoAuth':Blnk)
     c                   endif

     c                   if        %found(PMSUSRPF) and
     c                             (PDDEPT = '*NO DEPT*' or PDDEPT = ' ')
     c                   callp     updhtmlvar('UserDept':Blnk)
     c                   callp     updhtmlvar('UserDeptT':'SELECT')
     c                   else
     c                   callp     updhtmlvar('UserDept':PDDEPT)
     c                   callp     updhtmlvar('UserDeptT':PDDEPT)
     c                   endif
     c                   callp     updHtmlVar('PMSMargin':%char(PMSMargin))
     c                   callp     wrtsection('top')

     c                   if        %found(PMSUSRPF) and PDAUTH = 'D' and
     c                             (PDDEPT <> '*NO DEPT*' or PDDEPT <> ' ')
     c     DptUser       setll     PMSAUTHPF
     c     DptUser       reade     PMSAUTHPF
     c                   dow       not %eof(PMSAUTHPF)
     c                   callp     updhtmlvar('UserDept':PMSDEPT)
     c                   callp     wrtsection('UserDept')
     c     DptUser       reade     PMSAUTHPF
     c                   enddo
     c                   endif

     c                   if        %found(PMSUSRPF) and PDAUTH = 'A' and
     c                             (PDDEPT <> '*NO DEPT*' or PDDEPT <> ' ')
     c                   read      pmsdeptpf
     c                   dow       not %eof(PMSDEPTPF)
     c                   callp     updhtmlvar('UserDept':PMSDEPT)
     c                   callp     wrtsection('UserDept')
     c                   read      pmsdeptpf
     c                   enddo
     c                   endif

     c                   if        %found(pmsrqsl1)
     c                   callp     updhtmlvar('ActType':'UPDATE')
     c                   callp     updhtmlvar('ReqUser':ReqUser)
     c                   callp     updhtmlvar('ReqID':@ReqID)
     c                   callp     updhtmlvar('ProjText':PMSREQTXT)
     c                   callp     updhtmlvar('Sts':PMSREQSTS)
     c                   callp     updhtmlvar('StsText':
     c                               StsTextArray(%lookup(
     c                                 PMSREQSTS:StsArray)))
     c                   callp     wrtsection('EndUserDept')
      *-----------------------------

     c                   for       i = 1 to StsElement
     c                   callp     UpdHtmlVar('Sts':StsArray(i))
     c                   callp     UpdHtmlVar('StsText':StsTextArray(i))
     c                   callp     wrtsection('StrSts')
     c                   endfor
      *-------------------------------

     c                   callp     updhtmlvar('PctComp':
     c                                 %editc(PMSPCTCMP:'3'))
     c                   callp     updhtmlvar('PctCompT':
     c                                  %editw(PMSPCTCMP:' 0 %'))
     c                   callp     updhtmlvar('FirstName':PMSREQFNM)
     c                   callp     updhtmlvar('LastName':PMSREQLNM)
     c                   move      PMSESTSDT     @RqsStrDate
     c                   move      PMSDUEDAT     @RqsEndDate
     c                   move      PMSESTCDT     @RqsCompDate
     c                   callp     updhtmlvar('StartMonth':StartMonth)
     c                   callp     updhtmlvar('StartMonthT':
     c                                       MonthArray(%int(StartMonth)))
     c                   callp     updhtmlvar('StartDay':StartDay)
     c                   callp     updhtmlvar('StartYear':StartYear)
     c                   callp     wrtsection('EndStrSts')
      *---------------------------

     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('StartYear':                      )
     c                             %editc(Year+i:'Z'))                          )
     c                   callp     wrtsection('StrYear')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('EndMonth':EndMonth)
     c                   callp     updhtmlvar('EndMonthT':
     c                                        MonthArray(%int(EndMonth)))
     c                   callp     updhtmlvar('EndDay':EndDay)
     c                   callp     updhtmlvar('EndYear':EndYear)
     c                   callp     wrtsection('EndStrYear')
      *---------------------------

     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('EndYear':%editc(Year+i:'Z'))
     c                   callp     wrtsection('EndYear')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('DEPT':PMSREQDPT)
     c                   callp     updhtmlvar('DEPTT':PMSREQDPT)
     c                   callp     wrtsection('Department')
      *---------------------------

     c                   for       i=1 to DeptElem
     c                   callp     updhtmlvar('DEPT':DeptArray(i))
     c                   callp     wrtsection('DeptSel')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('RqTypeT':PMSREQTYP)
     c                   callp     updhtmlvar('RqType':PMSREQTYP)
     c                   callp     wrtsection('EndDeptSel')
      *---------------------------

     c                   for       i=1 to RqTypeElem
     c                   callp     updhtmlvar('RqType':RqTypeArray(i))
     C                   if        PDDEPT <> 'MIS'
     c                   callp     updhtmlvar('MISDISABLED':'DISABLED')
     c                   endif
     c                   callp     wrtsection('TypeSel')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('Sponsor':PMSBUSOWN)
     c                   callp     updhtmlvar('Priority':PMSREQPRI)
     c                   callp     updhtmlvar('PriorityT':
     c                                    PriorityArray(%int(PMSREQPRI)))
     c                   callp     updhtmlvar('ProjSales':
     c                             %char(PMSPSALES))
     c                   callp     updhtmlvar('ActualSales':
     c                             %char(PMSASALES))
     c                   callp     updhtmlvar('ProjExpSav':
     c                             %char(PMSPEXPSV))
     c                   callp     updhtmlvar('ActualExpSav':
     c                             %char(PMSAEXPSV))
     c                   callp     updhtmlvar('ProjCaptal':
     c                             %char(PMSPCAPEX))
     c                   callp     updhtmlvar('ActualCaptal':
     c                             %char(PMSACAPEX))
     c                   callp     updhtmlvar('ProjExpens':
     c                             %char(PMSPEXPNS))
     c                   callp     updhtmlvar('ActualExpens':
     c                             %char(PMSAEXPNS))
     c                   callp     updhtmlvar('ProjManDays':
     c                             %char(PMSPMANPD))
     c                   callp     updhtmlvar('ActualManDays':
     c                             %char(PMSAMANPD))
     c                   callp     updhtmlvar('ActualBusVal':
     c                             %char(PMSABUSVL))
     c                   callp     updhtmlvar('Effort':PMSREQEFF)

      ***Bring in Project Description***
     c     ReqKey        CHAIN     pmsrqstxt3
     C                   IF        %FOUND(PMSRQSTXT3)
     c                   eval      ProjDesc = %trim(PMSTEXT)
     c     ReqKey        reade     PMSRQSTXT3
     c                   dow       not %EOF(PMSRQSTXT3)
     c                   eval      ProjDesc =
     c                             %TRIM(ProjDesc) + %trim(PMSTEXT)
     c     ReqKey        reade     PMSRQSTXT3
     c                   enddo
     C                   ENDIF
      ***replace double quotes with single quotes
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjDesc:Position:2)=x'7D'
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjDesc)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjDesc:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjDesc)
     c                   enddo
     c                   callp     updhtmlvar('ProjDesc':ProjDesc)

      ***Bring in Soft Benefits***
     c                   eval      FormType = '02'
     c     NotKey        chain(n)  pmsrqsnot1
     c                   if        %found(PMSRQSNOT1)
     c                   eval      SoftBen = %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   dow       not %EOF(PMSRQSNOT1)
     c                   eval      SoftBen =
     c                             %TRIM(SoftBen) + %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   enddo
     c                   endif
      ***replace double quotes with single quotes
     c                   eval      position = %scan(x'7F':SoftBen )
     c                   dow       Position <> 0
     c                   eval      %subst(SoftBen:Position:2)=x'7D'
     c                   eval      position = %scan(x'7F':SoftBen)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':SoftBen )
     c                   dow       Position <> 0
     c                   eval      %subst(SoftBen:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':SoftBen)
     c                   enddo
     c                   callp     updhtmlvar('SoftBen':SoftBen)
     c                   callp     wrtsection('EndTypeSel')

     c                   if        StsNoteYN = 'Y'
      ***Bring in Project Status Notes**
     c                   eval      FormType = '01'
     c     NotKey        chain(n)  pmsrqsnot1
     c                   if        %found(PMSRQSNOT1)
     c                   eval      ProjStsNot = %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   dow       not %EOF(PMSRQSNOT1)
     c                   eval      ProjStsNot =
     c                             %TRIM(ProjStsNot) + %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjStsNot:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjStsNot:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   enddo
     c                   endif
     c                   callp     updhtmlvar('ProjStsnot':ProjStsNot)
     c                   callp     wrtsection('ProjStsNotes')
     c                   endif

     c                   if        PMSREQEFF = 'H'
     c                   callp     updhtmlvar('EffortT':'High')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = 'M'
     c                   callp     updhtmlvar('EffortT':'Medium')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = 'L'
     c                   callp     updhtmlvar('EffortT':'Low')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = ' '
     c                   callp     updhtmlvar('EffortT':'Medium')
     c                   callp     updhtmlvar('Effort':'M')
     c                   endif

     c                   if        PMSMISARA = ' '
     c                   callp     updhtmlvar('MISArea':' ')
     c                   callp     updhtmlvar('MISAreaT':'SELECT')
     c                   else
     c                   callp     updhtmlvar('MISArea':PMSMISARA)
     c                   callp     updhtmlvar('MISAreaT':PMSMISARA)
     c                   endif
     c                   callp     wrtsection('EndProjStsNotes')

     c                   for       i = 1 to MISAreaElem
     c                   callp     updhtmlvar('MISArea':MISAreaArray(i))
     c                   callp     updhtmlvar('MISAreaT':MISAreaArray(i))
     c                   callp     wrtsection('StrMISArea')
     c                   endfor
     c                   callp     updhtmlvar('AldProjNum':PMSPRJNUM)
     c                   callp     updhtmlvar('MastProjID':PMSMSTPRJ)
     c                   move      PMSESTCDT     @RqsCompDate
     c                   callp     updhtmlvar('CompMonth':CompMonth)
     c                   callp     updhtmlvar('CompMonthT':
     c                               MonthArray(%int(CompMonth)))
     c                   callp     updhtmlvar('CompDay':CompDay)
     c                   callp     updhtmlvar('CompYear':CompYear)
     c                   callp     wrtsection('EndMISArea')
      *---------------------------
     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('CompYear':
     c                               %editc(Year+i:'Z'))
     c                   callp     wrtsection('CompYear')
     c                   endfor
     c                   callp     wrtsection('EndCompYear')

     c                   for       i = 1 to PgmrElem
     c     PgmrAKey      chain     PMSPGMAL1
     c                   if        not %found(PMSPGMAL1)
     c                   callp     updhtmlvar('Devs':PgmrArray(i))
     c                   callp     wrtsection('StrDevList')
     c                   endif
     c                   endfor
     c                   callp     wrtsection('EndDevList')

     c                   eval      i = 1
     c     ReqKey        setll     PMSPGMAL1
     c     ReqKey        reade     PMSPGMAL1
     c                   dow       not %eof
     c                   callp     updhtmlvar('DevAssign':PMSASSPGMR)
     c                   callp     wrtsection('DevAssign')
     c                   eval      i = i + 1
     c     ReqKey        reade     PMSPGMAL1
     c                   enddo
     c                   callp     wrtsection('EndDevAssign')
     c                   endif

     c                   endsr
     C********************************************************************
     C* Project VIEW ONLY  Screen
     C********************************************************************
     C     ViewOnly      begsr

     c                   eval      ReqUser   = ZhbGetVar('REQUSER')
     c                   eval      @ReqID = ZhbGetVar('REQID')
     c                   eval      ReqID = %int(%trim(@ReqID))

     c                   callp     updhtmlvar('folder':
     c                                '<a href="'     +
     c                                '\\*REDACTED*\dept\promis\'        +
     c                                 %trim(ReqUser)                   +
     c                                 %trim(%editc(ReqID:'3')) + '">'  +
     c                                 '<img border="0" src='           +
     c                                 '"../lntimages/folder.gif"'      +
     c                                 'width="40" height="31">'        +
     c                                'Project Folder</a>')

     c                   callp     updhtmlvar('Type':' ')
     c                   callp     updhtmlvar('ProjID':
     c                                 ReqUser + ' - ' + %editc(ReqID:'Z'))

     c     ReqKey        chain(n)  pmsrqsl1
     c                   callp     updhtmlvar('MISDISABLED':'DISABLED')
     c                   callp     updhtmlvar('DISABLED':'DISABLED')
     c                   callp     updhtmlvar('NoAuth':'(Read Only)')
     c                   callp     updhtmlvar('UserDept':Blnk)
     c                   callp     updhtmlvar('UserDeptT':'SELECT')
     c                   callp     updHtmlVar('PMSMargin':%char(PMSMargin))
     c                   callp     wrtsection('top')

     c                   callp     updhtmlvar('UserDept':'NONE')
     c                   callp     wrtsection('UserDept')

     c                   if        %found(pmsrqsl1)
     c                   callp     updhtmlvar('ActType':'VIEW ONLY')
     c                   callp     updhtmlvar('ReqUser':ReqUser)
     c                   callp     updhtmlvar('ReqID':@ReqID)
     c                   callp     updhtmlvar('ProjText':PMSREQTXT)
     c                   callp     updhtmlvar('Sts':PMSREQSTS)
     c                   callp     updhtmlvar('StsText':
     c                               StsTextArray(%lookup(
     c                                 PMSREQSTS:StsArray)))
     c                   callp     wrtsection('EndUserDept')
      *-----------------------------
     c                   callp     updhtmlvar('PctComp':
     c                                 %editc(PMSPCTCMP:'3'))
     c                   callp     updhtmlvar('PctCompT':
     c                                  %editw(PMSPCTCMP:' 0 %'))
     c                   callp     updhtmlvar('FirstName':PMSREQFNM)
     c                   callp     updhtmlvar('LastName':PMSREQLNM)
     c                   move      PMSESTSDT     @RqsStrDate
     c                   move      PMSDUEDAT     @RqsEndDate
     c                   move      PMSESTCDT     @RqsCompDate
     c                   callp     updhtmlvar('StartMonth':StartMonth)
     c                   callp     updhtmlvar('StartMonthT':
     c                                       MonthArray(%int(StartMonth)))
     c                   callp     updhtmlvar('StartDay':StartDay)
     c                   callp     updhtmlvar('StartYear':StartYear)
     c                   callp     wrtsection('EndStrSts')
     c                   callp     wrtsection('StrYear')
      *---------------------------
     c                   callp     updhtmlvar('EndMonth':EndMonth)
     c                   callp     updhtmlvar('EndMonthT':
     c                                        MonthArray(%int(EndMonth)))
     c                   callp     updhtmlvar('EndDay':EndDay)
     c                   callp     updhtmlvar('EndYear':EndYear)
     c                   callp     wrtsection('EndStrYear')
     c                   callp     wrtsection('EndYear')
      *---------------------------

     c                   callp     updhtmlvar('DEPT':PMSREQDPT)
     c                   callp     updhtmlvar('DEPTT':PMSREQDPT)
     c                   callp     wrtsection('Department')
     c                   callp     wrtsection('DeptSel')
      *---------------------------

     c                   callp     updhtmlvar('RqTypeT':PMSREQTYP)
     c                   callp     updhtmlvar('RqType':PMSREQTYP)
     c                   callp     wrtsection('EndDeptSel')
     c                   callp     wrtsection('TypeSel')
      *---------------------------

     c                   callp     updhtmlvar('Sponsor':PMSBUSOWN)
     c                   callp     updhtmlvar('Priority':PMSREQPRI)
     c                   callp     updhtmlvar('PriorityT':
     c                                    PriorityArray(%int(PMSREQPRI)))
     c                   callp     updhtmlvar('ProjSales':
     c                             %char(PMSPSALES))
     c                   callp     updhtmlvar('ActualSales':
     c                             %char(PMSASALES))
     c                   callp     updhtmlvar('ProjExpSav':
     c                             %char(PMSPEXPSV))
     c                   callp     updhtmlvar('ActualExpSav':
     c                             %char(PMSAEXPSV))
     c                   callp     updhtmlvar('ProjCaptal':
     c                             %char(PMSPCAPEX))
     c                   callp     updhtmlvar('ActualCaptal':
     c                             %char(PMSACAPEX))
     c                   callp     updhtmlvar('ProjExpens':
     c                             %char(PMSPEXPNS))
     c                   callp     updhtmlvar('ActualExpens':
     c                             %char(PMSAEXPNS))
     c                   callp     updhtmlvar('ProjManDays':
     c                             %char(PMSPMANPD))
     c                   callp     updhtmlvar('ActualManDays':
     c                             %char(PMSAMANPD))
     c                   callp     updhtmlvar('Effort':PMSREQEFF)

      ***Bring in Project Description***
     c     ReqKey        CHAIN     pmsrqstxt3
     C                   IF        %FOUND(PMSRQSTXT3)
     c                   eval      ProjDesc = %trim(PMSTEXT)
     c     ReqKey        reade     PMSRQSTXT3
     c                   dow       not %EOF(PMSRQSTXT3)
     c                   eval      ProjDesc =
     c                             %TRIM(ProjDesc) + %trim(PMSTEXT)
     c     ReqKey        reade     PMSRQSTXT3
     c                   enddo
     C                   ENDIF
      ***replace double quotes with single quotes
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjDesc:Position:2)=x'7D'
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjDesc)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjDesc:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjDesc)
     c                   enddo
     c                   callp     updhtmlvar('ProjDesc':ProjDesc)

      ***Bring in Soft Benefits***
     c                   eval      FormType = '02'
     c     NotKey        chain(n)  pmsrqsnot1
     c                   if        %found(PMSRQSNOT1)
     c                   eval      SoftBen = %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   dow       not %EOF(PMSRQSNOT1)
     c                   eval      SoftBen =
     c                             %TRIM(SoftBen) + %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   enddo
     c                   endif
      ***replace double quotes with single quotes
     c                   eval      position = %scan(x'7F':SoftBen )
     c                   dow       Position <> 0
     c                   eval      %subst(SoftBen:Position:2)=x'7D'
     c                   eval      position = %scan(x'7F':SoftBen)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':SoftBen )
     c                   dow       Position <> 0
     c                   eval      %subst(SoftBen:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':SoftBen)
     c                   enddo
     c                   callp     updhtmlvar('SoftBen':SoftBen)
     c                   callp     wrtsection('EndTypeSel')

      ***Bring in Project Status Notes**
     c                   eval      FormType = '01'
     c     NotKey        chain(n)  pmsrqsnot1
     c                   if        %found(PMSRQSNOT1)
     c                   eval      ProjStsNot = %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   dow       not %EOF(PMSRQSNOT1)
     c                   eval      ProjStsNot =
     c                             %TRIM(ProjStsNot) + %trim(PMSNOTES)
     c     NotKey        reade     PMSRQSNOT1
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjStsNot:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   enddo
      ***For proper html display replace CR/LF with \n
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjStsNot:Position:2)='\n'
     c                   eval      position = %scan(x'0D25':ProjStsNot)
     c                   enddo
     c                   endif
     c                   callp     updhtmlvar('ProjStsnot':ProjStsNot)
     c                   callp     wrtsection('ProjStsNotes')

     c                   if        PMSREQEFF = 'H'
     c                   callp     updhtmlvar('EffortT':'High')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = 'M'
     c                   callp     updhtmlvar('EffortT':'Medium')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = 'L'
     c                   callp     updhtmlvar('EffortT':'Low')
     c                   callp     updhtmlvar('Effort':PMSREQEFF)
     c                   endif
     c                   if        PMSREQEFF = ' '
     c                   callp     updhtmlvar('EffortT':'Medium')
     c                   callp     updhtmlvar('Effort':'M')
     c                   endif

     c                   if        PMSMISARA = ' '
     c                   callp     updhtmlvar('MISArea':' ')
     c                   callp     updhtmlvar('MISAreaT':'SELECT')
     c                   else
     c                   callp     updhtmlvar('MISArea':PMSMISARA)
     c                   callp     updhtmlvar('MISAreaT':PMSMISARA)
     c                   endif
     c                   callp     wrtsection('EndProjStsNotes')
     c                   callp     wrtsection('StrMISArea')

     c                   callp     updhtmlvar('AldProjNum':PMSPRJNUM)
     c                   callp     updhtmlvar('MastProjID':PMSMSTPRJ)
     c                   move      PMSESTCDT     @RqsCompDate
     c                   callp     updhtmlvar('CompMonth':CompMonth)
     c                   callp     updhtmlvar('CompMonthT':
     c                               MonthArray(%int(CompMonth)))
     c                   callp     updhtmlvar('CompDay':CompDay)
     c                   callp     updhtmlvar('CompYear':CompYear)
     c                   callp     wrtsection('EndMISArea')
     c                   callp     wrtsection('EndCompYear')
      *---------------------------
     c                   callp     updhtmlvar('Devs':' ')
     c                   callp     wrtsection('StrDevList')
     c                   callp     wrtsection('EndDevList')

     c                   eval      i = 1
     c     ReqKey        setll     PMSPGMAL1
     c     ReqKey        reade     PMSPGMAL1
     c                   dow       not %eof
     c                   callp     updhtmlvar('DevAssign':PMSASSPGMR)
     c                   callp     wrtsection('DevAssign')
     c                   eval      i = i + 1
     c     ReqKey        reade     PMSPGMAL1
     c                   enddo
     c                   callp     wrtsection('EndDevAssign')
     c                   endif

     c                   endsr
     C********************************************************************
     C* Display New Entry Screen
     C********************************************************************
     C     NewProjScreen begsr

     c                   eval      ActType = 'ENTRY'
     c                   callp     updhtmlvar('TYPE':ActType)
     c                   callp     updhtmlvar('DptUser':DptUser)
     c                   callp     updhtmlvar('Session':Session)
     c                   callp     updhtmlvar('MenuName':MenuName)
     c                   callp     updhtmlvar('NoAuth':Blnk)
     c                   callp     updhtmlvar('ProjID':
     c                                 'Will be determined on submission')

     c     DptUser       chain     PMSUSRPF
     c                   if        %found(PMSUSRPF)
     c                   callp     updhtmlvar('UserDept':PDDEPT)
     c                   callp     updhtmlvar('UserDeptT':PDDEPT)

     c                   if        PDDEPT = '*NO DEPT*' and PDAUTH <>'A'
     c                   callp     updhtmlvar('DISABLED':DISABLED)
     c                   else
     c                   callp     updhtmlvar('DISABLED':Blnk)
     c                   endif

     c                   endif
     c                   callp     updHtmlVar('PMSMargin':%char(PMSMargin))
     c                   callp     wrtsection('top')

     c                   if        %found(PMSUSRPF) and PDAUTH = 'D' and
     c                             (PDDEPT <> '*NO DEPT*' or PDDEPT <> ' ')
     c     DptUser       setll     PMSAUTHPF
     c     DptUser       reade     PMSAUTHPF
     c                   dow       not %eof(PMSAUTHPF)
     c                   callp     updhtmlvar('UserDept':PMSDEPT)
     c                   callp     wrtsection('UserDept')
     c     DptUser       reade     PMSAUTHPF
     c                   enddo
     c                   endif

     c                   if        %found(PMSUSRPF) and PDAUTH = 'A' and
     c                             (PDDEPT <> '*NO DEPT*' or PDDEPT <> ' ')
     c                   read      pmsdeptpf
     c                   dow       not %eof(PMSDEPTPF)
     c                   callp     updhtmlvar('UserDept':PMSDEPT)
     c                   callp     wrtsection('UserDept')
     c                   read      pmsdeptpf
     c                   enddo
     c                   endif

     c                   if        %found(PMSUSRPF) and
     c                             (PDDEPT = '*NO DEPT*' or PDDEPT = ' ')
     c     DptUser       reade     PMSAUTHPF
     c                   dow       not %eof(PMSAUTHPF)
     c                   callp     updhtmlvar('UserDept':PMSDEPT)
     c                   callp     wrtsection('UserDept')
     c     DptUser       reade     PMSAUTHPF
     c                   enddo
     c                   endif

     c                   callp     updhtmlvar('DISABLED':Blnk)
     c                   callp     updhtmlvar('ActType':ActType)
     c                   callp     updhtmlvar('ReqUser':dptUser)
     c                   callp     updhtmlvar('ReqID':Blnk)
     c                   callp     updhtmlvar('ProjText':Blnk)
     c                   callp     updhtmlvar('Type':ActType)
     c                   callp     UpdHtmlVar('Sts':' ')
     c                   callp     UpdHtmlVar('StsText':'SELECT')
     c                   callp     wrtsection('EndUserDept')

     c                   for       i = 1 to StsElement
     c                   callp     UpdHtmlVar('Sts':StsArray(i))
     c                   callp     UpdHtmlVar('StsText':StsTextArray(i))
     c                   callp     wrtsection('StrSts')
     c                   endfor
      *-------------------------------

     c                   callp     updhtmlvar('PctComp':'000')
     c                   callp     updhtmlvar('PctCompT':'0%')
     c                   callp     updhtmlvar('FirstName':blnk)
     c                   callp     updhtmlvar('LastName':blnk)
     c                   callp     updhtmlvar('StartMonth':@MonthNow)
     c                   callp     updhtmlvar('StartMonthT':
     c                                        MonthArray(#MonthNow))
     c                   callp     updhtmlvar('StartDay':@DayNow)
     c                   callp     updhtmlvar('StartDay':@DayNow)
     c                   callp     updhtmlvar('StartYear':%char(Year))
     C                   CALLP     wrtsection('EndStrSts')
      *---------------------------

     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('StartYear':
     c                             %editc(Year+i:'Z'))
     c                   callp     wrtsection('StrYear')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('EndMonth':@MonthNow)
     c                   callp     updhtmlvar('EndMonthT':
     c                                        MonthArray(#MonthNow))
     c                   callp     updhtmlvar('EndDay':@DayNow)
     c                   callp     updhtmlvar('EndYear':%char(Year))
     c                   callp     wrtsection('EndStrYear')
      *---------------------------
     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('EndYear':
     c                             %editc(Year+i:'Z'))
     c                   callp     wrtsection('EndYear')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('DEPT':Blnk)
     c                   callp     updhtmlvar('DEPTT':'SELECT')
     c                   callp     wrtsection('Department')
      *---------------------------

     c                   for       i=1 to DeptElem
     c                   callp     updhtmlvar('DEPT':DeptArray(i))
     c                   callp     wrtsection('DeptSel')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('RqType':Blnk)
     c                   callp     updhtmlvar('RqTypeT':'SELECT')
     c                   callp     wrtsection('EndDeptSel')
      *---------------------------

     c                   for       i=1 to RqTypeElem
     c                   callp     updhtmlvar('RqType':RqTypeArray(i))
     C                   if        PDDEPT <> 'MIS'
     c                   callp     updhtmlvar('MISDISABLED':'DISABLED')
     c                   endif
     c                   callp     wrtsection('TypeSel')
     c                   endfor
      *---------------------------

     c                   callp     updhtmlvar('Sponsor':Sponsor)
     c                   callp     updhtmlvar('Priority':'2')
     c                   callp     updhtmlvar('PriorityT':PriorityArray(2))
     c                   callp     updhtmlvar('ProjSales':'0')
     c                   callp     updhtmlvar('ActualSales':'0')
     c                   callp     updhtmlvar('ProjExpSav':'0')
     c                   callp     updhtmlvar('ActualExpSav':'0')
     c                   callp     updhtmlvar('ProjCaptal':'0')
     c                   callp     updhtmlvar('ActualCaptal':'0')
     c                   callp     updhtmlvar('ProjExpens':'0')
     c                   callp     updhtmlvar('ActualExpens':'0')
     c                   callp     updhtmlvar('ProjManDays':'0')
     c                   callp     updhtmlvar('ActualManDays':'0')
     c                   callp     updhtmlvar('ProjDesc':Blnk)
     c                   callp     updhtmlvar('SoftBen':Blnk)
     c                   callp     wrtsection('EndTypeSel')

     c                   callp     updhtmlvar('ProjStsNot':Blnk)
     c                   callp     wrtsection('ProjStsNotes')

     c                   callp     updhtmlvar('MISArea':' ')
     c                   callp     updhtmlvar('MISAreaT':'SELECT')
     c                   callp     updhtmlvar('Effort':'M')
     c                   callp     updhtmlvar('EffortT':'Medium')
     c                   callp     wrtsection('EndProjStsNotes')
      *---------------------------

     c                   for       i = 1 to MISAreaElem
     c                   callp     updhtmlvar('MISArea':MISAreaArray(i))
     c                   callp     wrtsection('StrMISArea')
     c                   endfor

     c                   callp     updhtmlvar('MastProjID':Blnk)
     c                   callp     updhtmlvar('AldProjNum':Blnk)
     c                   callp     updhtmlvar('CompMonth':@MonthNow)
     c                   callp     updhtmlvar('CompMonthT':
     c                                        MonthArray(#MonthNow))
     c                   callp     updhtmlvar('CompDay':@DayNow)
     c                   callp     updhtmlvar('CompYear':%char(Year))
     c                   callp     wrtsection('EndMISArea')
      *---------------------------
     c                   for       i = 0 to 7
     c                   callp     updhtmlvar('CompYear':
     c                               %editc(Year+i:'Z'))
     c                   callp     wrtsection('CompYear')
     c                   endfor
     c                   callp     wrtsection('EndCompYear')

     c                   for       i = 1 to PgmrElem
     c                   callp     updhtmlvar('Devs':PgmrArray(i))
     c                   callp     wrtsection('StrDevList')
     c                   endfor

     c                   callp     wrtsection('EndDevList')
     c                   callp     wrtsection('EndDevAssign')

     c                   endsr
     C********************************************************************
     C* Get Incoming Variables
     C********************************************************************
     C     $input        begsr

     c                   eval      ReqUser   = ZhbGetVar('REQUSER')
     c                   eval      UserDpt   = ZhbGetVar('USERDPT')
     c                   eval      StsNoteYN = ZhbGetVar('StsNoteYN')

     c                   if        ActType = 'MAINT' or ActType ='UPDATE'
     c                   eval      @ReqID = ZhbGetVar('REQID')
     c                   eval      ReqID    = %int(@ReqID)
     c                   endif

     c                   if        ActType = 'UPDATE'
     c                   eval      Status    = ZhbGetVar('Status')
     c                   eval      PctComp = %int(
     c                                 ZhbGetVar('PctComp'))
     c                   endif

     c                   if        ActType = 'UPDATE' or ActType = 'ENTRY'
     c                   eval      Status    = ZhbGetVar('Status')
     c                   eval      PctComp = %int(
     c                                 ZhbGetVar('PctComp'))
     c                   eval      ProjText  = ZhbGetVar('ProjText')
      ******Replace DOUBLE QUOTES with SINGLE QUOTES*******
     c                   eval      position = %scan(x'7F':ProjText)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjText:Position:1)=x'7D'
     c                   eval      position = %scan(x'7F':ProjText)
     c                   enddo

     c                   eval      FirstName = ZhbGetVar('FirstName')
     c                   eval      LastName  = ZhbGetVar('LastName')
     c                   eval      StartMonth= ZhbGetVar('StartMonth')
     c                   eval      StartDay  = ZhbGetVar('StartDay')
     c                   eval      StartYear = ZhbGetVar('StartYear')
     c                   eval      EndMonth  = ZhbGetVar('EndMonth')
     c                   eval      EndDay    = ZhbGetVar('EndDay')
     c                   eval      EndYear   = ZhbGetVar('EndYear')
     c                   eval      Department= ZhbGetVar('Department')
     c                   eval      RequestType= ZhbGetVar('RequestType')
     c                   eval      Sponsor   = ZhbGetVar('Sponsor')
     c                   eval      Priority  = ZhbGetVar('Priority')

     c                   eval      @ProjSales = ZhbGetVar('ProjSales')
     c                   eval      length= %len(%trim(@ProjSales))
     c                   eval      ProjSales =
     C                                  %int(%subst(@ProjSales:1:length))
     c                   eval      @ActualSales = ZhbGetVar('ActualSales')
     c                   eval      length= %len(%trim(@ActualSales))
     c                   eval      ActualSales =
     C                                  %int(%subst(@ActualSales:1:length))

     c                   eval      @ProjExpSav= ZhbGetVar('ProjExpSav')
     c                   eval      length= %len(%trim(@ProjExpSav))
     c                   eval      ProjExpSav =
     C                                  %int(%subst(@ProjExpSav:1:length))
     c                   eval      @ActualExpSav= ZhbGetVar('ActualExpSav')
     c                   eval      length= %len(%trim(@ActualExpSav))
     c                   eval      ActualExpSav =
     C                                  %int(%subst(@ActualExpSav:1:length))

     c                   eval      @ProjBusVal= ZhbGetVar('ProjBusVal')
     c                   eval      length= %len(%trim(@ProjBusVal))
     c                   eval      ProjBusVal =
     C                                  %int(%subst(@ProjBusVal:1:length))
     c                   eval      @ActualBusVal= ZhbGetVar('ActualBusVal')
     c                   eval      length= %len(%trim(@ActualBusVal))
     c                   eval      ActualBusVal =
     C                                  %int(%subst(@ActualBusVal:1:length))

     c                   eval      @ProjExpens= ZhbGetVar('ProjExpens')
     c                   eval      length= %len(%trim(@ProjExpens))
     c                   eval      ProjExpens =
     C                                  %int(%subst(@ProjExpens:1:length))
     c                   eval      @ActualExpens= ZhbGetVar('ActualExpens')
     c                   eval      length= %len(%trim(@ActualExpens))
     c                   eval      ActualExpens =
     C                                  %int(%subst(@ActualExpens:1:length))

     c                   eval      @ProjCaptal= ZhbGetVar('ProjCaptal')
     c                   eval      length= %len(%trim(@ProjCaptal))
     c                   eval      ProjCaptal =
     c                                  %int(%subst(@ProjCaptal:1:length))
     c                   eval      @ActualCaptal= ZhbGetVar('ActualCaptal')
     c                   eval      length= %len(%trim(@ActualCaptal))
     c                   eval      ActualCaptal =
     c                                  %int(%subst(@ActualCaptal:1:length))

     c                   eval      @ProjManDays   = ZhbGetVar('ProjManDays')
     c                   eval      length= %len(%trim(@ProjManDays))
     c                   eval      ProjMandays =
     C                                  %int(%subst(@ProjManDays:1:length))
     c                   eval      @ActualManDays = ZhbGetVar('ActualManDays')
     c                   eval      length= %len(%trim(@ActualManDays))
     c                   eval      ActualMandays =
     C                                  %int(%subst(@ActualManDays:1:length))

     c                   eval      ProjDesc  = ZhbGetVar('ProjDesc')
      ******Replace DOUBLE QUOTES with SINGLE QUOTES*******
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjDesc:Position:1)=x'7D'
     c                   eval      position = %scan(x'7F':ProjDesc)
     c                   enddo

     c                   eval      SoftBen   = ZhbGetVar('SoftBen')
      ******Replace DOUBLE QUOTES with SINGLE QUOTES*******
     c                   eval      position = %scan(x'7F':SoftBen)
     c                   dow       Position <> 0
     c                   eval      %subst(SoftBen:Position:1)=x'7D'
     c                   eval      position = %scan(x'7F':SoftBen)
     c                   enddo

     c                   eval      ProjStsNot= ZhbGetVar('ProjStsNot')
      ******Replace DOUBLE QUOTES with SINGLE QUOTES*******
     c                   eval      position = %scan(x'7F':ProjStsNot)
     c                   dow       Position <> 0
     c                   eval      %subst(ProjStsNot:Position:1)=x'7D'
     c                   eval      position = %scan(x'7F':ProjStsNot)
     c                   enddo

     c                   eval      Effort    = ZhbGetVar('Effort')
     c                   eval      MISArea= ZhbGetVar('NewMISArea')
     c                   if        MISArea = ' '
     c                   eval      MISArea   = ZhbGetVar('MISArea')
     c                   endif
     c                   eval      AldProjNum= ZhbGetVar('AldProjNum')
     c                   eval      MastProjID= ZhbGetVar('MastProjID')
     c                   eval      CompMonth = ZhbGetVar('CompMonth')
     c                   eval      CompDay   = ZhbGetVar('CompDay')
     c                   eval      Compyear  = ZhbGetVar('CompYear')

     c                   eval      PgmrElem = ZhbGetVarCnt('DevAssign')
     c                   move      *hival        PgmrArray
     c                   for       i = 1 to PgmrElem
     c                   eval      PgmrArray(i) = ZhbGetVar('DevAssign':i)
     c                   endfor
     c                   sorta     PgmrArray
     c                   endif

     c     EndInput      endsr
     C********************************************************************
     C* Add/Upd Project  **Data was validated on submit, add or update now
     C********************************************************************
     C     AddUpdProj    begsr

     c                   if        PctComp = 100 or Status = 'CMP'
     c                   eval      PctComp = 100
     c                   eval      Status  = 'CMP'
     C/EXEC SQL
     C+ UPDATE PMSTSK
     C+    SET TSKREQSTS = 'CMP', TSKPCTCMP = 100 WHERE
     C+       TSKREQUSR = :ReqUser and TSKREQID = :ReqID
     C/END-EXEC
     c                   endif

      ****ADD NEW PROJECT*************
     c                   if        ActType = 'ENTRY'
     c                   move      @RqsStrDate   @RqsStrDateL
     c                   move      @RqsEndDate   @RqsEndDateL
     c                   move      @RqsCompDate  @RqsCompDateL
     C/EXEC SQL
     C+ SELECT (max(PMSREQID) + 1)
     C+   INTO :ReqID
     C+    FROM pmsrqs
     C+     WHERE PMSREQUSR = :ReqUser
     C/END-EXEC

     C/EXEC SQL
     C+ INSERT INTO PMSRQS (PMSUSRDPT, PMSREQUSR, PMSREQID,
     C+ PMSREQTXT, PMSREQSTS, PMSPCTCMP, PMSREQFNM, PMSREQLNM, PMSESTSDT,
     C+ PMSPGMDAT, PMSESTCDT, PMSDUEDAT, PMSREQDPT, PMSREQTYP, PMSBUSOWN,
     C+ PMSREQPRI, PMSPSALES, PMSASALES, PMSPEXPSV, PMSAEXPSV, PMSPEXPNS,
     C+ PMSAEXPNS, PMSPCAPEX, PMSACAPEX, PMSPMANPD, PMSAMANPD, PMSREQEFF,
     C+ PMSMISARA, PMSPRJNUM, PMSMSTPRJ, PMSPBUSVL) VALUES(:UserDpt,
     C+ :ReqUser, :ReqID, :ProjText, :Status, :PctComp, :FirstName,
     C+ :LastName, :@RqsStrDateL, :@RqsStrDateL, :@RqsEndDateL,
     C+ :@RqsEndDateL, :Department, :RequestType, :Sponsor, :Priority,
     C+ :ProjSales, :ActualSales, :ProjExpSav, :ActualExpSav,
     C+ :ProjExpens, :ActualExpens, :ProjCaptal, :ActualCaptal,
     C+ :ProjManDays, :ActualManDays, :Effort, :MISArea, :AldProjNum,
     C+ :MastProjID, :ProjBusVal)
     C/END-EXEC

     c                   for       i = 1 to PgmrElem
     c                   eval      Programmer = PgmrArray(i)
     C/EXEC SQL
     C+ INSERT INTO PMSPGMA (PMSREQUSR, PMSREQID, PMSASSPGMR)
     C+ VALUES(:ReqUser, :ReqID, :Programmer)
     C/END-EXEC
     c                   endfor

      ***Write  PMSRQSTXT (Project Description)
     c                   eval      i=1
     c                   eval      PMSFTYPE  = '01'
     c                   eval      PMSTXTUSR = ReqUser
     c                   eval      PMSTREQID = ReqID
     c                   eval      PMSTREQLN = 1
     c                   eval      TextLength  = %len(%trim(ProjDesc))
     c                   dou       i > TextLength
     c                   eval      PMSTEXT = %subst(ProjDesc:i:TextIndex)
     c                   write     txt
     c                   eval      PMSTREQLN = PMSTREQLN + 1
     c                   eval      i = i + TextIndex
     c                   enddo
      ***write  PMSRQSNOT (SOFT BENEFITS)
     c                   eval      i=1
     c                   eval      PMSNOTUSR = ReqUser
     c                   eval      PMSNREQID = ReqID
     c                   eval      PMSFTYPE  = '02'
     c                   eval      PMSNOTLIN = 1
     c                   eval      TextLength  = %len(%trim(SoftBen))
     c                   dou       i > TextLength
     c                   eval      PMSNOTES = %subst(SoftBen:i:TextIndex)
     c                   write     note
     c                   eval      PMSNOTLIN = PMSNOTLIN + 1
     c                   eval      i = i + TextIndex
     c                   enddo
      ***write  PMSRQSNOT (PROJECT STATUS NOTES)
     c                   eval      i=1
     c                   eval      PMSNOTUSR = ReqUser
     c                   eval      PMSNREQID = ReqID
     c                   eval      PMSFTYPE  = '01'
     c                   eval      PMSNOTLIN = 1
     c                   eval      TextLength  = %len(%trim(ProjStsnot))
     c                   dou       i > TextLength
     c                   eval      PMSNOTES = %subst(ProjStsNot:i:TextIndex)
     c                   write     note
     c                   eval      PMSNOTLIN = PMSNOTLIN + 1
     c                   eval      i = i + TextIndex
     c                   enddo
     c                   endif



      ****UPDATE EXISTING PROJECT****
     c                   if        ActType = 'UPDATE'
     c                   move      @RqsStrDate   @RqsStrDateL
     c                   move      @RqsEndDate   @RqsEndDateL
     c                   move      @RqsCompDate  @RqsCompDateL
     C/EXEC SQL
     C+ DELETE FROM PMSPGMA WHERE PMSREQUSR = :ReqUser and
     C+ PMSREQID = :ReqID
     C/END-EXEC

     C/EXEC SQL
     C+ DELETE FROM PMSRQSTXT WHERE PMSTXTUSR = :ReqUser and
     C+ PMSTREQID = :ReqID
     C/END-EXEC

     C/EXEC SQL
     C+ DELETE FROM PMSRQSNOT WHERE PMSNOTUSR = :ReqUser and
     C+ PMSNREQID = :ReqID
     C/END-EXEC

     C/EXEC SQL
     C+ UPDATE PMSRQS SET PMSUSRDPT = :UserDpt, PMSREQDPT =
     C+ :Department, PMSREQTXT = :ProjText, PMSREQPRI = :Priority,
     C+ PMSREQTYP = :RequestType, PMSREQSTS = :Status, PMSPRJNUM =
     C+ :AldProjNum, PMSREQEFF = :Effort, PMSESTSDT = :@RqsStrDateL,
     C+ PMSESTCDT = :@RqsCompDateL, PMSDUEDAT = :@RqsEndDateL, PMSMSTPRJ
     C+ = :MastProjID, PMSREQLNM = :LastName, PMSREQFNM = :FirstName,
     C+ PMSPSALES = :ProjSales, PMSASALES = :ActualSales, PMSPEXPSV =
     C+ :ProjExpSav, PMSAEXPSV = :ActualExpSav, PMSPEXPNS = :ProjExpens,
     C+ PMSAEXPNS = :ActualExpens, PMSPCAPEX = :ProjCaptal, PMSACAPEX =
     C+ :ActualCaptal, PMSPMANPD = :ProjManDays, PMSAMANPD =
     C+ :ActualManDays, PMSBUSOWN = :Sponsor, PMSMISARA = :MISArea,
     C+ PMSPCTCMP = :PctComp, PMSPBUSVL = :ProjBusVal, PMSABUSVL =
     C+ :ActualBusVal WHERE PMSREQUSR = :ReqUser and PMSREQID = :ReqID
     C/END-EXEC

      ***Update PMSRQSTXT
     c                   eval      i=1
     c                   eval      PMSFTYPE  = '01'
     c                   eval      PMSTXTUSR = ReqUser
     c                   eval      PMSTREQID = ReqID
     c                   eval      PMSTREQLN = 1
     c                   eval      TextLength  = %len(%trim(ProjDesc))
     c                   dou       i > TextLength
     c                   eval      PMSTEXT = %subst(ProjDesc:i:TextIndex)
     c                   write     txt
     c                   eval      PMSTREQLN = PMSTREQLN + 1
     c                   eval      i = i + TextIndex
     c                   enddo

      ***Update PMSRQSNOT (SOFT BENEFITS)
     c                   eval      i=1
     c                   eval      PMSNOTUSR = ReqUser
     c                   eval      PMSNREQID = ReqID
     c                   eval      PMSNOTLIN = 1
     c                   eval      PMSFTYPE  = '02'
     c                   eval      TextLength  = %len(%trim(SoftBen))
     c                   doW       i < TextLength
     c                   eval      PMSNOTES = %subst(SoftBen:i:TextIndex)
     c                   write     note
     c                   eval      PMSNOTLIN = PMSNOTLIN + 1
     c                   eval      i = i + TextIndex
     c                   enddo
      ***Update PMSRQSNOT (PROJECT STATUS NOTES)
     c                   eval      i=1
     c                   eval      PMSNOTUSR = ReqUser
     c                   eval      PMSNREQID = ReqID
     c                   eval      PMSNOTLIN = 1
     c                   eval      PMSFTYPE  = '01'
     c                   eval      TextLength  = %len(%trim(ProjStsnot))
     c                   doW       i < TextLength
     c                   eval      PMSNOTES = %subst(ProjStsNot:i:TextIndex)
     c                   write     note
     c                   eval      PMSNOTLIN = PMSNOTLIN + 1
     c                   eval      i = i + TextIndex
     c                   enddo

     c                   for       i = 1 to PgmrElem
     c                   eval      Programmer = PgmrArray(i)
     C/EXEC SQL
     C+ INSERT INTO PMSPGMA (PMSREQUSR, PMSREQID, PMSASSPGMR)
     C+ VALUES(:ReqUser, :ReqID, :Programmer)
     C/END-EXEC
     c                   endfor
     c                   endif

     c                   exsr      Confirmation

     c                   endsr
     C********************************************************************
     C* Display Screen
     C********************************************************************
     C     Confirmation  begsr
     c                   callp     updhtmlvar('Session':Session)
     c                   callp     updhtmlvar('MenuName':MenuName)
     c                   if        ActType = 'ENTRY'
     c                   callp     updhtmlvar('GoBack':MenuName)
     c                   endif
     c                   if        ActType = 'UPDATE'
     c                   callp     updhtmlvar('GoBack':
     c                             'javascript:window.history.go(-2)')
     c                   endif

     c                   callp     updhtmlvar('folder':
     c                                '<a href="'     +
     c                                '\\*REDACTED*\dept\promis\'        +
     c                                 %trim(ReqUser)                   +
     c                                 %trim(%editc(ReqID:'3')) + '">'  +
     c                                 '<img border="0" src='           +
     c                                 '"../lntimages/folder.gif"'      +
     c                                 'width="40" height="31">'        +
     c                                'Project Folder</a>')

     c                   eval      Proju = ReqUser + %editc(ReqID:'3')
     c                   callp     updhtmlvar('Proju':Proju)

     c                   callp     updhtmlvar('YEAR':StartYear)
     c                   callp     updhtmlvar('USERDPT':UserDpt)
     c                   callp     updhtmlvar('DptUser':DptUser)
     c
     c                   callp     updhtmlvar('ProjID':
     c                              ReqUser + ' - ' + %char(ReqID))
     c                   callp     updhtmlvar('UserDpt':UserDpt)
     c                   callp     updhtmlvar('ProjText':ProjText)
     c                   callp     updhtmlvar('Status':
     c                             StsTextArray(%lookup(
     c                               Status:StsArray)))
     c                   callp     updhtmlvar('PctComp':
     c                                        %editw(PctComp:' 0 %'))
     c                   callp     updhtmlvar('FirstName':FirstName)
     c                   callp     updhtmlvar('LastName':LastName)
     c                   callp     updhtmlvar('StartDate':@RqsStrDate)
     c                   callp     updhtmlvar('EndDate':@RqsEndDate)
     c                   callp     updhtmlvar('Department':Department)
     c                   callp     updhtmlvar('ReqType':RequestType)
     c                   callp     updhtmlvar('Sponsor':Sponsor)
     c                   callp     updhtmlvar('Priority':
     c                                       PriorityArray(%int(Priority)))
     c                   callp     updhtmlvar('ProjSales':
     c                                        %editc(ProjSales:'J'))
     c                   callp     updhtmlvar('ActualSales':
     c                                        %editc(ActualSales:'J'))
     c                   callp     updhtmlvar('ProjExpSav':
     c                                        %editc(ProjExpSav:'J'))
     c                   callp     updhtmlvar('ActualExpSav':
     c                                        %editc(ActualExpSav:'J'))
     c                   callp     updhtmlvar('ProjCaptal':
     c                                        %editc(ProjCaptal:'J'))
     c                   callp     updhtmlvar('ActualCaptal':
     c                                        %editc(ActualCaptal:'J'))
     c                   callp     updhtmlvar('ProjExpens':
     c                                        %editc(ProjExpens:'J'))
     c                   callp     updhtmlvar('ActualExpens':
     c                                        %editc(ActualExpens:'J'))
     c                   callp     updhtmlvar('ProjBusVal':
     c                                        %editc(ProjBusVal:'J'))
     c                   callp     updhtmlvar('ActualBusVal':
     c                                        %editc(ActualBusVal:'J'))
     c                   callp     updhtmlvar('ProjManDays':
     c                                        %editc(ProjManDays:'J'))
     c                   callp     updhtmlvar('ActualManDays':
     c                                        %editc(ActualManDays:'J'))
     c                   callp     updhtmlvar('ProjDesc':ProjDesc)
     c                   callp     updhtmlvar('SoftBen':SoftBen)
     c                   callp     updhtmlvar('ProjStsNot':ProjStsNot)

     c                   if        Effort ='H'
     c                   callp     updhtmlvar('Effort':'High')
     c                   endif
     c                   if        Effort ='M'
     c                   callp     updhtmlvar('Effort':'Medium')
     c                   endif
     c                   if        Effort ='L'
     c                   callp     updhtmlvar('Effort':'Low')
     c                   endif
     c                   callp     updhtmlvar('MISArea':MISArea)
     c                   callp     updhtmlvar('AldProjNum':AldProjNum)
     c                   callp     updhtmlvar('MastProjID':MastProjID)
     c                   callp     updhtmlvar('AldProjNum':AldProjNum)
     c                   callp     updhtmlvar('CompDate':@RqsCompDate)
     c                   callp     wrtsection('CONFIRM')

     c                   for       i = 1 to PgmrElem
     c                   callp     updhtmlvar('DevAssign':PgmrArray(i))
     c                   callp     wrtsection('ConfirmDev')
     c                   endfor
     c                   callp     wrtsection('EndConfirmDev')

     c                   endsr
     C********************************************************************
     C* Initialization
     C********************************************************************
     C     initsr        begsr

     c     *dtaara       define    PMSMARGIN     PMSMARGIN         3 3
     c                   in        PMSMARGIN

     c                   open      pmsrqsl1
     c                   open      pmsrqstxt3
     c                   open      pmsrqsnot1
     c                   open      PMSPGMAL1
     c                   open      PMSUSRPF
     c                   open      PMSDEPTPF
     c                   open      PMSAUTHPF

     c                   exsr      RtvEnvVar

      *-------------------------------------------------------------------

     c     ReqKey        Klist
     c                   Kfld                    ReqUser
     c                   Kfld                    ReqID
     c     NotKey        Klist
     c                   Kfld                    ReqUser
     c                   Kfld                    ReqID
     c                   kfld                    FormType          2
     c
     c     PgmrAKey      klist
     c                   Kfld                    ReqUser
     c                   Kfld                    ReqID
     c                   kfld                    PgmrArray(i)

     C                   time                    timedata1
     C                   move      timedata1     work_iso
     c                   move      Work_ISO      @WRKISO
     C                   move      work_iso      YMD               8 0
     c                   movel     YMD           Year              4 0
     C                   time                    TIME              6 0

     c                   exsr      $Input

     c     DptUser       chain     PMSUSRPF
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETSTS CURSOR FOR
     C+ SELECT DISTINCT PMSSTS, PMSDESC FROM PMSSTSPF
     C+ ORDER BY PMSSTS
     C/END-EXEC
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETDEPT CURSOR FOR
     C+ SELECT DISTINCT PMSREQDPT FROM PMSRQS
     C+ WHERE PMSREQDPT <> ' '
     C+ ORDER BY PMSREQDPT
     C/END-EXEC
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETUSERDEPT CURSOR FOR
     C+ SELECT DISTINCT PDDEPT FROM PMSUSRPF
     C+ WHERE PDDEPT <> ' ' and PDDEPT <> '*NO DEPT*'
     C+ ORDER BY PDDEPT
     C/END-EXEC
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETPGMR CURSOR FOR
     C+ SELECT DISTINCT PMSPERSON FROM PMSPGMR
     C+ WHERE PMSPERSON <> ' ' and PMSDEPT = :PDDEPT
     C+ ORDER BY PMSPERSON
     C/END-EXEC
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETREQTYPE CURSOR FOR SELECT PMSREQTYP FROM PMSRQtyppf
     C+ WHERE PMSDEPT = :pddept ORDER BY PMSREQTYP
     C/END-EXEC
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETMISAREA CURSOR FOR
     C+ SELECT DISTINCT PMSMISARA FROM
     C+ PMSRQS WHERE PMSMISARA <> ' '
     C+ ORDER BY PMSMISARA
     C/END-EXEC
      *********************************************

     c/exec sql
     c+ open GETSTS
     C/end-exec

     c/exec sql
     c+ open GETUSERDEPT
     C/end-exec

     c/exec sql
     c+ open GETDEPT
     C/end-exec

     c/exec sql
     c+ open GETPGMR
     c/end-exec

     c/exec sql
     c+ open GETREQTYPE
     c/end-exec

     c/exec sql
     c+ open GETMISAREA
     c/end-exec

      *********************************************
     c/exec sql
     C+ FETCH NEXT FROM GETSTS INTO :Status, :StatusText
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      StsElement = StsElement + 1
     c                   eval      StsArray(StsElement) = Status
     c                   eval      StsTextArray(StsElement) =
     C                                                   StatusText
     c/exec sql
     C+  FETCH NEXT FROM GETSTS INTO :Status, :StatusText
     C/end-exec
     c                   enddo
      *********************************************
     c/exec sql
     C+  fetch GETPGMR INTO :Programmer
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      PgmrElem = PgmrElem + 1
     c                   eval      PgmrArray(PgmrElem) = Programmer
     c/exec sql
     C+  fetch GETPGMR INTO :Programmer
     C/end-exec
     c                   enddo
     c                   sorta     PgmrArray
      *********************************************
     c/exec sql
     c+  fetch GETDEPT INTO :Dept
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      DeptElem = DeptElem +1
     c                   eval      DeptArray(DeptElem) = Dept
     c/exec sql
     C+  fetch GETDEPT INTO :Dept
     C/end-exec
     c                   enddo
     c                   sorta     DeptArray
      *********************************************
     c/exec sql
     c+  fetch GETUSERDEPT INTO :UserDept
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      UserDeptElem = UserDeptElem +1
     c                   eval      UserDeptArray(UserDeptElem) = UserDept
     c/exec sql
     C+  fetch GETUSERDEPT INTO :UserDept
     C/end-exec
     c                   enddo
     c                   sorta     UserDeptArray
      *********************************************
     c/exec sql
     c+  fetch GETMISAREA INTO :MisArea
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      MISAreaElem = MISAreaElem + 1
     c                   eval      MISAreaArray(MISAreaElem) = MISArea
     c/exec sql
     C+  fetch GETMISAREA INTO :MisArea
     C/end-exec
     c                   enddo
     c                   sorta     MISAreaArray
      *********************************************
     c/exec sql
     c+  fetch GETREQTYPE INTO :RqType
     c/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      RqTypeElem = RqTypeElem + 1
     c                   eval      RqTypeArray(RqTypeElem) = RqType
     c/exec sql
     C+  fetch GETREQTYPE INTO :RqType
     C/end-exec
     c                   enddo
     c                   sorta     RqTypeArray
      *********************************************

     c                   if        ActType <> ' ' or ActType <> 'ENTRY'
     c                   exsr      $Input
     c                   endif

     c                   endsr
     C********************************************************************
      *  Retrieve environment variables
     C********************************************************************
     C     RtvEnvVar     begsr
     C                   callp     gethtml(fn:lib:mbr)
      * Use getenvp to get this server's protocol
     C                   eval      S_Protocol =getenv('SERVER_PROTOCOL':
     C                             qusec)
     c                   callp     updHtmlVar('PROTOCOL':S_Protocol)
      *
     C                   endsr
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     endit         begsr
     c                   callp     wrtsection('endhtml')
     c                   callp     wrtsection('*fini')
     C                   seton                                        lr
     C                   return
     C                   endsr
**
JanFebMarAprMayJunJulAugSepOctNovDec
**
URG HIGHMED LOW
