     F********************************************************************
     F*  Program:       PMSTSKDTL                                        |
     F*  Name:          PMSTSKDTL
     F*  Written By:    Jeff Flaker                                      |
     F*  Date Written:  |11|15|2002|                                     |
     F*  Description:   Put Task Detal to html
     F********************************************************************
      /COPY lntcgisrc/ilesrc,HSPECS
      /COPY lntcgisrc/ilesrc,HSPECSBND
      ********************************************************************
     fpmstsk    if   e           k DISK
     fpmsrqsl1  if   e           k DISK
     fPMSUSRPF  if   e           k DISK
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
     d MenuName        s             64
     d Session         s             64

     d StsArray        s              4    dim(9999) inz(*hival)
     d StsElement      s              2  0
     d Status          s              3
     d Desc            s             10
     d i               s             10i 0

     d @pmsreqid       s              5
     d @RqsStrDat      ds
     d RqsStrYear              1      4
     d junk1                   5      5
     d RqsStrMonth             6      7
     d #RqsStrMonth            6      7  0
     d junk2                   8      8
     d RqsStrDay               9     10

     d @RqsEndDat      ds
     d RqsEndYear              1      4
     d junka                   5      5
     d RqsEndMonth             6      7
     d #RqsEndMonth            6      7  0
     d junkb                   8      8
     d RqsEndDay               9     10

     d @TSKDUEDAT      ds
     d DueYear                        4
     d DueMonth                       2
     d DueDay                         2

     d @TSKESTSDT      ds
     d StartYear                      4
     d StartMonth                     2
     d StartDay                       2

     d @TSKESTCDT      ds
     d EndYear                        4
     d EndMonth                       2
     d EndDay                         2

     D DptUser         s             10
     D UsrDepti        s             20
     D @REQUSR         s             10a
     D @REQID          s              5a
     D @TaskID         s              5a
     d @percent        s              3a
     d #percent        s              3  0

     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('PMSTSKDTL')

     D MthNam          s              3a   Dim(12) ctdata perrcd(1)
     D PtyArray        s              4    dim(4) PERRCD(1) CTDATA
     D PtyElem         s              1  0
     D @PtyElem        s              1
      *--------------------------------------------------------------------
      * Prolog common to CGI programs
      * -Receive input from the remote browser
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prolog3
     C********************************************************************
     C* MAIN PROGRAM
     c********************************************************************
     C                   eval      Session  = zhbgetvar('Session')
     C                   eval      MenuName = zhbgetvar('MenuName')
     C                   eval      DptUser  = zhbgetvar('DPTUSER')
     c                   call      'CHKCGIKEY'
     c                   parm                    DptUser
     c                   parm                    Session
     c                   parm                    MenuName
     c                   if        Session= ' '
     c                   exsr      endit
     c                   endif

     C                   eval      USRDEPTI = zhbgetvar('USRDEPT')
     c                   eval      @REQUSR = ZhbGetVar('REQUSR')
     c                   eval      @REQID  = ZhbGetVar('REQID')
     c                   move      @requsr       TskReqUsr
     c                   move      @reqid        TskReqID

     c     DptUser       chain     PMSUSRPF
     c                   if        %found(pmsusrpf) and
     C                             PDDEPT <> usrdepti
     C                   callp     updhtmlvar('DISABLED':'DISABLED')
     C                   ELSE
     C                   callp     updhtmlvar('DISABLED':' ')
     C                   endif

     C                   EXSR      FILLREQARA

     C                   callp     updhtmlvar('Session':Session)
     C                   callp     updhtmlvar('MenuName':MenuName)
     C                   callp     updhtmlvar('DPTUSER':DptUser)
     C                   callp     updhtmlvar('USRDEPT':USRDEPTI)
     c                   exsr      Scrn
     c                   exsr      endit

     C********************************************************************
     C* Fill Screen Variable
     C********************************************************************
     C     Scrn          begsr
     c*
     c     reqkey        chain     pmsrqsl1
     c                   if        %found
     c                   move      pmsreqid      @pmsreqid         5
     c                   move      PMSCRTDAT     @PMSCRTDAT       10
     c                   move      PMSESTSDT     @RqsStrDat
     c                   move      PMSDUEDAT     @RqsEndDat
     c                   move      PMSREQPRI     @PtyElem
     c                   move      PMSREQPRI     PtyElem
     c                   move      PMSREQPRI     @PtyElem
     c                   move      PMSPCTCMP     @Percent
     c                   move      PMSPCTCMP     #Percent
     c                   callp     updhtmlvar('REQID':@PMSREQID)
     c                   callp     updhtmlvar('REQUSR':PMSREQUSR)
     c                   callp     updhtmlvar('PMSREQFNM':PMSREQFNM)
     c                   callp     updhtmlvar('PMSREQDPT':PMSREQDPT)
     c                   callp     updhtmlvar('PMSREQTYP':PMSREQTYP)
     c                   callp     updhtmlvar('PMSREQLNM':PMSREQLNM)
     c                   callp     updhtmlvar('PMSBUSOWN':PMSBUSOWN)
     c                   callp     updhtmlvar('PMSCRTDAT':@PMSCRTDAT)
     c                   callp     updhtmlvar('PMSREQPTY':PMSREQPRI)
     c                   callp     updhtmlvar('REQTXT':PMSREQTXT)
     c                   callp     updhtmlvar('RQSSTRMO':RqsStrMonth)
     c                   callp     updhtmlvar('RQSSTRMM':
     c                                                 MthNam(#RqsStrMonth))
     c                   callp     updhtmlvar('RQSSTRDAY':RqsStrDay)
     c                   callp     updhtmlvar('RQSSTRYR':RqsStrYear)
     c                   callp     updhtmlvar('RQSENDMO':RqsEndMonth)
     c                   callp     updhtmlvar('RQSENDMM':
     c                                                 MthNam(#RqsEndMonth))
     c                   callp     updhtmlvar('RQSENDDAY':RqsEndDay)
     c                   callp     updhtmlvar('RQSENDYR':RqsEndYear)
     c                   callp     updhtmlvar('RQSREQSTS':PMSREQSTS)
     c                   callp     updhtmlvar('RQSPRIO':@PtyElem)
     c                   callp     updhtmlvar('@RQSPRIO':
     c                                        PtyArray(PtyElem))
     c                   callp     updhtmlvar('RQSPCTCMP':@PERCENT)
     c                   callp     updhtmlvar('@RQSPCTCMP':
     c                                            %editw(#PERCENT:' 0 %'))
     C                   endif
     C                   callp     wrtsection('top')

     c                   for       i = 1 to StsElement
     c                   callp     UpdHtmlVar('RQSREQSTS':StsArray(i))
     c                   callp     wrtsection('REQSTSDTL')
     c                   endfor

     c                   callp     wrtsection('REQSTSEND')

     c     TskKey        chain     PMSTSK                             88
     c     *in88         doweq     *off
     c                   movel     TSKDUEDAT     @TSKDUEDAT
     c                   movel     TSKESTSDT     @TSKESTSDT
     c                   movel     TSKESTCDT     @TSKESTCDT
     c                   movel     TSKPCTCMP     @TSKPCTCMP        3
     c                   movel     TSKTSKID      @Taskid           5

     c                   move      DueYear       @DUEYEAR          4
     c                   move      DueMonth      @DUEMONTH         2
     c                   move      DueDay        @DUEDAY           2
     c                   move      StartYear     @STARTYEAR        4
     c                   move      StartMonth    @STARTMONTH       2
     c                   move      StartDay      @STARTDAY         2
     c                   move      EndYear       @ENDYEAR          4
     c                   move      EndMonth      @ENDMONTH         2
     c                   move      EndDay        @ENDDAY           2
     c                   move      tskpCTCMP     @percent
     c                   move      tskpCTCMP     #percent
     c                   move      tskREQPRI     @PtyElem
     c                   move      tskREQPRI     PtyElem
     c                   move      tskESTCDT     @strtdat         10
     c                   move      tskESTCDT     @cmpdat          10
     c                   move      Startmonth    x                 2 0
     c                   move      Endmonth      y                 2 0
     c                   callp     updhtmlvar('TSKREQID':@Taskid)
     c                   callp     updhtmlvar('TSKREQTXT':tskreqtxt)
     c                   callp     updhtmlvar('DUEYEAR':@DueYear)
     c                   callp     updhtmlvar('DUEMONTH':@DueMonth)
     c                   callp     updhtmlvar('DUEDAY':@DUEDAY)
     c                   callp     updhtmlvar('STARTYEAR':@StartYear)
     c                   callp     updhtmlvar('STARTMONTH':@StartMonth)
     c                   callp     updhtmlvar('SMM':MthNam(x))
     c                   callp     updhtmlvar('STARTDAY':@StartDay)
     c                   callp     updhtmlvar('ENDYEAR':@EndYear)
     c                   callp     updhtmlvar('ENDMONTH':@EndMonth)
     c                   callp     updhtmlvar('EMM':MthNam(y))
     c                   callp     updhtmlvar('ENDDAY':@ENDDAY)
     c                   callp     updhtmlvar('PERCENT':@percent )
     c                   callp     updhtmlvar('PRIORITY':@pty)
     c                   callp     updhtmlvar('STARTDATE':@strtdat )
     c                   callp     updhtmlvar('ENDDATE':@cmpdat)
     c                   callp     updhtmlvar('TSKREQSTS':TSKREQSTS)
     c                   callp     updhtmlvar('TSKPRIO':@PtyElem)
     c                   callp     updhtmlvar('@TSKPRIO':
     c                                        PtyArray(PtyElem))
     c                   callp     updhtmlvar('TSKPCTCMP':@PERCENT)
     c                   callp     updhtmlvar('@TSKPCTCMP':
     c                                           %editw(#PERCENT:' 0 %'))
     C                   callp     wrtsection('tblrow')
     C*
     c                   for       i = 1 to StsElement
     c                   callp     UpdHtmlVar('TSKREQSTS':StsArray(i))
     c                   callp     wrtsection('TSKSTSDTL')
     c                   endfor

     c                   callp     wrtsection('TSKSTSEND')

     c                   if        *in88 = *on
     c                   move      PtyElem       @Pty
     c                   endif
     C     TskKey        reade     PMSTSK                                 88
     C                   enddo

     C                   if        PDDEPT = usrdepti
     C     1             do        15
     c                   move      PMSDUEDAT     @RqsEndDat
     c                   move      PMSESTSDT     @RqsStrDat
     c                   move      PMSREQPRI     @pty              1
     c                   move      PMSREQSTS     TSKREQSTS
     c                   move      Startmonth    x                 2 0
     c                   move      Endmonth      y                 2 0
     c                   callp     updhtmlvar('TSKREQID':'00000')
     c                   callp     updhtmlvar('TSKREQTXT':'       ')
     c                   callp     updhtmlvar('DUEYEAR':@DueYear)
     c                   callp     updhtmlvar('DUEMONTH':@DueMonth)
     c                   callp     updhtmlvar('DUEDAY':@DUEDAY)
     c                   callp     updhtmlvar('STARTYEAR':RqsStrYear)
     c                   callp     updhtmlvar('STARTMONTH':RqsStrMonth)
     c                   callp     updhtmlvar('SMM':
     c                                MthNam(%int(RqsStrMonth)))
     c                   callp     updhtmlvar('STARTDAY':RqsStrDay)
     c                   callp     updhtmlvar('ENDYEAR':RqsEndYear)
     c                   callp     updhtmlvar('ENDMONTH':RqsEndMonth)
     c                   callp     updhtmlvar('EMM':
     c                                 MthNam(%int(RqsEndMonth)))
     c                   callp     updhtmlvar('ENDDAY':RqsEndDay)
     c                   callp     updhtmlvar('TSKPCTCMP':@percent )
     c                   callp     updhtmlvar('TSKPRIO':@PtyElem)
     c                   callp     updhtmlvar('@TSKPRIO':
     c                                        PtyArray(PtyElem))
     c                   callp     updhtmlvar('STARTDATE':@strtdat )
     c                   callp     updhtmlvar('ENDDATE':@cmpdat)
     c                   callp     updhtmlvar('TSKREQSTS':TSKREQSTS)
     c                   callp     updhtmlvar('TSKPCTCMP':'000')
     c                   callp     updhtmlvar('@TSKPCTCMP':'  0%')
     C                   callp     wrtsection('tblrow')

     c                   for       i = 1 to StsElement
     c                   callp     UpdHtmlVar('TSKREQSTS':StsArray(i))
     c                   callp     wrtsection('TSKSTSDTL')
     c                   endfor

     c                   callp     wrtsection('TSKSTSEND')

     C                   enddo
     C                   endif

     c                   callp     wrtsection('end')
     C                   callp     wrtsection('*fini')
     C                   endsr
     C********************************************************************
     C* FILLREQARA -  FILL REQUEST STATUS ARRAY
     C********************************************************************
     C     FILLREQARA    begsr
      *********************************************
     C/EXEC SQL
     C+ DECLARE GETSTS CURSOR FOR SELECT PMSSTS, PMSDESC FROM PMSSTSPF
     C+ ORDER BY PMSSTS
     C/END-EXEC

     c/exec sql
     c+ open GETSTS
     C/end-exec

     c/exec sql
     C+ FETCH NEXT FROM GETSTS INTO :Status, :Desc
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   eval      StsElement = StsElement + 1
     c                   eval      StsArray(StsElement) = Status
     c/exec sql
     C+  fetch GETSTS  INTO :Status, :Desc
     C/end-exec
     c                   enddo
      *********************************************
     C                   ENDSR
     C********************************************************************
     C* Initialization
     C********************************************************************
     C     *inzsr        begsr
     C                   callp     gethtml(fn:lib:mbr)
     c                   exsr      RtvEnvVar

     c     ReqKey        Klist
     c                   Kfld                    TskReqUsr
     c                   Kfld                    TskReqID

     c     TskKey        Klist
     c                   Kfld                    TskReqUsr
     c                   Kfld                    TskReqID

     C                   endsr
      *=====================================================================
      *  Retrieve environment variables
      *=====================================================================
     C     RtvEnvVar     begsr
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
     C                   seton                                        lr
     C                   return
     C                   endsr
**
Jan
Feb
Mar
Apr
May
Jun
Jul
Aug
Sep
Oct
Nov
Dec
**
URG
HIGH
MED
LOW
