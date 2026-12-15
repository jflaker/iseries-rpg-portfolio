     F********************************************************************
     F*  Program:      PMSTSKUPD                                         |
     F*  Application:  WEB CGI                                           |
     F*  Written By:   Jeff Flaker                                       |
     F*  Date Written: |2002|12|13|                                      |
     F*  Program Type:                                                   |
     F*  Frequency:                                                      |
     F*  Description:                                                    |
     F********************************************************************
      /COPY lntcgisrc/ilesrc,HSPECS
      /COPY lntcgisrc/ilesrc,HSPECSBND
      ********************************************************************
     FINVCAL    if   e           k disk    USROPN
      *--------------------------------------------------------------------
      * Prototype defintions and standard system API error structure
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prototypeb
      /copy lntcgisrc/ilesrc,usec
      *--------------------------------------------------------------------
      * Variables common to CGI programs
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,variables3
     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('PMSTSKUPD')
      *--------------------------------------------------------------------
     d @RqsStrMo       s              2a
     d @RqsStrDay      s              2a
     d @RqsStrYr       s              4a

     d @@RqsStrDate    s              8
     d #RqsStrDate     s              8  0
     d @RqsStrDate     s             10a
     d @RqsStrDateL    s             10d   datfmt(*iso)

     d @RqsEndMo       s              2a
     d @RqsEndDay      s              2a
     d @RqsEndYr       s              4a

     d @@RqsEndDate    s              8
     d #RqsEndDate     s              8  0
     d @RqsEndDate     s             10a
     d @RqsEndDateL    s             10d   datfmt(*iso)

     d @RqsUsr         s             10a
     d @RqsID          s              5a
     d #RqsID          s              5  0
     d @RqsSts         s              3a
     d @RqsTxt         s             72a
     d @RqsPctCmp      s              3
     d #RqsPctCmp      s              3  0
     d @RqsPrio        s              1
     d #RqsPrio        s              1  0

     d @TskSts         s              3a
     d @TskStrMo       s              2a
     d @TskStrDay      s              2a
     d @TskStrYr       s              4a

     d @TskStrDate     s              8a
     d #TskStrDate     s              8  0

     d @TskEndMo       s              2a
     d @TskEndDay      s              2a
     d @TskEndYr       s              4a

     d @TskEndDate     s              8a
     d #TskEndDate     s              8  0

     d @TskID          s              5a
     d #TskID          s              5  0
     d @TskTxt         s             72a
     d @TskPctCmp      s              3a
     d #TskPctCmp      s              3  0
     d @TskPrio        s              1

     d Itemcnt         s              9  0
     d i               s             10i 0

     d work_iso        s               d   datfmt(*iso)
     d @Work_iso       s             10
      ********************************************************************
      /copy lntcgisrc/ilesrc,prolog3
      ********************************************************************
      * MAIN PROGRAM
      ********************************************************************
     C                   time                    timedata1
     C                   move      timedata1     work_iso
     c                   move      Work_iso      @Work_iso

     C                   callp     gethtml(fn:lib:mbr)
     c                   exsr      RtvEnvVar

     c                   eval      @RqsUsr    = ZhbGetVar('PMSREQUSR')
     c                   eval      @RqsID     = ZhbGetVar('PMSREQID')
     c                   eval      @RqsStrMo  = ZhbGetVar('REQSTRMO')
     c                   eval      @RqsStrDay = ZhbGetVar('REQSTRDAY')
     c                   eval      @RqsStrYr  = ZhbGetVar('REQSTRYR')
     c                   eval      @RqsEndMo  = ZhbGetVar('REQENDMO')
     c                   eval      @RqsEndDay = ZhbGetVar('REQENDDAY')
     c                   eval      @RqsEndYr  = ZhbGetVar('REQENDYR')
     c                   eval      @RqsSts    = ZhbGetVar('REQREQSTS')
     c                   eval      @RqsPrio   = ZhbGetVar('REQPRIO')
     c                   eval      @RqsPctCmp = ZhbGetVar('REQPCTCMP')
     c                   move      @RqsID        #RqsID
     c                   move      @RqsPctCmp    #RqsPctCmp

     c                   exsr      ChkPmsDates
     c                   exsr      UpdPms
      *--------------------------------------------------------------------
     C                   eval      ItemCnt = ZhbGetVarCnt('TSKREQTXT')
     C                   eval      i =1
     C     i             DOUGT     ItemCnt
     c                   clear                   @TskPrio
     c                   eval      @TskID     = ZhbGetVar('TSKREQID':i)
     c                   eval      @TskTxt    = ZhbGetVar('TSKREQTXT':i)
     c                   eval      @TskStrMo  = ZhbGetVar('TSKSTRMO':i)
     c                   eval      @TskStrDay = ZhbGetVar('TSKSTRDAY':i)
     c                   eval      @TskStrYr  = ZhbGetVar('TSKSTRYR':i)
     c                   eval      @TskEndMo  = ZhbGetVar('TSKENDMO':i)
     c                   eval      @TskEndDay = ZhbGetVar('TSKENDDAY':i)
     c                   eval      @TskEndYr  = ZhbGetVar('TSKENDYR':i)
     c                   eval      @TskSts    = ZhbGetVar('TSKREQSTS':i)
     c                   eval      @TskPrio   = ZhbGetVar('TSKPRIO':i)
     c                   eval      @TskPctCmp = ZhbGetVar('TSKPCTCMP':i)
     c                   eval      @TskStrDate = @TskStrYr + @TskStrMo +
     c                                           @TskStrDay
     c                   eval      @TskEndDate = @TskEndYr + @TskEndMo
     c                                           + @TskEndDay
     c                   move      @TskStrDate   #TskStrDate
     c                   move      @TskEndDate   #TskEndDate
     c                   move      @TskID        #TskID
     c                   move      @TskPctCmp    #TskPctCmp

     c                   if        #TskID <> 0 and
     c                             @TskTxt <> *blanks
     c                   exsr      UpdTsk
     c                   endif

     c                   if        #TskID = 0 and
     c                             @TskTxt <> *blanks
     c                   exsr      AddTsk
     c                   endif

     c                   if        #TskId <> 0 and
     c                             @TskTxt = *blanks
     c                   exsr      DltTsk
     c                   endif

     C                   eval      i = i + 1
     C                   enddo

     c                   callp     wrtsection('update')
     c                   callp     wrtsection('*fini')
     c                   exsr      endit
     C********************************************************************
     C* Update task file
     C********************************************************************
     C     UpdTsk        begsr

     c     @RqsSts       ifeq      'CMP'
     c     #RqsPctCmp    oreq      100
     c                   eval      #RqsPctCmp   = 100
     c                   eval      @RqsSts      = 'CMP'
     c                   eval      @TskSts      = 'CMP'
     c                   eval      #TskPctCmp   =  100

     c                   else
     c                   if        #TskPctCmp =  100
     c                   eval      @TskSts    = 'CMP'
     c                   endif

     c                   if        @TskSts    = 'CMP'
     c                   eval      #TskPctCmp =  100
     c                   endif
     c                   endif

     c                   if        @TskSts    = 'OPN' and #TSKPCTCMP > 0
     c                   eval      @TskSts =  'IP'
     c                   endif

     c     #TskStrDate   setgt     INVCAL
     c                   if        %found
     c                   readp     invcal
     c                   eval      #TskStrDate = DATBAK
     c                   endif
     c     #TskEndDate   setgt     INVCAL
     c                   if        %found
     c                   readp     invcal
     c                   eval      #TskEndDate = DATBAK
     c                   endif

     c/exec sql
     c+ UPDATE PMSTSK
     c+        SET
     c+            TSKREQTXT = :@TskTxt,    TSKREQPRI = :@TskPrio,
     c+            TSKREQSTS = :@TskSts,    TSKDUEDAT = :#TskEndDate,
     c+            TSKESTSDT = :#TskStrDate,TSKESTCDT = :#TskEndDate,
     c+            TSKPCTCMP = :#TskPctCmp
     c+      WHERE
     c+            TSKREQUSR = :@RqsUsr and TSKREQID  = :#RqsID  and
     c+            TSKTSKID  = :#TskID
     c/end-exec
     C                   endsr
     C********************************************************************
     C* UPDATE PMSRQS if CHANGED
     C********************************************************************
     C     UpdPms        begsr

     c                   if        @RqsSts    = 'CMP'
     c                   eval      #RqsPctCmp = 100
     c                   EndIf

     c                   if        @RqsSts    = 'OPN' and #RqsPctCmp > 0
     c                   eval      @RqsSts = 'IP'
     c                   EndIf

     c                   if        #RqsPctCmp = 100
     c                   eval      @RqsSts    = 'CMP'
     c                   EndIf
     c/exec sql
     c+   UPDATE PMSRQS
     c+        SET PMSREQPRI = :@RqsPrio,     PMSREQSTS = :@RqsSts,
     c+            PMSESTSDT = :@RqsStrDateL, PMSDUEDAT = :@RqsEndDateL,
     c+            PMSPCTCMP = :#RqsPctCmp
     c+        WHERE
     c+            PMSREQUSR = :@RqsUsr and PMSREQID = :#RqsID
     c/end-exec
     c                   if        @RqsSts = 'CMP' or
     c                             @RqsSts = 'CNL' or
     c                             @RqsSts = 'REJ'
     c/exec sql
     c+   UPDATE PMSRQS
     c+        SET PMSESTCDT = :@Work_iso
     c+        WHERE
     c+            PMSREQUSR = :@RqsUsr and PMSREQID = :#RqsID  and
     C+            (PMSREQSTS <> 'CMP' and
     C+             PMSREQSTS <> 'REJ' and
     c+             PMSREQSTS <> 'CNL')
     c/end-exec
     c                   endif

     C                   endsr
     C********************************************************************
     C* Add Task to PMSTSK FILE
     C********************************************************************
     C     AddTsk        begsr
     c/exec sql
     c+ declare c1 cursor for
     c+   select max(tsktskid) from pmstsk where
     c+      tskrequsr=:@RqsUsr
     c+      and tskreqid=:#RqsID group by tskrequsr, tskreqid
     c/end-exec
     c/exec sql
     c+ open c1
     c/end-exec
     c/exec sql
     c+ fetch c1 into :#TskID
     c/end-exec
     c/exec sql
     c+ close c1
     c/end-exec
     c                   eval      #TskID = #TskID + 1
     c/exec sql
     c+  INSERT INTO PMSTSK
     c+     VALUES(:@RqsUsr, :#RqsID, :#TskID, :@TskTxt, :@TskPrio,
     c+     :@TskSts, :#TskEndDate, :#TskStrDate, :#TskEndDate, :#TskPctCmp)
     c/end-exec
     C                   endsr
     C********************************************************************
     C* DELETE TASK FROM PMSTSK FILE
     C********************************************************************
     C     DltTsk        begsr
     c/exec sql
     c+ DELETE FROM PMSTSK WHERE
     c+        TSKREQUSR = :@RqsUsr and  TSKREQID  = :#RqsID  and
     c+        TSKTSKID  = :#TskID
     c/end-exec
     C                   endsr
     C********************************************************************
     C* Check and adjust PMSRQS dates
     C********************************************************************
     C     ChkPmsDates   begsr
     c                   eval      @@RqsStrDate = @RqsStrYr + @RqsStrMo +
     c                                            @RqsStrDay
     c                   move      @@RqsStrDate  #RqsStrDate

     c                   eval      @@RqsEndDate = @RqsEndYr + @RqsEndMo +
     c                                            @RqsEndDay
     c                   move      @@RqsEndDate  #RqsEndDate

     c                   open      invcal
     c     #RqsStrDate   setgt     INVCAL
     c                   readp     invcal
     c                   eval      #RqsStrDate = DATBAK

     c     #RqsEndDate   setgt     INVCAL
     c                   readp     invcal
     c                   eval      #RqsEndDate = DATBAK

     c                   move      #RqsStrDate   @@RqsStrDate
     c                   move      #RqsEndDate   @@RqsEndDate

     c                   eval      @RqsStrDate =
     c                                    %subst(@@RqsStrDate:1:4) + '-'
     c                                  + %subst(@@RqsStrDate:5:2) + '-'
     c                                  + %subst(@@RqsStrDate:7:2)

     c                   eval      @RqsEndDate =
     c                                    %subst(@@RqsEndDate:1:4) + '-'
     c                                  + %subst(@@RqsEndDate:5:2) + '-'
     c                                  + %subst(@@RqsEndDate:7:2)

     C                   move      @RqsStrDate   @RqsStrDatel
     C                   move      @RqsEndDate   @RqsEndDatel

     C                   endsr
      *=================================================================
      *  Retrieve environment variables
      *=================================================================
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
