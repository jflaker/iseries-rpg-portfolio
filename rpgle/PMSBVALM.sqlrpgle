     H
      *********************************************************************
      *  RPG ILE MODULE lntcgipgm/PROmlist
      *
      *  After compiling this RPG MODULE,
      *  create the related program with the following command:
      *
      *  CRTPGM LNTCGIPGM/PMSBVALM
      *         ACTGRP(*new) AUT(*USE)
      *
      *********************************************************************
      * MAIN PROGRAM FLOW
      *
      * 1 - Receives input from an html form
      *     telling what kind of projects should be searched
      * 2 - Prepares the html output skeleton from
      *     member PROJ2 in source file LNTCGISRC/HTMLSRC
      *     writes html output section /$top
      * 3 - Scans file PMSRQS to find how many projects
      *     match the search criteria (subroutine "projnumb"),
      *     writes html output section /$howmany
      * 4 - If no projects match search criteria,
      *     writes html output section /$0found, then goes to step 10
      * 5 - writes html output section /$tablestr (beginning of table)
      * 6 - rereads file PMSRQS;
      *     for each matching record
      *     writes html output section /$tablerow (table row)
      * 7 - at file-end
      *     writes html output section /$tableend (table end)
      * 8 - if some matching record from previous search
      *     writes html output section /$foundsome
      * 9 - writes html output section /$htmlend (end html),
      *     and quits.
      *********************************************************************
      /copy lntcgisrc/ilesrc,hspecs
      /copy lntcgisrc/ilesrc,hspecsbnd
      *********************************************************************
     Fpmspgmal2 if   e           k disk    usropn
      *--------------------------------------------------------------------
      * Prototype defintions and standard system API error structure
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prototypeb
      /copy lntcgisrc/ilesrc,usec
      *--------------------------------------------------------------------
      * Variables common to CGI programs
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,variables3
      *--------------------------------------------------------------------
      * Variables received from the input string
     d Quotes          s              1    inz(x'7d')

     D Position        s              2  0
     D FromDate@       s             10
     D FromDateL       s               D
     D ToDate@         s             10
     D ToDateL         s               D
     D $USER           s             10
     D DPTUSER         s             10
     D UsrDepti        s             20
     D Depti           s             20
     D Proji           s              5
     D Proj#           s              5  0
     D StatCnt         s             10s 0
     D SortByCnt       s             10s 0
     D Stati           s              3    dim(20)
     D SortByi         s             10
     D SortBy          s             10    dim(20) inz(*hival)
     D Useri           s             10
     D Pgmri           s             10
     D Namei           s             50
     D Typei           s             10
     D Prioi           s              1
     d PrioIndex       s              1  0
     d PrioTxt         s              4    dim(4) PERRCD(4) CTDATA
     D Areai           s             10
     D yeari           s              4
     D BusOwni         s             35
     D year#           s              4s 0
     D Comptxt         s             50
     D work_iso        s               d   datfmt(*iso)
      * Variables received from the input string
      * and converted to numeric
     D x               s             10i 0
     D zeros           s             15a   inz('000000000000000')
     D l1              s              3s 0
     D l2              s              3s 0
     D TNAME           s             35
     D Projnbr         s              5s 0
     D @DUEMDY         S               D   DATFMT(*MDY.)
     D @CRTMDY         S               D   DATFMT(*MDY.)
     D USER_ID         s             15
     D USER            S             10
     D ID              S              5S 0
     d #len            s              1  0
      * Number of projects matching search criteria
     Dprojcnt          s              5S 0

     D MenuName        s             64
     D Session         s             64

     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('PMSBVALMH')

     d SqlStatement    s          10000
     d SqlWhere        s           7500
     d SqlSort         s            500
     d SqlSize         s              5  0

     d ActType         s              5
     d PROJUSERX       s             10
     d PROJIDX         s              5  0
     d PROJNAMEX       s             50
     d STATUSX         s              3
     d PRIORITYX       s              1
     d BUSOWNX         s             35
     d ProjCaptalX     s              9s 0
     d ActCaptalX      s              9s 0
     d ProjExpX        s              9s 0
     d ActExpX         s              9s 0
     d ProjSalesX      s              9s 0
     d ActSalesX       s              9s 0
     d ProjExpSavX     s              9s 0
     d ActExpSavX      s              9s 0
     d ProjBusValX     s              9s 0
     d ActBusValX      s              9s 0
     d MISAreaX        s             10
     d REQDEPTX        s             20
     d DEPTX           s             20

     d***Update projects
     d InReqUser       s             10    dim(9999)
     d InReqID         s              5  0 dim(9999)
     d InProjCaptal    s              9  0 dim(9999)
     d InActCaptal     s              9  0 dim(9999)
     d InProjExpens    s              9  0 dim(9999)
     d InActExpens     s              9  0 dim(9999)
     d InProjSales     s              9  0 dim(9999)
     d InActSales      s              9  0 dim(9999)
     d InProjExpSav    s              9  0 dim(9999)
     d InActExpSav     s              9  0 dim(9999)
     d InProjBusVal    s              9  0 dim(9999)
     d InactBusVal     s              9  0 dim(9999)

     d TempInUser      s             10
     d TempInID        s              5  0
     d TempProjCaptal  s              9  0
     d TempActCaptal   s              9  0
     d TempProjExpens  s              9  0
     d TempActExpens   s              9  0
     d TempProjSales   s              9  0
     d TempActSales    s              9  0
     d TempProjExpSav  s              9  0
     d TempActExpSav   s              9  0
     d TempProjBusVal  s              9  0
     d TempActBusVal   s              9  0

     d REQUSERCNT      s              5  0
     d PmsMargin       s              3  3
     d PmsMarginPct    s              3  0

     d PgmrAElem       s              4  0 inz(1)
     d PgmrAProj       s             15    dim(9999)
      *--------------------------------------------------------------------
      * Prolog common to CGI programs
      * -Receive input from the remote browser
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prolog3
      *=====================================================================******
      * MAIN PROCESS LINE
      *=====================================================================******
     c     *dtaara       define    PMSMARGIN     PMSMARGIN
     c                   in        PMSMARGIN
     c                   eval      PMSMarginPct = 100 * PMSMARGIN
      *
      * Retrieve environment variables
      * Use getenvp to get this server's protocol and name
     C                   eval      S_Protocol =getenv('SERVER_PROTOCOL':
     C                             qusec)
     C                   eval      S_Name     =getenv('SERVER_NAME':
     C                             qusec)
     C                   callp     gethtml(fn:lib:mbr)
     C                   callp     updhtmlvar('pmsmarginPct':
     c                              %editw(pmsmarginpct:'   %'))
     C                   callp     updhtmlvar('pmsmargin':
     c                              %char(pmsmargin))
      * Recieve Input
     C                   exsr      $input

      * Build Sql Statement from $INPUT
     C                   exsr      BuildSqlWhere
     C                   exsr      BuildSqlSort

      * 1-Section /$top
     C                   callp     updhtmlvar('UPDATED':' ')
     C                   callp     updhtmlvar('ACTTYPE':'UPDAT')
     C                   callp     updhtmlvar('DPTUSER':$USER)
     C                   callp     updhtmlvar('SESSION':Session)
     C                   callp     updhtmlvar('USRDEPT':USRDEPTI)
     C                   callp     wrtsection('top')

      * Find number of projects matching selection criteria
     C                   exsr      ProjCount
     C                   if        ProjCnt > 0
     C                   callp     updhtmlvar('ProjCnt':
     c                              %editw(ProjCnt:'   0 '))
     C                   callp     wrtsection('howmany')
     C                   endif

      * If none found, write out NONE FOUND section
     C                   if        ProjCnt = 0
     C                   callp     wrtsection('0found')
     C                   goto      endhtml
     C                   endif

      * Write out the table header and then the projects
     C                   exsr      WriteProj

      * Finished, write the end section and get out
     c     EndHTML       tag
     c                   exsr      Endit
      *=====================================================================******
      * Parse input
      *=====================================================================******
     C     $Input        begsr

     C                   eval      $USER     = zhbgetvar('DPTUSER')
     C                   eval      MenuName  = zhbgetvar('MenuName')
     C                   eval      Session   = zhbgetvar('Session')
     C*                  call      'CHKCGIKEY'
     C*                  parm                    $user
     C*                  parm                    Session
     C*                  parm                    MenuName
     C*                  if        Session = ' '
     C*                  exsr      endit
     C*                  endif

     C                   eval      ActType   = zhbgetvar('ActType')
     c                   if        ActType = 'UPDAT'
     c                   exsr      GetNewVals
     c                   endif

     C                   eval      Useri     = zhbgetvar('USER')
     C                   eval      Proji     = zhbgetvar('PROJNUM')
     c                   if        Proji <> ' '
     C                   eval      #len = %len(%trim(Proji))
     C                   eval      Proj# = %int(proji)
     c                   endif

     c                   eval      FromDate@ = zhbgetvar('FromDate')
     c                   if        FromDate@ <> ' '
     c                   move      FromDate@     FromDateL
     c                   endif

     c                   eval      ToDate@   = zhbgetvar('ToDate')
     c                   if        ToDate@ <> ' '
     c                   move      ToDate@       ToDateL
     c                   endif

     C                   eval      UsrDepti  = zhbgetvar('USRDEPT')
     C                   eval      Depti     = zhbgetvar('DEPT')
     C                   eval      Pgmri     = zhbgetvar('PGMR')
     C                   eval      Namei     = zhbgetvar('NAME')
     C                   eval      Typei     = zhbgetvar('TYPE')
     C                   eval      Prioi     = zhbgetvar('PRIO')
     C                   eval      Yeari     = zhbgetvar('YEAR')
     C                   eval      Areai     = zhbgetvar('AREA')
     C                   eval      BusOwni   = zhbgetvar('BUSOWN')

     C                   eval      StatCnt   = ZhbGetVarCnt('STAT')
     c                   for       x =1 to StatCnt
     c                   eval      Stati(x) = zhbgetvar('STAT':x)
     c                   endfor

     C                   eval      SortByCnt   = ZhbGetVarCnt('SortBy')
     c                   for       X = 1 to SortByCnt
     c                   eval      SortByi = zhbgetvar('Sortby':x)
     c                   if        %lookup(SortByi:SortBy) = 0
     c                   eval      SortBy(x) = SortByi
     c                   endif
     c                   endfor

     c                   endsr
      *=====================================================================******
      *  build Sql WHERE Statement
      *=====================================================================******
     C     BuildSqlWhere begsr

     c                   eval      SqlWhere = 'WHERE'

      *  User ID or USER ID and Proj#
     c                   if        Useri <> ' ' and Proji  <> ' '
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQUSR = ' + '''' + %trim(Useri) +
     c                             '''' + ' and PMSREQID = ' + Proji
     c                   goto      EndSql
     c                   else
     c                   if        Useri <> ' '
     c                   eval      SqlWhere =
     c                             %trim(SqlWhere) + ' PMSREQUSR = ' +
     c                             '''' + %trim(Useri) + ''''
     c                   eval      *in99 = *on
     c                   endif
     c                   endif

      *search for programmer assigned
     c                   if        Pgmri  <> ' '
     c                   open      pmspgmal2
     c     Pgmri         setll     pmspgmal2
     c     Pgmri         reade     pmspgmal2
     c                   dow       Not %eof
     c                   eval      %subst(PgmrAProj(PgmrAElem):1:10) =
     c                                PMSREQUSR
     c                   eval      %subst(PgmrAProj(PgmrAElem):11:5) =
     c                                %char(PMSREQID)
     c                   eval      PgmrAElem = PgmrAElem +1
     c     Pgmri         reade     pmspgmal2
     c                   enddo
     c                   close     pmspgmal2
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) +  ' AND'
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +  '('
     c                   for       x = 1 to PgmrAElem -1
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' (PMSREQUSR = '+ '''' +
     c                             %trim(%subst(PgmrAProj(x):1:10))  +
     c                             '''' +  ' AND PMSREQID = ' +
     c                             %subst(PgmrAProj(x):11:5) + ')'
     c                   if        x+1 <= PgmrAElem -1
     c                   eval      SqlWhere = %trim(SqlWhere) + ' OR '
     c                   endif
     c                   eval      *in99 = *on
     c                   endfor
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ') '
     c                   endif
     c                   endif

      ****If a Any Part of a date range is entered
      *****All Starting From 'FromDate'
     c                   if         FromDate@   <> ' '           AND
     c                               ToDate@    =  ' '
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     C                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSESTSDT  >= ' + '''' + Fromdate@ +
     c                             ''''
     c                   eval      *in99 = *on
     C                   endif
      *****All up to  and including ToDate
     c                   if         FromDate@   = ' '           AND
     c                              ToDate@     <> ' '
     c                   if         *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     C                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQECDT <= ' + '''' + ToDate@ +
     c                             ''''
     c                   eval      *in99 = *on
     C                   endif

      *****ON or AFTER FromDate@ UP TO and including ToDate@
     c                   if         FromDate@ <> *blanks   AND
     c                              ToDate@   <> *blanks
     c                   if         *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     C                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSESTSDT  BETWEEN ' +
     c                             '''' + FromDate@ + '''' +
     c                             ' AND  ' + '''' + ToDate@ + ''''

     c                   eval       *in99 = *on
     C                   endif

      ******A date is not entered so check the Project Year
     c                   if         FromDate@ = ' ' and ToDate@ = ' ' and
     c                             Yeari <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSESTCDT between ' +
     c                             '''' + Yeari + '-01-01' + '''' +
     c                             ' AND ' +
     C                             '''' + Yeari + '-12-31'+ ''''
     c                   eval      *in99 = *on
     c                   endif

      *  user Department
     C                   if        UsrDepti <>  *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSUSRDPT = ' + ''''+
     c                             %trim(UsrDepti) + ''''
     c                   eval      *in99 = *on
     C                   endif

      *  Department
     C                   if        Depti <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQDPT = ' +''''+%trim(Depti) + ''''
     c                   eval      *in99 = *on
     C                   endif

      *Status'
     c                   if        StatCnt <> 0

     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND ('
     c                   eval      *in99 = *on
     c                   endif

     c                   if        *in99 = *off
     c                   eval      SqlWhere = %trim(SqlWhere) + ' ('
     c                   endif
     c                   for       x = 1 to StatCnt
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQSTS = '+''''+%trim(Stati(x))+''''

     c                   if        x+1 <= StatCnt
     c                   eval      SqlWhere = %trim(SqlWhere) + ' OR '
     c                   endif

     c                   endfor

     c                   eval      SqlWhere = %trim(SqlWhere) + ')'
     c                   endif

      *Project Name
     c                   if        Namei <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQTXT like ' + '''' +
     c                             '%' + %trim(Namei) + '%' + ''''
     c                   eval      *in99 = *on
     c                   endif

      *Request Type
     C                   if        Typei <>  *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQTYP = ' +
     c                             '''' + %trim(Typei) + ''''
     c                   eval      *in99 = *on
     C                   endif

      *Priority
     c                   if        Prioi <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSREQPRI = ' + '''' + Prioi + ''''
     c                   eval      *in99 = *on
     c                   endif

      *MIS Area
     c                   if        Areai <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSMISARA like ' + '''' + '%' +
     c                             %trim(Areai) +  '%' + ''''
     c                   eval      *in99 = *on
     c                   endif

      *Business Owner
     c                   if        BusOwni <> *blanks
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) + ' AND '
     c                   endif
     c                   eval      SqlWhere = %trim(SqlWhere) +
     c                             ' PMSBUSOWN = ' + '''' +
     c                             %trim(BusOwni) + ''''
     c                   endif
     c****This is here for troubleshooting only****
     C***/Exec Sql
     C***+ DELETE FROM JFLAKER/SQLSTMT
     C***/end-Exec
     C***/Exec Sql
     C***+ INSERT INTO jflaker/SQLstmt VALUES(:SQLWhere)
     C***/end-Exec

     C     EndSql        endsr
      *=====================================================================******
      *  build Sql Sort By Statement
      *=====================================================================******
     C     BuildSqlSort  begsr

     c                   setoff                                       9899

     c                   for       x = 1 to SortByCnt
     c                   if        SortBy(x) <> *hival AND
     c                             SortBy(x) <> ' '
     c                   eval      SqlSort = 'order by'
     c                   leave
     c                   endif
     c                   endfor

     c                   for       x = 1 to SortByCnt
     c                   if        SortBy(x) <> *hival AND
     c                             SortBy(x) <> ' '

     c                   if        SortBy(x) = 'PROJID'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQUSR, PMSREQID'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSREQTXT'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) + ' PMSREQTXT'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSREQSTS'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQSTS'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSDUEDAT'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSDUEDAT'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSREQPRI'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQPRI'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSREQTYP'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQTYP'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSBUSOWN'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSBUSOWN'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'REQUESTER'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQLNM, PMSREQFNM'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSCRTDAT'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSCRTDAT'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSPBUSVL'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSPBUSVL'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSMISARA'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSMISARA'
     c                   eval      *in99 = *on
     c                   endif

     c                   if        SortBy(x) = 'PMSREQDPT'
     c                   if        *in99 = *on
     c                   eval      SqlSort = %trim(SqlSort) + ','
     c                   endif
     c                   eval      SqlSort = %trim(SqlSort) +
     c                             ' PMSREQDPT'
     c                   eval      *in99 = *on
     c                   endif
     c                   endif
     c                   endfor

     C                   endsr
      *=====================================================================******
      *  Set output variables for section /$howmany
      *=====================================================================******
     C     ProjCount     begsr

     C/Exec Sql
     C+ CREATE TABLE QTEMP/CountTemp (PROJCOUNT INT NOT NULL)
     C/End-Exec

     c                   eval      SqlStatement =
     c                             'insert INTO QTEMP/CountTemp' +
     c                             ' (SELECT count(*) FROM pmsrqs ' +
     c                             %trim(SqlWhere) + ')'

     C/Exec Sql
     C+ PREPARE PROJECTCOUNT FROM :SqlStatement
     C/End-Exec

     C/Exec Sql
     C+ EXECUTE ProjectCount
     C/End-Exec

     C/Exec Sql
     C+ select PROJCOUNT into :ProjCnt from qtemp/CountTemp
     C/End-Exec

     C/Exec Sql
     C+ DROP TABLE QTEMP/CountTemp CASCADE
     C/End-Exec

     C     projcnt       ifgt      0
     C                   callp     updhtmlvar('PROJCNT':
     C                             %trim(%editw(projcnt:'   0 ')))
     C                   else
     C                   callp     updhtmlvar('PROJCNT':'No')
     C                   endif
     C                   endsr
      *=====================================================================******
      *  Write out Projects (ACTTYPE rec'd was MAINT)
      *=====================================================================******
     C     WriteProj     begsr

     C                   callp     updhtmlvar('Session':Session)
     C                   callp     updhtmlvar('MenuName':MenuName)
     c                   if        ProjCnt > 0
     c                   callp     wrtsection('TableHeader')
     c                   endif

     c                   eval      SqlStatement =
     c                             ' SELECT '                            +
     c                             ' PMSREQUSR, PMSREQID,  PMSREQTXT, '  +
     c                             ' PMSREQSTS, PMSREQPRI, PMSBUSOWN, '  +
     c                             ' PMSMISARA, PMSREQDPT, PMSPCAPEX, '  +
     c                             ' PMSACAPEX, PMSPEXPNS, PMSAEXPNS, '  +
     c                             ' PMSPSALES, PMSASALES, PMSPEXPSV, '  +
     c                             ' PMSAEXPSV, PMSPBUSVL, PMSABUSVL  '  +
     c                             ' FROM pmsrqs '                       +
     c                              %trim(SqlWhere)  + ' '               +
     c                              %trim(SqlSort)

     C/Exec Sql
     C+ PREPARE ProjSel FROM :SqlStatement
     C/End-Exec

     C/Exec Sql
     C+ Declare Reading cursor for ProjSel
     C/end-Exec

     C/Exec Sql
     C+ Open Reading
     C/End-Exec

     C/Exec Sql
     C+ fetch reading into
     C+ :ProjUserX,  :ProjIDX,     :ProjNameX,
     C+ :StatusX,    :PriorityX,   :BusOwnX,
     C+ :MISAreaX,   :ReqDeptX,    :ProjCaptalX,
     C+ :ActCaptalX, :ProjExpX,    :ActExpX,
     C+ :ProjSalesX, :ActSalesX,   :ProjExpSavX,
     C+ :ActExpSavX, :ProjBusValX, :ActBusValX
     C/end-Exec

     c                   dow       SqlCod = 0
     C                   callp     updhtmlvar('USER':ProjUserX)
     C                   callp     updhtmlvar('ID':%editw(ProjIDx:'   0 '))
     C                   callp     updhtmlvar('USER_ID':
     C                                       %TRIM(ProjUserX) + '-' +
     C                                          %editw(ProjIDx:'   0 '))
      * DESCRIPTION
     C                   callp     updhtmlvar('PMSTEXT':%trim(ProjNameX))
      * Status
     C                   callp     updhtmlvar('STATUS':StatusX)
      * Priority
     c                   if        PriorityX = ' '
     c                   move      '4'           PrioIndex
     c                   else
     c                   move      PriorityX     PrioIndex
     c                   endif
     C                   callp     updhtmlvar('PRIORITY':PRIOTXT(PrioIndeX))
      * BUSINESS OWNER
     C                   callp     updhtmlvar('BUSOWNER':%TRIM(BusOwnX))
      * MIS AREA
     C                   callp     updhtmlvar('MISAREA':%trim(MISAreaX))
      * Department
     C                   callp     updhtmlvar('DEPT':%trim(ReqDeptX))
      * BUSINESS VALUES
     C                   callp     updhtmlvar('ProjCaptal':
     C                             %editw(ProjCaptalX:'       0 '))
     C                   callp     updhtmlvar('ActualCaptal':
     C                             %editw(ActCaptalX:'       0 '))
     C                   callp     updhtmlvar('ProjExpens':
     C                             %editw(ProjExpX:'       0 '))
     C                   callp     updhtmlvar('ActualExpens':
     C                             %editw(ActExpX:'       0 '))
     C                   callp     updhtmlvar('ProjSales':
     C                             %editw(ProjSalesX:'       0 '))
     C                   callp     updhtmlvar('ActualSales':
     C                             %editw(ActSalesX:'       0 '))
     C                   callp     updhtmlvar('ProjExpSav':
     C                             %editw(ProjExpSavX:'       0 '))
     C                   callp     updhtmlvar('ActualExpSav':
     C                             %editw(ActExpSavX:'       0 '))
     C                   callp     updhtmlvar('ProjBusVal':
     C                             %editw(ProjBusValX:'       0 '))
     C                   callp     updhtmlvar('ActualBusVal':
     C                             %editw(ActBusValX:'       0 '))
     c                   callp     wrtsection('TableDetail')
     C/Exec Sql
     C+ fetch reading into
     C+ :ProjUserX,  :ProjIDX,     :ProjNameX,
     C+ :StatusX,    :PriorityX,   :BusOwnX,
     C+ :MISAreaX,   :ReqDeptX,    :ProjCaptalX,
     C+ :ActCaptalX, :ProjExpX,    :ActExpX,
     C+ :ProjSalesX, :ActSalesX,   :ProjExpSavX,
     C+ :ActExpSavX, :ProjBusValX, :ActBusValX
     C/end-Exec
     c                   enddo

     C                   endsr
      *=====================================================================******
      *  Redisplay Projects
      *=====================================================================******
     C     GetNewVals    begsr

     C                   eval      ReqUserCnt = ZhbGetVarCnt('ProjUser')
     c                   for       x =1 to ReqUserCnt
     c                   eval      InReqUser(x)    =
     c                                zhbgetvar('ProjUser':x)
     c                   eval      InReqID(x)      =
     c                                %int(zhbgetvar('ProjID':x))
     c                   eval      InProjCaptal(x) =
     c                                %int(zhbgetvar('ProjCaptal':x))
     c                   eval      InActCaptal(x)  =
     c                                %int(zhbgetvar('ActualCaptal':x))
     c                   eval      InProjExpens(x) =
     c                                %int(zhbgetvar('ProjExpens':x))
     c                   eval      InActExpens(x)  =
     c                                %int(zhbgetvar('ActualExpens':x))
     c                   eval      InProjSales(x)  =
     c                                %int(zhbgetvar('ProjSales':x))
     c                   eval      InActSales(x)   =
     c                                %int(zhbgetvar('ActualSales':x))
     c                   eval      InProjExpSav(x) =
     c                                %int(zhbgetvar('ProjExpSav':x))
     c                   eval      InActExpSav(x)  =
     c                                %int(zhbgetvar('ActualExpSav':x))
     c                   eval      InProjBusVal(x) =
     c                                %int(zhbgetvar('ProjBusVal':x))
     c                   eval      InActBusVal(x)  =
     c                                %int(zhbgetvar('ActualBusVal':x))
     c                   endfor

     c                   exsr      Update$$$

     C                   endsr
      *=====================================================================******
      *  Update Business Values
      *=====================================================================******
     C     Update$$$     begsr

     c                   for       x =1 to ReqUserCnt
     c                   eval      TempInUser = InReqUser(x)
     c                   eval      TempInID   = InReqID(x)
     c                   eval      TempProjCaptal  = InProjCaptal(x)
     c                   eval      TempActCaptal   = InActCaptal(x)
     c                   eval      TempProjExpens  = InProjExpens(x)
     c                   eval      TempActExpens   = InActExpens(x)
     c                   eval      TempProjSales   = InProjSales(x)
     c                   eval      TempActSales    = InActSales(x)
     c                   eval      TempProjExpSav  = InProjExpSav(x)
     c                   eval      TempActExpSav   = InActExpSav(x)
     c                   eval      TempProjBusVal  = InProjBusVal(x)
     c                   eval      TempActBusVal   = InActBusVal(x)
     C/Exec Sql
     C+ UPDATE PMSRQS SET PMSPSALES = :TempProjSales, PMSASALES =
     C+ :TempActSales, PMSPEXPSV = :TempProjExpSav, PMSAEXPSV =
     C+ :TempActExpSav, PMSPEXPNS = :TempProjExpens, PMSAEXPNS =
     C+ :TempActExpens, PMSPCAPEX = :TempProjCaptal, PMSACAPEX =
     C+ :TempActCaptal, PMSPBUSVL = :TempProjBusVal, PMSABUSVL =
     C+ :TempActBusVal WHERE PMSREQUSR = :TempInUser and PMSREQID =
     C+ :TempInID
     C/End-Exec

     c                   endfor
     c                   exsr      ReDisplay

     C                   endsr
      *=====================================================================******
      *  Redisplay Projects
      *=====================================================================******
     C     ReDisplay     begsr

     c                   callp     updhtmlvar('UPDATED':
     c                              'Your Project Busines values have' +
     c                                ' been updated and redisplayed' )

     c                   eval      SqlWhere = 'WHERE'
     c                   for       x =1 to ReqUserCnt
     c                   if        *in99 = *on
     c                   eval      SqlWhere = %trim(SqlWhere) +  ' OR'
     c                   endif

     c                   eval      SqlWhere =  %trim(SqlWhere) +  ' ('  +
     c                             ' PMSREQUSR = ' + Quotes +
     c                             %trim(InReqUser(x)) + Quotes + ' AND' +
     c                             ' PMSREQID = '  + %char(InReqID(x)) + ')'
     c                   seton                                        99
     c                   endfor
     c                   eval      SortBy = ' Sort by PMSREQUSR, PMSREQID'
      * 1-Section /$top
     C                   callp     updhtmlvar('ACTTYPE':'UPDAT')
     C                   callp     updhtmlvar('DPTUSER':$USER)
     C                   callp     updhtmlvar('USRDEPT':USRDEPTI)
     C                   callp     wrtsection('top')

      * Find number of projects matching selection criteria
     C                   exsr      ProjCount
     C                   callp     updhtmlvar('ProjCnt':
     c                              %editw(ProjCnt:'   0 '))
     C                   callp     wrtsection('howmany')

      * If none found, write out NONE FOUND section
     C                   if        ProjCnt = 0
     C                   callp     wrtsection('0found')
     C                   goto      endhtmlx
     C                   endif

      * Write out the table header and then the projects
     C                   exsr      WriteProj

      * Finished, write the end section and get out
     c     EndHTMLx      tag
     c                   exsr      Endit

     C                   endsr
      *=====================================================================******
      *  Ending Routine
      *=====================================================================******
     C     Endit         begsr
     c                   if        ProjCnt > 0
     C                   callp     wrtsection('TableFooter')
     C                   callp     wrtsection('EndHTMLForm')
     c                   else
     C                   callp     wrtsection('EndHTMLNoForm')
     c                   endif
     C                   callp     wrtsection('*fini')
     C                   eval      *inlr = *on
     c                   return
     C                   endsr
      *=====================================================================******
**
URG.HIGHMED.LOW
