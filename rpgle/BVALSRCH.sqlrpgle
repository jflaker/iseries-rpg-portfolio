      /copy lntcgisrc/ilesrc,hspecs
      /copy lntcgisrc/ilesrc,hspecsbnd
      *--------------------------------------------------------------------
      * Prototype definitions and standard system API error structure
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prototypeb
      /copy lntcgisrc/ilesrc,usec
      *--------------------------------------------------------------------
      * Variables common to CGI programs
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,variables3
      *--------------------------------------------------------------------
      * Other variables
      *--------------------------------------------------------------------
     d Q               s              1    inz(x'7D')
     d S               s              1    inz(' ')
     d x               s              3  0
     d y               s              3  0
     d z               s              3  0

     D SqlStatement    s            100
     D DptUser         s             10
     D Session         s             64
     D MenuName        s             64
     D Program         s             20
     D ACTTYPE         s              5
     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('BVALSRCHH')

     D FromYear        s              4  0
     D ToYear          s              4  0
     D FromYearArray   s              4  0 dim(9999) inz(*hival)
     D FromYearElem    s              4  0 inz(1)
     D ToYearArray     s              4  0 dim(9999) inz(*hival)
     D ToYearElem      s              4  0 inz(1)
     D YearArray       s              4  0 dim(9999) inz(*hival)
     D YearElem        s              4  0 inz(1)

     D Department      s             20
     D DeptArray       s             20    dim(9999) inz(*hival)
     D DeptElement     s              4  0 inz(1)

     D Status          s              3
     D StatArray       s              3    dim(9999) inz(*hival)
     D StatElement     s              4  0 inz(1)

     D User            s             10
     D UserArray       s             10    dim(9999) inz(*hival)
     D UserElement     s              4  0 inz(1)

     D Area            s             10
     D AreaArray       s             10    dim(9999) inz(*hival)
     D AreaElement     s              4  0 inz(1)

     D BusOwner        s             35
     D BusOwnArray     s             35    dim(9999) inz(*hival)
     D BusOwnElement   s              4  0 inz(1)
      *--------------------------------------------------------------------
      * Prolog common to CGI programs
      * -Receive input from the remote browser
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prolog3
      *=====================================================================******
      * MAIN PROCESS LINE
      *=====================================================================******
     C                   callp     gethtml(fn:lib:mbr)
     c                   eval      menuName = zhbgetvar('MenuName')
     c                   eval      Session = zhbgetvar('Session')
     c                   eval      DptUser = zhbgetvar('DptUser')
     C                   callp     updhtmlvar('program':'PMSBVALM.PGM')
     C                   eval      ActType   = zhbgetvar('ActType')
     C                   callp     updhtmlvar('ActType':ActType)
     C                   callp     updhtmlvar('MenuName':MenuName)
     C                   callp     updhtmlvar('Session':Session)
     C                   callp     updhtmlvar('DPTUSER':DPTUSER)
     C                   exsr      GetDropDowns
     c                   exsr      WriteHTML
     c                   exsr      Endit
      *=====================================================================******
      *  Get Years into Years array for dropdown boxes
      *=====================================================================******
     C     GetDropDowns  begsr

      *----------------------------------------------------                 ******
      *  Get Years array for dropdown boxes
      *******FromYear
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT year(PMSESTSDT) FROM' +
     c                             ' PMSRQS'
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE YEARDROP1 FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING1 CURSOR FOR YEARDROP1
     C/END-EXEC
     c/exec sql
     C+ OPEN READING1
     c/end-exec
     c/exec sql
     C+  fetch Reading1 INTO :FromYear
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(FromYear:FromYearArray) = 0
     c                   eval      FromYearArray(FromYearElem) = FromYear
     c                   eval      FromYearElem = FromYearElem + 1
     c                   endif
     c/exec sql
     C+  fetch Reading1 INTO :FromYear
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING1
     C/end-exec

      *******ToYear
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT year(PMSESTCDT) FROM' +
     c                             ' PMSRQS'
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE YEARDROP2 FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING2 CURSOR FOR YEARDROP2
     C/END-EXEC
     c/exec sql
     C+ OPEN READING2
     c/end-exec
     c/exec sql
     C+  fetch Reading2 INTO :ToYear
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(ToYear:ToYearArray) = 0
     c                   eval      ToYearArray(ToYearElem) = ToYear
     c                   eval      ToYearElem = ToYearElem + 1
     c                   endif
     c/exec sql
     C+  fetch Reading2 INTO :ToYear
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING2
     C/end-exec

      ******Project Year
     c                   eval      y=1
     c                   for       x = 1 to FromYearElem
     c                   if        %lookup(FromYearArray(x):YearArray) = 0
     c                   eval      YearArray(y) = FromYearArray(x)
     c                   eval      y =y +1
     c                   endif
     c                   endfor
     c                   for       x = 1 to ToYearElem
     c                   if        %lookup(ToYearArray(x):YearArray) = 0
     c                   eval      YearArray(y) = ToYearArray(x)
     c                   eval      y =y +1
     c                   endif
     c                   endfor
     c                   eval      YearElem = y

      *----------------------------------------------------                 ******
      *  Get Department array for dropdown boxes
      *----------------------------------------------------                 ******
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT PMSREQDPT FROM pmsrqs' +
     c                             ' where PMSREQDPT <> ' + Q + S + Q
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE DEPTDROP FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING3 CURSOR FOR DEPTDROP
     C/END-EXEC
     c/exec sql
     C+ OPEN READING3
     c/end-exec
     c/exec sql
     C+  fetch Reading3 INTO :Department
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(Department:DeptArray) = 0
     c                   eval      DeptArray(DeptElement) = Department
     c                   eval      DeptElement = DeptElement + 1
     c                   endif
     c/exec sql
     C+  fetch Reading3 INTO :Department
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING3
     C/end-exec

      *----------------------------------------------------                 ******
      *  Get Status array
      *----------------------------------------------------                 ******
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT PMSREQSTS FROM pmsrqs' +
     c                             ' where PMSREQSTS <> ' + Q + S + Q
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE Status FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING4 CURSOR FOR Status
     C/END-EXEC
     c/exec sql
     C+ OPEN READING4
     c/end-exec
     c/exec sql
     C+  fetch Reading4 INTO :Status
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(Status:StatArray) = 0
     c                   eval      StatArray(StatElement) = Status
     c                   eval      StatElement = StatElement + 1
     c                   endif
     c/exec sql
     C+  fetch Reading4 INTO :Status
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING4
     C/end-exec
      *----------------------------------------------------                 ******
      *  Get User array for dropdown boxes
      *----------------------------------------------------                 ******
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT PMSREQUSR FROM pmsrqs' +
     c                             ' where PMSREQUSR <> ' + Q + S + Q
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE USERDROP FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING5 CURSOR FOR USERDROP
     C/END-EXEC
     c/exec sql
     C+ OPEN READING5
     c/end-exec
     c/exec sql
     C+  fetch Reading5 INTO :User
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(User:UserArray) = 0
     c                   eval      UserArray(UserElement) = User
     c                   eval      UserElement = UserElement + 1
     c                   endif
     c/exec sql
     C+  fetch Reading5 INTO :User
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING5
     C/end-exec
      *----------------------------------------------------                 ******
      *  Get MisArea array for dropdown boxes
      *----------------------------------------------------                 ******
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT PMSMISARA FROM pmsrqs' +
     c                             ' where PMSMISARA <> ' + Q + S + Q
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE AREADROP FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING6 CURSOR FOR AREADROP
     C/END-EXEC
     c/exec sql
     C+ OPEN READING6
     c/end-exec
     c/exec sql
     C+  fetch Reading6 INTO :Area
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(Area:AreaArray) = 0
     c                   eval      AreaArray(AreaElement) = Area
     c                   eval      AreaElement = AreaElement + 1
     c                   endif
     c/exec sql
     C+  fetch Reading6 INTO :Area
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING6
     C/end-exec
      *----------------------------------------------------                 ******
      *  Get BusOwn array for dropdown boxes
      *----------------------------------------------------                 ******
     c                   eval      SqlStatement =
     c                             'SELECT DISTINCT PMSBUSOWN FROM pmsrqs' +
     c                             ' where PMSBUSOWN <> ' + Q + S + Q
     C/Exec Sql
     C+ INSERT INTO JFLAKER/SQLSTMT VALUES(:SqlStatement)
     C/end-Exec
     C/Exec Sql
     C+ PREPARE BusDROP FROM :SqlStatement
     C/End-Exec
     C/EXEC SQL
     C+ DECLARE READING7 CURSOR FOR BusDROP
     C/END-EXEC
     c/exec sql
     C+ OPEN READING7
     c/end-exec
     c/exec sql
     C+  fetch Reading7 INTO :BusOwner
     C/end-exec
     c                   dow       SQLCOD = 0
     c                   if        %lookup(BusOwner:BusOwnArray) = 0
     c                   eval      BusOwnArray(BusOwnElement) = BusOwner
     c                   eval      BusOwnElement = BusOwnElement + 1
     c                   endif
     c/exec sql
     C+  fetch Reading7 INTO :BusOwner
     C/end-exec
     c                   enddo
     c/exec sql
     C+ CLOSE READING7
     C/end-exec

      *----------------------------------------------------                 ******
     c                   sorta     FromYearArray
     c                   sorta     ToYearArray
     c                   sorta     YearArray
     c                   sorta     DeptArray
     c                   sorta     StatArray
     c                   sorta     UserArray
     c                   sorta     AreaArray
     c                   sorta     BusOwnArray

     C                   endsr
      *=====================================================================******
     c*  Display projects to select from
      *=====================================================================******
     C     WriteHTML     begsr

     c                   callp     wrtsection('top')
     c                   for       z = 1 to FromYearElem -1
     c                   callp     updhtmlvar('year':
     c                             %char(FromYearArray(z)))
     c                   callp     wrtsection('FromYear')
     c                   endfor
     c                   callp     wrtsection('EndFromYear')

     c                   for       z = 1 to ToYearElem -1
     c                   callp     updhtmlvar('year':%char(ToYearArray(z)))
     c                   callp     wrtsection('ToYear')
     c                   endfor
     c                   callp     wrtsection('EndToYear')

     c                   for       z = 1 to DeptElement -1
     c                   callp     updhtmlvar('Depart':DeptArray(z))
     c                   callp     wrtsection('Department')
     c                   endfor
     c                   callp     wrtsection('EndDepartment')

     c                   for       z = 1 to StatElement -1
     c                   callp     updhtmlvar('Status':StatArray(z))
     c                   callp     wrtsection('Status')
     c                   endfor
     c                   callp     wrtsection('EndStatus')

     c                   for       z = 1 to UserElement -1
     c                   callp     updhtmlvar('User':UserArray(z))
     c                   callp     wrtsection('User')
     c                   endfor
     c                   callp     updhtmlvar('YearX':
     c                             %subst(%char(%date()):1:4))
     c                   callp     wrtsection('EndUser')

     c                   for       z = 1 to YearElem -1
     c                   callp     updhtmlvar('Year':%char(YearArray(z)))
     c                   callp     wrtsection('ProjYear')
     c                   endfor
     c                   callp     wrtsection('EndProjYear')

     c                   for       z = 1 to AreaElement -1
     c                   callp     updhtmlvar('Area':AreaArray(z))
     c                   callp     wrtsection('Area')
     c                   endfor
     c                   callp     wrtsection('EndArea')

     c                   for       z = 1 to BusOwnElement -1
     c                   callp     updhtmlvar('BusOwn':BusOwnArray(z))
     c                   callp     wrtsection('BusOwner')
     c                   endfor

     C                   endsr
      *=====================================================================******
     c*  Endit
      *=====================================================================******
     C     Endit         Begsr
     c                   callp     wrtsection('EndHTML')
     c                   callp     wrtsection('*fini')
     C                   eval      *inlr = *on
     C                   return
     C                   endsr
