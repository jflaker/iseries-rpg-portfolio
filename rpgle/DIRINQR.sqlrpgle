      *===============================================================*
      *===============================================================*
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *===============================================================*
      *===============================================================*
      *                                                               *
      *   PROGRAM NAME..: PCDIRINQR
      *   DATE CREATED..: 03/16/2004                                 |*
      *   WRITTEN BY....: Jeff Flaker                                |*
      *   DESCRIPTION...: STORE PC POS DIRECTORY LIST INQUIRY.        *
      *                                                              |*
      *===============================================================*
      *                   PROGRAM MODIFICATIONS LOG|                  *
      *===============================================================*
      *                                                               *
      *   DATE MODIFIED.:  2004/02/26                                  |*
      *   CHANGED BY....:  JEFF FLAKER                              | *
      *   DESCRIPTION...:  RE-WRITE of SS0740
      *                                                               *
      *===============================================================*
     fDIRINQD   CF   E             WORKSTN SFILE(STRSELS:STRRRN)
     f                                     SFILE(SYSSELS:SYSRRN)
     f                                     SFILE(DIRSELS:DIRRRN)
     f                                     SFILE(OBJSELS:OBJRRN)

     Ftblstr    iF   E           k disk
     Finpipl    iF   E           k disk
     Fposdirpf  iF   E           k disk
     d*===============================================================*
     d                SDS
     d  PGM                    1     10
     d  WSID                 244    253
     d  USER                 254    263

     d Prcnt           c                   const('%')
     d #Rcds           s              5  0
     d SqlStmt         s            512
     d Strnum4         s              4  0

     d  UpdDate        s               d
     d  #UpdDate       s              8  0
     d  UpdTime        s               t
     d  #UpdTime       s              8  0

     D HldStrRRN       s              5  0
     D HldSysRRN       s              5  0
     D HldDirRRN       s              5  0
     D HldObjRRN       s              5  0
     C*===============================================================*
     C* PROGRAM MAINLINE
     C*===============================================================*
     C     DirKey        KLIST
     C                   KFLD                    STRNUMBER
     C                   KFLD                    SYSNAME
     C                   KFLD                    HDIRPATH
      *----------------------------------------------------------------
     c                   dou       *in03
     c                   exsr      FillStrSfl
     c                   enddo

     c                   exsr      EndIt
     C********************************************************************
     C* Store Subfile
     C********************************************************************
     c     FillStrSfl    begsr
     c                   setoff                                       22

     c                   dou       *inlr
     c                   eval      *in23 = *on
     c                   write     StrSelC
     c                   eval      *in23 = *off
     c                   clear                   STRRRN
     c                   clear                   StrSelect
     c                   write     strselk
     c     *loval        setll     inpipl
     c                   read      inpipl
     c                   dow       not %eof(INPIPL)
     c                   eval      StrNumber = INSTOR
     c                   eval      Strnum4 = INSTOR
     c     strnum4       chain     tblstr
     c                   if        %found(tblstr) and strhdo = 'S'
     c                   eval      StrName = strnam
     C                   eval      STRRRN = STRRRN + 1
     C                   SETON                                        22
     C                   WRITE     STRSELS
     c                   endif
     c                   read      inpipl
     c                   enddo
     C                   SETON                                        21
     c                   if        HldStrRRN > 0
     c                   eval      StrRRN = HldStrRRN
     c                   else
     C                   eval      STRRRN = 1
     c                   endif

     C                   EXFMT     STRSELC

     C     *IN03         CASEQ     *ON           EndIt
     C     *IN06         CASEQ     *ON           SelectStrChg
     C                   ENDCS
     c                   enddo

     c                   endsr
     C********************************************************************
     C* Store Subfile Change
     C********************************************************************
     C     SelectStrChg  BEGSR

     c                   eval      HldStrRRN = CSRRRN
     c                   readc     StrSelS
     c                   dow       not %eof
     c                   if        StrSelect = 'X'
     c                   exsr      FillSysSfl
     c                   endif
     c                   readc     StrSelS
     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* System Subfile
     C********************************************************************
     C     FillSysSfl    BEGSR
     c                   setoff                                       22
     C/Exec Sql
     C+ DECLARE SysSelect CURSOR FOR
     C+   SELECT DISTINCT POSSYS FROM posdirpf
     C+    WHERE POSSTR = :StrNumber
     C+     ORDER BY POSSYS
     C/end-Exec
     c                   dou       *inLR
     C/Exec Sql
     C+ Open SysSelect
     C/end-Exec
     C/Exec Sql
     C+ Fetch SysSelect into :SysName
     C/end-Exec
     c                   eval      *in23 = *on
     c                   write     SysSelC
     c                   eval      *in23 = *off
     c                   clear                   SYSRRN
     c                   clear                   SysSelect
     c                   write     sysselk
     c                   dow       Sqlcod = 0
     C                   eval      SYSRRN = SYSRRN + 1
     C                   SETON                                        22
     C                   WRITE     SYSSELS
     C/Exec Sql
     C+ Fetch SysSelect into :SysName
     C/end-Exec
     c                   enddo
     c                   if        SYSRRN >= 1
     c                   eval      SYSRRN =  1
     c                   else
     c                   write     NoRecords
     c                   endif
     C                   SETON                                        21
     c                   if        HldSysRRN > 0
     c                   eval      SysRRN = HldSysRRN
     c                   else
     C                   eval      SysRRN = 1
     c                   endif
     C                   EXFMT     SYSSELC
     C/Exec Sql
     C+ close SysSelect
     C/end-Exec
     C     *IN03         CASEQ     *ON           EndIt
     C     *IN06         CASEQ     *ON           SelectSysChg
     C                   ENDCS

     C                   if        *in12 = *ON
     c                   eval      *in12 = *off
     c                   clear                   SysRRN
     c                   LeaveSr
     c                   endif

     c                   enddo
     C                   ENDSR
     C********************************************************************
     C* System subfile change
     C********************************************************************
     C     SelectSysChg  BEGSR

     c                   eval      HldSysRRN = CSRRRN
     c                   readc     SysSelS
     c                   dow       not %eof
     c                   if        SysSelect = 'X'
     c                   exsr      FillDirSfl
     c                   endif
     c                   readc     SysSelS
     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* Directory Subfile
     C********************************************************************
     C     FillDirSfl    BEGSR
     c                   setoff                                       22

     C/Exec Sql
     C+ DECLARE DIRSELECT CURSOR FOR
     C+   SELECT POSLUD, POSLUT, POSPTH, POSPTH FROM POSPATHSPF
     C+    WHERE POSSTR = :StrNumber and POSSYS = :SysName
     C+     ORDER BY POSPTH
     C/end-Exec
     c                   dou       *inlr
     C/Exec Sql
     C+ Open DirSelect
     C/end-Exec
     C/Exec Sql
     C+ Fetch DirSelect into :#UpdDate, :#UpdTime, :DirPath, :HDirPath
     C/end-Exec
     c                   eval      *in23 = *on
     c                   write     DirSelC
     c                   eval      *in23 = *off
     c                   clear                   DIRRRN
     c                   clear                   DirSelect
     c     *ISO          move      #UpdDate      UpdDate
     c     *ISO          move      #UpdTime      UpdTime
     c                   eval      Updated =
     c                              %char(UpdDate) + ' @ ' + %char(UpdTime)
     c                   write     dirselk
     c                   dow       Sqlcod = 0
     C                   eval      DIRRRN = DIRRRN + 1
     c     DirKey        chain     POSDIRPF
     c                   if        %found(posdirpf)
     c                   setoff                                       80
     c                   else
     c                   seton                                        80
     c                   endif
     C                   SETON                                        22
     C                   WRITE     DIRSELS
     C/Exec Sql
     C+ Fetch DirSelect into :#UpdDate, :#UpdTime, :DirPath, :HDirPath
     C/end-Exec
     c                   enddo
     C                   SETON                                        21
     c                   if        HldDirRRN > 0
     c                   eval      DirRRN = HldDirRRN
     c                   else
     C                   eval      DirRRN = 1
     c                   endif
     C                   EXFMT     DIRSELC

     C/Exec Sql
     C+ close DirSelect
     C/end-Exec
     C     *IN03         CASEQ     *ON           EndIt
     C     *IN06         CASEQ     *ON           SelectDirChg
     C                   ENDCS
     c                   if        *in12 = *on
     c                   eval      *in12 = *off
     c                   clear                   DirRRN
     c                   LeaveSr
     c                   endif

     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* Directory Subfile Change
     C********************************************************************
     C     SelectDirChg  BEGSR

     c                   clear                   error
     c                   eval      HldDirRRN = CSRRRN
     c                   readc     DirSelS
     c                   dow       not %eof
     c                   if        DirSelect = 'X'
     c                   exsr      FillObjSfl
     c                   endif
     c                   readc     DirSelS
     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* Object Subfile
     C********************************************************************
     C     FillObjSfl    BEGSR
     c                   setoff                                       22
     c                   clear                   OBJSLCT
     c                   clear                   error

     C/Exec Sql
     C+ DECLARE ObjSelect CURSOR FOR
     C+   SELECT POSLUD, POSLUT, POSOBN,
     C+          POSOBD, POSOBT, POSOBS FROM POSDIRPF
     C+    WHERE POSSTR = :StrNumber and POSSYS = :SysName
     C+          AND POSPTH = :HDIRPATH
     C+     ORDER BY POSOBN
     C/end-Exec
     c                   dou       *inlr
     C/Exec Sql
     C+ Open ObjSelect
     C/end-Exec
     C/Exec Sql
     C+ FETCH OBJSELECT INTO :#UpdDate, :#UpdTime,
     C+ :HObjName, :ObjDate, :ObjTime, :ObjSize
     C/end-Exec
     c                   eval      *in23 = *on
     c                   write     ObjSelC
     c                   eval      *in23 = *off
     c                   clear                   OBJSLCT
     c                   clear                   OBJRRN
     c     *ISO          move      #UpdDate      UpdDate
     c     *ISO          move      #UpdTime      UpdTime
     c                   eval      DirPathScr = DirPath
     c                   eval      Updated =
     c                              %char(UpdDate) + ' @ ' + %char(UpdTime)
     c                   write     objselk
     c                   dow       Sqlcod = 0
     C                   eval      OBJRRN = OBJRRN + 1
     c                   movel     HObjName      ObjName
     C                   SETON                                        22
     C                   WRITE     OBJSELS
     C/Exec Sql
     C+ FETCH OBJSELECT INTO :#UpdDate, :#UpdTime,
     C+ :HObjName, :ObjDate, :ObjTime, :ObjSize
     C/end-Exec
     c                   enddo
     C                   SETON                                        21
     c                   eval      OBJRRN = 1
     C                   EXFMT     OBJSELC

     C/Exec Sql
     C+ close ObjSelect
     C/end-Exec
     C     *IN03         CASEQ     *ON           EndIt
     C     *IN06         CASEQ     *ON           SelectObjChg
     C                   ENDCS

     c                   if        *in12 = *on
     c                   eval      *in12 = *off
     c                   clear                   ObjRRN
     c                   LeaveSr
     c                   endif

     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* Directory Subfile Change
     C********************************************************************
     C     SelectObjChg  BEGSR

     c                   clear                   error
     c                   eval      HldObjRRN = CSRRRN
     c                   readc     ObjSelS

     c                   dow       not %eof
     c                   if        OBJSLCT =  'X'
     c                   call      'DIRINQRPT'
     C                   PARM                    STRNUMBER
     c                   parm                    SYSNAME
     C                   PARM                    HDIRPATH
     C                   PARM                    HObjName
     C                   EVAL      ERROR = 'REPORT HAS PRINTED'
     c                   endif

     c                   readc     ObjSelS
     c                   enddo

     C                   ENDSR
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
