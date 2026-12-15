      *===============================================================*
      *===============================================================*
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *===============================================================*
      *===============================================================*
      *                                                               *
      *   PROGRAM NAME..: DIRINQRPT                                  |*
      *   DATE CREATED..: 03/23/2004                                 |*
      *   WRITTEN BY....: Jeff Flaker                                |*
      *   DESCRIPTION...: STORE PC DIRECTORY COMPARE REPORT
      *                                                              |*
      *===============================================================*
     FPOSDIRPF  IF   E           K DISK
     Finpipl    IF   E           K DISK
     Ftblstr    IF   E           K DISK
     Fmenuctl   IF   E             DISK

     FDirReport O    f   80        PRINTER oflind(*inof)
     D*===============================================================*
     d FileNotFound    c                   '*Object Not Found In Store*'
     d NoInfo          c                   'No Data for this Store'
     d Dashes          s             80

     d TimeNow         s               t
     d DateNow         s               d

     d DateStars       s              2
     d TimeStars       s              2
     d SizeStars       s              2

     d Str4            s              4  0
     d BaseStrNum      s              5  0
     d BaseSystem      s             15
     d BasePath        s            512
     d RptPath         s             72
     d BaseObj         s            256
     d RptObj          s             72
     d BaseObjDate     s             10
     d BaseObjTime     s              6
     d BaseObjSize     s             11  0

     d CompStore       s              5  0
     d CompObj         s            256
     d CompObjDate     s             10
     d CompObjTime     s              6
     d CompObjSize     s             11  0

      /COPY lntsrc/lntsrcile,QCMDEXCPR
     C*===============================================================*
     C* Mainline
     C*===============================================================*

     c                   exsr      Details
     c                   exsr      EndIt

      *===============================================================*
      * Process Detail
      *===============================================================*
     C     Details       BEGSR

     c     BaseKey       chain     POSDIRPF
     c                   eval      BaseObjTime = POSOBT
     c                   eval      BaseObjDate = POSOBD
     c                   eval      BaseObjSize = POSOBS

     c                   except    Heading
     c                   read      inpipl
     c                   dow       not %eof(inpipl)
     c                   eval      Str4 = Instor

     c   OF              except    Heading
     c   OF              eval      *inof = *off

     c     str4          chain     tblstr
     c                   if        %found(tblstr) and STRHDO = 'S' and
     c                             Instor <> BaseStrNum
     c     instor        chain     posdirpf
     c                   if        not %found(posdirpf)
     c                   except    NoData
     c                   else

     c     DirKey        chain     posdirpf
     c                   if        not %found
     c                   except    NoObject

     c                   else

     c                   clear                   DateStars
     c                   clear                   TimeStars
     c                   clear                   SizeStars
     c                   If        BaseObjDate <> POSOBD
     c                   eval      DateStars = '**'
     c                   endif
     c                   if        BaseObjTime <> POSOBT
     c                   eval      TimeStars = '**'
     c                   endif
     c                   if        BaseObjSize <> POSOBS
     c                   eval      SizeStars = '**'
     c                   endif
     c                   except    Detail
     c                   endif
     c                   endif
     c                   endif

     c                   read      inpipl
     c                   enddo

     C                   ENDSR
      *===============================================================*
      * Initialize SR
      *===============================================================*
     C     *inzsr        BEGSR

     C     *ENTRY        PLIST
     C                   PARM                    BaseStrNum
     c                   parm                    BaseSystem
     C                   PARM                    BasePath
     C                   PARM                    BaseObj

     C     DirKey        KLIST
     C                   KFLD                    instor
     C                   KFLD                    BaseSystem
     C                   KFLD                    BasePath
     C                   KFLD                    BaseObj
     C     BaseKey       KLIST
     C                   KFLD                    BaseStrNum
     C                   KFLD                    BaseSystem
     C                   KFLD                    BasePath
     C                   KFLD                    BaseObj

     c                   eval      RptPath = BasePath
     c                   eval      RptObj  = BaseObj

     c                   eval      Dashes = '--------------------' +
     c                                      '--------------------' +
     c                                      '--------------------' +
     c                                      '--------------------'

     C                   time                    DateNow
     C                   time                    TimeNow
     c                   eval      Cmd = 'OVRPRTF FILE(*PRTF) PAGRTT(0)' +
     c                             ' OVRSCOPE(*JOB)'
     c                   callp     qcmdexc(Cmd:CmdLen)

     c     1             setll     menuctl
     C                   read      MENUCTL

     C                   ENDSR
      *===============================================================*
      * END PROGRAMr
      *===============================================================*
     C     ENDIT         BEGSR
     c                   except    EndOfRpt
     c                   eval      cmd = 'DLTOVR FILE(*PRTF) LVL(*JOB)'
     c                   callp     qcmdexc(Cmd:CmdLen)
     C                   EVAL      *INLR = *ON
     C                   RETURN
     C                   ENDSR
     C*===============================================================*
     ODirReport E            Heading
     O                                            9 'DIRINQRPT'
     O                       ctlctr              60
     O                       DateNow             80

     ODirReport E            Heading
     O                                            6 'Store:'
     O                       BaseStrNum    J     13
     O                                           47 'PC Directory Comparison'
     O                                           54 'Report'
     O                       TimeNow             80

     ODirReport E            Heading
     O                                            7 'System:'
     O                       BaseSystem          23

     ODirReport E            Heading
     O                                            5 'Path:'
     O                       RptPath             80

     ODirReport E            Heading
     O                                            7 'Object:'
     O                       RptObj              80

     ODirReport E            Heading
     O                       BaseObjDate         18
     O                       BaseObjTime         28
     O                       BaseObjSize   3     43

     ODirReport E            Heading
     O                                            5 'Store'
     O                                           12 'Date'
     O                                           27 'Time'
     O                                           43 'Size'

     ODirReport E            Heading
     O                       Dashes              80

     ODirReport E            Detail
     O                       instor               5
     O                       POSOBD              18
     O                       DateStars           20
     O                       POSOBT              27
     O                       TimeStars           29
     O                       POSOBS        3     43
     O                       SizeStars           45

     ODirReport E            NoData
     O                       Instor               5
     O                       NoInfo              +3

     ODirReport E            NoObject
     O                       instor               5
     O                       FileNotFound        +3

     ODirReport E            EndOfRpt
     O                                           80 '**** END OF REPORT ****'
