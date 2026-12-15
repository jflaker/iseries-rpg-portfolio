     F********************************************************************
     F*  Program:       PMSMAINTW                                        |
     F*  Name:          PMSMAINTW
     F*  Written By:    Jeff Flaker                                      |
     F*  Date Written:  |07|10|2003|                                     |
     F*  Description:   Maintenance of PMSSTSPF, PMSUSRPF and PMSDPTPF
     F********************************************************************
      /COPY lntcgisrc/ilesrc,HSPECS
      /COPY lntcgisrc/ilesrc,HSPECSBND
      ********************************************************************
     FPMSUSRPF  IF   E           K DISK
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
     D MenuName        s             64
     D Session         s             64
     D return          s            250
     D DPTUSER         s             10

     D Lib             s             10    inz('*LIBL')
     D Fn              s             10    inz('HTMLSRC')
     D Mbr             s             10    inz('PMSMAINTH')
      *--------------------------------------------------------------------
      * Prolog common to CGI programs
      * -Receive input from the remote browser
      *--------------------------------------------------------------------
      /copy lntcgisrc/ilesrc,prolog3
      *--------------------------------------------------------------------
     C********************************************************************
     C                   callp     gethtml(fn:lib:mbr)
      * Use getenvp to get this server's protocol
     C                   eval      S_Protocol =getenv('SERVER_PROTOCOL':
     C                             qusec)
     c                   callp     updHtmlVar('PROTOCOL':S_Protocol)

     c                   exsr      $Input
     C********************************************************************
     C* MAIN PROGRAM
     c********************************************************************
     C                   open      PMSUSRPF                             99

     c                   callp     updHtmlVar('MenuName':MenuName)
     c                   callp     updHtmlVar('Session':Session)
     c                   callp     updHtmlVar('DPTUSER':DPTUSER)
     c                   callp     wrtsection('TOP')
     c                   callp     wrtsection('FILEMENU')

     C                   if        pddept = 'MIS'
     c                   callp     wrtsection('CONTROLOPT')
     C                   endif

     c                   callp     wrtsection('RESOURCEOPT')
     c                   callp     wrtsection('REQTYPEOPT')

     c                   callp     wrtsection('BOTTOM')
     C                   eval      return ='http://*REDACTED*/home/promis.asp'
     c                   callp     updHtmlVar('RETURN':return)
     c                   callp     wrtsection('ENDHTML')
     c                   callp     wrtsection('ENDBAR')
     c                   callp     wrtsection('*fini')

     c                   exsr      endit
     C********************************************************************
     C* Get Incoming Variables
     C********************************************************************
     C     $Input        begsr
     c                   eval      MenuName  = ZhbGetVar('MenuName')
     c                   eval      Session   = ZhbGetVar('Session')
     c                   eval      DPTUSER   = ZhbGetVarUpper('DPTUSER')
     c                   call      'CHKCGIKEY'
     c                   parm                    DptUser
     c                   parm                    Session
     c                   parm                    MenuName
     c                   if        Session = ' '
     c                   exsr      endit
     c                   endif
     C     DPTUSER       chain     pmsusrpf
     c     EndInput      endsr
     C********************************************************************
     C* END OF JOB ROUTINE
     C********************************************************************
     C     endit         begsr
     C                   seton                                        lr
     C                   return
     C                   endsr
