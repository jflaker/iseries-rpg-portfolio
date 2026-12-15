      *********************************************************************
      * PROGRAM DATE : 12/20/2002
      * AUTHOR       : Jeff Flaker
      * FUNCTION     : PROGRAM or FUNCTION level security
      *********************************************************************
      *  RPG ILE MODULE
      *
      *  Check the authority of a user to run a program or access a function
      *
      *  If the user is not in the file, they will be added with ALLOW='N'
      *
      *  If Allow is sent as 'Y' and the user is not in the file
      *    the user will be added with allow='Y'<--use this option with
      *    caution!!!!
      *
      *  If Type 'W' is passed, and user authority is 'N'
      *  this program will display a web page stating user isn't authorized
      *********************************************************************
      /COPY lntcgisrc/ilesrc,HSPECS
      /COPY lntcgisrc/ilesrc,HSPECSBND
      *********************************************************************
      *     File specs below here
     fpgmusrpf  uf a e           k disk    usropn
      *--------------------------------------------------------------------
      * Variables common to all CGIs
      *--------------------------------------------------------------------
      /COPY lntcgisrc/ilesrc,PROTOTYPEB
      /COPY lntcgisrc/ilesrc,USEC
      /COPY lntcgisrc/ilesrc,VARIABLES3
      *--------------------------------------------------------------------
      * Variables specific to this program
      *--------------------------------------------------------------------
     D Lib             s             10a   inz('*LIBL')
     D Fil             s             10a   inz('HTMLSRC')
     D Mbr             s             10a   inz('CHKAUTH')

     D WebUser         s             10a
      *=====================================================================****
      * PROLOG
      * Read remote browser request via "zhbGetInput" procedure
      *=====================================================================****
     c     *entry        Plist
     c                   Parm                    Pgm
     c                   Parm                    User
     c                   Parm                    AllowYN           1
     c                   Parm                    Type              1

     c                   if        type = 'W'
      /copy lntcgisrc/ilesrc,PROLOG3
     c                   endif
      *=====================================================================****
      * Mainline
      *=====================================================================****
     c     PgmUsrKey     klist
     c                   kfld                    User
     c                   kfld                    Pgm
     c                   open      pgmusrpf
      *------------------------------------------------
     c     PgmUsrKey     chain     Pgmusrpf
     c
     c                   if        not %found
      *----------------------------------------------
     c                   if        AllowYN = 'Y'
     c                   eval      Allow = AllowYN
     c                   else
     c                   eval      Allow = 'N'
     c                   endif

     c                   if        User <> ' ' and Pgm <> ' '
     c                   write     PGMUSRFM
     c                   endif
      *----------------------------------------------

     c                   else
     c                   if        Allow    <> 'Y' and Allow <> 'N'
     c                   eval      Allow = 'N'
     c                   update    PGMUSRFM
     c                   endif
      *----------------------------------------------
     c                   endif

     c                   if        type = 'W' and Allow = 'N'
     c                   exsr      HtmlSr
     c                   endif

     c                   exsr      EndIt
      *=====================================================================****
      *     This section only if FROM WEB or TYPE = 'W'
      *=====================================================================****
     C     HtmlSr        begsr
     C                   callp     gethtml(fil:lib:mbr)
     c                   exsr      RtvEnvVar
      * Get Today's Date
     c                   time                    hhmmss            6 0
      *---------------------------------------------------------------------
     c                   callp     updhtmlvar('USERID':USER)
     c                   callp     wrtsection('notallowed')
     c                   callp     wrtsection('*fini')
     C                   endsr
      *********************************************************************
      *    ENVironment Vars
      *********************************************************************
     C     RtvEnvVar     begsr
      * Use getenvp to get this server's protocol and name
     C                   eval      S_Protocol =getenv('SERVER_PROTOCOL':
     C                             qusec)
     C                   eval      S_Name     =getenv('SERVER_NAME':
     C                             qusec)
      *
     C                   endsr
      *********************************************************************
      *    END SubRoutine
      *********************************************************************
     c     EndIt         begsr
     c                   eval      AllowYN = Allow
     c                   eval      *inlr = *on
     c                   return
     C                   endsr
