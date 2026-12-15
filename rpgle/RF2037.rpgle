      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RF2037                                    |*
      *   DATE CREATED..:  2001-05-04                                |*
      *   S. R. NUMBER..:  mxk____264                                |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Pallet putaway program                    |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      * -- stand alone program --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-06-25                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                   RFPIKPF                                     *
      *                                                               *
      *   DATE MODIFIED.: 2002-07-23                                 |*
      *   S. R. NUMBER..: STRCONVJDA                                 |*
      *   CHANGED BY....: AXT                                        |*
      *   DESCRIPTION...: Remove 3-digit store#                      |*
      *****************************************************************
     frf2037fm  cf   e             workstn
     frfwrkh    uf   e           k disk
     frfwrkdl2  if   e           k disk
     fwhsloc    uf   e           k disk
     fwhssku    if   e           k disk
     fwhsupc    if   e           k disk
     frfpikl6   if   e           k disk
     fwhsdft    if   e           k disk    usropn
     frfaudtpf  o    e             disk

     d err             s             19    dim(20) ctdata perrcd(1)

stoned inwhs           s              4  0
     d killpgm         s              1
     d today           s              8  0
     d inpid           s              9  0

     d find            s              1
     d action          s              1

     d                sds
     d  wsid                 244    253
     d  user                 254    263

     c                   eval      *in67 = '0'
     c                   eval      *in68 = '0'
     c                   eval      *in91 = '0'
     c                   eval      *in92 = '1'
     c                   eval      find  = '0'
     c                   eval      inlbl = 0
     c                   eval      inloc = *blanks
     c                   eval      toloc = *blanks
     c                   eval      error = err(1)
     c                   dou       error = *blanks
     c                   exfmt     scrn1

     c                   if        *inka
     c                   eval      *inlr = '1'
     c                   return
     c                   endif

     c                   eval      *in50 = '0'
     c                   eval      error = *blanks

     c                   exsr      edit_pid
     c                   enddo

     c                   if        %subst(wrtlc:1:2) = '11' or
     c                             %subst(wrtlc:3:2) = '99'
     c                   eval      toloc = *blanks
     c                   eval      find = '1'
     c                   call      'RF2038'
     c                   parm                    inwhs
     c                   parm                    toloc
     c                   parm                    action
     c                   if        action = '1'
     c                   eval      *inlr = '1'
     c                   return
     c                   endif
     c                   else
     c                   eval      toloc = wrtlc
     c                   endif

     c                   exsr      get_loc
     c                   exsr      putitaway
     c                   exsr      writeaudit

     c                   if        %subst(inloc:1:2) = '10'
     c                   eval      *inlr = '1'
     c                   return
     c                   endif
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Edit pallet ID entered/scanned
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     edit_pid      begsr

     c                   z-add     inlbl         inpid

     c                   do

     c     wrk_key       setll     rrfwrkh
     c                   if        not %equal
     c                   eval      *in50 = '1'
     c                   eval      error = err(2)
     c                   leave
     c                   endif

     c     wrk_key       chain     rrfwrkd
     c     upc_key       chain     rwhsupc
     c                   if        not %found
     c                   eval      *in50 = '1'
     c                   eval      error = err(3)
     c                   leave
     c                   endif

     c     wrk_key       chain  (n)rrfwrkh

     c                   select

     c                   when      wrsts = 'P'
     c                   if        wralt = *blanks
     c                   eval      toloc = wrtlc
     c                   else
     c                   eval      toloc = wralt
     c                   endif
     c     pik_key       setll     rrfpik
     c                   if        %equal
     c                   eval      *in50 = '1'
     c                   eval      error = err(4)
     c                   else
     c                   eval      *in50 = '1'
     c                   eval      error = err(5)
     c                   endif
     c                   leave

     c                   when      wrsts = 'M'
     c                   eval      *in50 = '1'
     c                   eval      error = err(6)
     c                   leave

     c                   when      wrsts = 'O'
     c                   eval      *in50 = '1'
     c                   eval      error = err(7)
     c                   leave

     c                   when      wrsts = 'V'
     c                   eval      *in50 = '1'
     c                   eval      error = err(8)
     c                   leave

     c                   endsl

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get putaway location
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_loc       begsr

     c                   eval      *in67 = '1'
     c                   eval      *in91 = '1'
     c                   eval      *in92 = '0'
     c                   eval      error = err(9)
     c                   dou       error = *blanks
     c                   exfmt     scrn1

     c                   if        *inka
     c                   eval      *inlr = '1'
     c                   return
     c                   endif

     c                   eval      *in68 = '1'

     c                   eval      *in51 = '0'
     c                   eval      error = *blanks

     c                   select
     c                   when      *inkd
     c                   eval      find  = '1'
     c                   eval      inloc = *blanks
     c                   call      'RF2038'
     c                   parm                    inwhs
     c                   parm                    toloc
     c                   parm                    action
     c                   eval      error = err(9)
     c                   if        action = '1'
     c                   eval      find = '0'
     c                   eval      *in51 = '1'
     c                   eval      error = err(17)
     c                   endif
     c                   if        action = '2'
     c                   eval      find = '0'
     c                   eval      *in51 = '1'
     c                   eval      error = err(18)
     c                   endif
     c                   when      *inkh
     c                   call      'RF0931'
     c                   parm                    inwhs
     c                   parm                    toloc
     c                   eval      toloc = *blanks
     c                   eval      find = '1'
     c                   eval      inloc = *blanks
     c                   call      'RF2038'
     c                   parm                    inwhs
     c                   parm                    toloc
     c                   parm                    action
     c                   eval      error = err(9)
     c                   if        action = '1'
     c                   eval      find = '0'
     c                   eval      *in51 = '1'
     c                   eval      error = err(17)
     c                   endif
     c                   if        action = '2'
     c                   eval      find = '0'
     c                   eval      *in51 = '1'
     c                   eval      error = err(18)
     c                   endif
     c                   when      *inkf
     c                   call      'RF0932'
     c                   parm                    inwhs
     c                   parm                    toloc
     c                   eval      inloc = toloc
     c                   other
     c                   exsr      edit_loc
     c                   endsl

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Edit putaway location
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     edit_loc      begsr

     c                   if        find = '1'
     c                   if        inloc <> toloc
     c                   eval      *in51 = '1'
     c                   eval      error = err(16)
     c                   endif
     c                   leavesr
     c                   endif

     c     loc_key_1     chain  (n)rwhsloc
     c                   if        not %found
     c                   eval      *in51 = '1'
     c                   eval      error = err(10)
     c                   leavesr
     c                   endif

     c                   if        wlapyn = 'N'
     c                   eval      *in51 = '1'
     c                   eval      error = err(11)
     c                   leavesr
     c                   endif

     c                   if        whocyn = 1
     c                   eval      *in51 = '1'
     c                   eval      error = err(12)
     c                   leavesr
     c                   endif

     c                   if        whocyn = 4
     c                   eval      *in51 = '1'
     c                   eval      error = err(20)
     c                   leavesr
     c                   endif

     c                   if        whocyn = 3 or whpipr <> 0
     c                   eval      *in51 = '1'
     c                   eval      error = err(13)
     c                   leavesr
     c                   endif

     c                   select
     c                   when      whocyn = 2 and inloc <> toloc
     c                   eval      *in51 = '1'
     c                   eval      error = err(14)
     c                   leavesr
     c                   when      %subst(wrtlc:3:2) = '99' and
     c                             %subst(inloc:1:2) = '10'
     c                   if        whocyn = 2
     c                   eval      *in51 = '1'
     c                   eval      error = err(14)
     c                   leavesr
     c                   endif
     c                   if        inloc <> toloc
     c                   eval      *in51 = '1'
     c                   eval      error = err(16)
     c                   leavesr
     c                   endif
     c                   when      %subst(wrtlc:1:2) = '11' and
     c                             %subst(inloc:1:2) = '10'
     c                   if        whocyn = 2
     c                   eval      *in51 = '1'
     c                   eval      error = err(14)
     c                   leavesr
     c                   endif
     c                   if        inloc <> toloc
     c                   eval      *in51 = '1'
     c                   eval      error = err(16)
     c                   leavesr
     c                   endif
     c                   when      %subst(wrtlc:1:2) = '10' and
     c                             %subst(inloc:1:2) = '10'
     c                   if        whocyn <> 2
     c                   eval      *in51 = '1'
     c                   eval      error = err(15)
     c                   leavesr
     c                   endif
     c                   if        inloc <> toloc
     c                   eval      *in51 = '1'
     c                   eval      error = err(16)
     c                   leavesr
     c                   endif
     c                   endsl

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Put pallet away
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     putitaway     begsr

     c     wrk_key       chain     rrfwrkh

     c                   if        inloc <> wrtlc
     c                   eval      wralt =  inloc
     c                   endif

     c                   eval      wrsts = 'P'
     c                   eval      wrpau = user
     c                   eval      wrpad = today
     c                   time                    wrpat
     c                   except    hed_out

     c                   if        %subst(toloc:1:2) = '10' and
     c                             %subst(inloc:1:2) = '11'
     c     loc_key_2     chain     rwhsloc
     c                   if        %found and whocyn = 2
     c                   eval      whocyn = 0
     c                   except    loc_out
     c                   endif
     c                   endif

     c                   call      'RF0901'
     c                   parm                    inwhs
     c                   parm                    inpid
     c                   parm                    inloc

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Write an audit record
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     writeaudit    begsr

     c                   eval      auflc = wrwhs
     c                   eval      autlc = wrwhs
     c                   eval      ausku = inumbr
     c                   eval      auupc = wrupc
     c                   eval      auqty = wrqty
     c                   eval      aucpk = wrcpk
     c                   eval      aufsl = wrflc
     c                   eval      autsl = inloc
     c                   move      wrbch         aubch
     c                   eval      aupid = wrpid
     c                   eval      aupgm = 'RF2037'
     c                   eval      auusr = user
     c                   eval      auwst = wsid
7303 c                   eval      audat = today
4385 c                   time                    autim
4385
4385 c                   write     rrfaudt

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     wrk_key       klist
     c                   kfld                    inwhs
     c                   kfld                    inpid

     c     upc_key       klist
     c                   kfld                    inwhs
     c                   kfld                    wrupc

     c     sku_key       klist
     c                   kfld                    inwhs
     c                   kfld                    inumbr

     c     pik_key       klist
     c                   kfld                    inwhs
     c                   kfld                    toloc

     c     loc_key_1     klist
     c                   kfld                    inwhs
     c                   kfld                    inloc

     c     loc_key_2     klist
     c                   kfld                    inwhs
     c                   kfld                    toloc

     c                   open      whsdft

     c                   call      'GETSTR'
     c                   parm                    inwhs

stonec                   if        inwhs  <> *hival

 ""  c     inwhs         setll     rwhsdft
 ""  c                   if        not %equal
 ""  c                   eval      *inlr = '1'
 ""  c                   return
 ""  c                   endif

 ""  c                   else

 ""  c                   call      'GETWHS'
 ""  c                   parm                    inwhs
 ""  c                   parm                    killpgm
 ""  c                   if        killpgm = 'Y'
 ""  c                   eval      *inlr = '1'
 ""  c                   return
 ""  c                   endif

 ""  c                   endif

 ""  c     inwhs         chain     rwhsdft
     c                   close     whsdft

     c     *date         mult      10000.0001    today

     c                   endsr

     orwhsloc   e            loc_out
     o                       whocyn

     orrfwrkh   e            hed_out
     o                       wralt
     o                       wrsts
     o                       wrpau
     o                       wrpad
     o                       wrpat
**
Scan Label              1
Label not Found         2
Invalid UPC in File     3
Picked-DON'T PUTWAY     4
Already Putaway         5
Internal Move Pallt     6
Pallet Still Open       7
Pallet was Voided       8
Scan  Location          9
Invalid  Location       10
Putaway not Allowed     11
Location Occupied       12
In Cycle Count Sts      13
Location Reserved       14
Location Not Resrvd     15
Wrong Location          16
No Slot Selected        17
No Slots Available      18
Unsuccessful            19
Adjacent Slot           20
