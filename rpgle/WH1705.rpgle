      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH1705                                    |*
      *   DATE CREATED..:  2001-07-20                                |*
      *   S. R. NUMBER..:  mxk____361                                |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  QC PreTicket analysis                     |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *                                                               *
      *   stand alone rpgile program                                  *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.:2002/07/25                               |*
      *   S. R. NUMBER..:stone                                       |*
      *   CHANGED BY....:Jeff FLaker                              |*
      *   DESCRIPTION...:STONE                                       |*
      *                                                               *
      *****************************************************************
     fwh1705fm  cf   e             workstn
     finvcal    if   e           k disk
     fwhsdft    if   e           k disk
     fmenuctl   if   e             disk

     d err             s             60    dim(2) ctdata perrcd(1)

     d inwhs           s              4  0
     d inwhsa          s              4
     d infdta          s              8
     d intdta          s              8
     d inkill          s              1


     c                   dou       error = *blanks
     c                   exfmt     scrn0

     c                   if        *inkc
     c                   eval      inkill = 'Y'
     c                   eval      *inlr  = '1'
     c                   return
     c                   endif

     c                   eval      *in61 = '0'
     c                   eval      *in62 = '0'
     c                   clear                   error

     c                   exsr      checkdt
     c                   enddo

     c                   exsr      checkwhs

     c                   move      inwhs         inwhsa
     c                   move      infdt         infdta
     c                   move      intdt         intdta

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Check date range
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     checkdt       begsr

     c                   do

     c     infdt         setll     datecl
     c                   if        not %equal
     c                   eval      *in61 = '1'
     c                   eval      error = err(1)
     c                   leave
     c                   endif

     c     intdt         setll     datecl
     c                   if        not %equal
     c                   eval      *in62 = '1'
     c                   eval      error = err(1)
     c                   leave
     c                   endif

     c                   if        infdt > intdt
     c                   eval      *in61 = '1'
     c                   eval      *in62 = '1'
     c                   eval      error = err(2)
     c                   leave
     c                   endif

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Check warehouse
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     checkwhs      begsr

     c                   if        allwhs = 'Y'
     c                   eval      inwhs = 9999

     c                   else

     c                   call      'GETSTR'
     c                   parm                    inwhs

7947 c                   if        inwhs <> *hival

 ""  c     inwhs         setll     rwhsdft
 ""  c                   if        not %equal
 ""  c                   eval      inkill = 'Y'
 ""  c                   eval      *inlr  = '1'
 ""  c                   return
 ""  c                   endif

 ""  c                   else

 ""  c                   call      'GETWHS'
 ""  c                   parm                    inwhs
 ""  c                   parm                    inkill

 ""  c                   if        inkill = 'Y'
 ""  c                   eval      *inlr  = '1'
 ""  c                   return
 ""  c                   endif
 ""  c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhsa
     c                   parm                    infdta
     c                   parm                    intdta
     c                   parm                    inkill

     c                   read      rmenuctl

     c                   endsr
**
Invalid date entered. Try again.                            01
From date cannot be greater than to date.                   02
