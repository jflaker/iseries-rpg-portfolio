      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WHS502                                    |*
      *   DATE CREATED..:  1997-02-07                                |*
      *   S. R. NUMBER..:  6475                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Putaway/Pick history report               |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *    Stand alone ILE program                                    *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 1998-01-07                                 |*
      *   S. R. NUMBER..: 7303                                       |*
      *   CHANGED BY....: *REDACTED*                                    |*
      *   DESCRIPTION...: Y2K Mods                                   |*
      *                                                               *
      *                                                               *
      *   DATE MODIFIED.: 1999-05-20                                 |*
      *   S. R. NUMBER..: 8641                                       |*
      *   CHANGED BY....: SXC
      *   DESCRIPTION...: FIX TIMESTAMP ERROR                        |*
      *                                                               *
      *   DATE MODIFIED.: 2002-03-19                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JXF
      *   DESCRIPTION...: store number expansion                     |*
      *-PROJECT UPCCONVJDA
      * 01/26/2004 UPC EXPANSION PROJECT K SMALL
      * ________________________________________
      *****************************************************************
     finvcal    if   e           k disk
     frfwrkhl4  if   e           k disk
     frfwrkdl2  if   e           k disk
     frfpikhs   if   e           k disk
     fwhs501pf  o    e             disk
      *****************************************************************
stoned in_whs          s              4
     d in_fdt          s              8
     d in_tdt          s              8
     d in_tol          s              3
     d in_boundry      s              1

     d from_date       s              8  0
     d to_date         s              8  0
     d tolerance       s              3  0
     d pa_week         s              2  0
     d total_qty       s              5  0

     d pa_date         s               d   datfmt(*ISO)
     d pk_date         s               d   datfmt(*ISO)

     d                 ds
     d datlit                        35
     d  first_3                       3    overlay(datlit:1)

     c     wrkh_key      setll     rrfwrkh
     c     wkwhs         reade     rrfwrkh                                21
     c                   dow       not *in21

     c                   if        wrpad > to_date
     c                   leave
     c                   end

     c     wrpad         chain     datecl                             49
     c                   eval      wkpal   = first_3
     c                   eval      pa_week = datwky

     c     *ymd          move      wrpad         pa_date
     c                   move      pa_date       wkpad

     c                   if        wralt <> '        '
     c                   eval      wkslt = wralt
     c                   else
     c                   eval      wkslt = wrtlc
     c                   end

     c     wrkd_key      chain     rrfwrkd                            49
     c                   if        not *in49
     c                   eval      wkupc = wrupc
     c                   eval      wkpaq = wrcpk * wrqty
     c                   else
     c                   clear                   wkupc
     c                   clear                   wkpaq
     c                   end

     c                   eval      wkseq = wkseq + 1

     c                   exsr      get_picks

     c     wkwhs         reade     rrfwrkh                                21
     c                   end

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get all picks related to this put away
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_picks     begsr

     c                   eval      total_qty = wkpaq

     c                   clear                   wkpkd
     c                   clear                   wkpkq
     c                   clear                   wkpkl
     c                   clear                   pk_date

     c     pkhst_key1    setll     rrfpikh
     c     pkhst_key2    reade     rrfpikh                                22
     c                   dow       not *in22

     c                   if        total_qty <= 0
     c                   leave
     c                   end

     c     pkpdt         chain     datecl                             49
     c                   eval      wkpkl = first_3

     c     *ymd          move      pkpdt         pk_date
     c                   move      pk_date       wkpkd

     c                   eval      wkpkq = pkcpk * pkpik

     c     pk_date       subdur    pa_date       wkday:*D
     c                   if        wkday < 0
     c                   eval      wkday = wkday * -1
     c                   end

     c                   if        wkday <= tolerance

     c                   select
     c                   when      in_boundry = 'W'
     c                   if        pa_week = datwky
     c                   write     rwhs501
     c                   end
     c                   when      in_boundry = 'O'
     c                   if        pa_week = datwky - 1
     c                   write     rwhs501
     c                   end
     c                   other
     c                   write     rwhs501
     c                   endsl

     c                   end

     c                   eval      total_qty = total_qty - wkpkq

     c     pkhst_key2    reade     rrfpikh                                22
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One Time Routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    in_whs
     c                   parm                    in_fdt
     c                   parm                    in_tdt
     c                   parm                    in_tol
     c                   parm                    in_boundry

     c     wrkh_key      klist
     c                   kfld                    wkwhs
     c                   kfld                    from_date

     c     pkhst_key1    klist
     c                   kfld                    wkwhs
     c                   kfld                    wkslt
     c                   kfld                    wkupc
     c                   kfld                    wrpad

     c     pkhst_key2    klist
     c                   kfld                    wkwhs
     c                   kfld                    wkslt
     c                   kfld                    wkupc

     c     wrkd_key      klist
     c                   kfld                    wkwhs
     c                   kfld                    wrpid

     c                   move      in_whs        wkwhs
     c                   move      in_fdt        from_date
     c                   move      in_tdt        to_date
     c                   move      in_tol        tolerance

     c                   endsr
