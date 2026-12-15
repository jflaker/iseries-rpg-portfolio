      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH1707                                    |*
      *   DATE CREATED..:  2001-07-20                                |*
      *   S. R. NUMBER..:  MXK____361                                |*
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
      *   DATE MODIFIED.:  2002/07/24                                |*
      *   S. R. NUMBER..:  STONE                                      *
      *   CHANGED BY....:  Jeff Flaker                               |*
      *   DESCRIPTION...:  STONE -- Store number expansion           |*
      *                                                               *
      *   DATE MODIFIED.:  2004-01-29                                |*
      *   S. R. NUMBER..:  UPC Expansion                              *
      *   CHANGED BY....:  LXS                                       |*
      *   DESCRIPTION...:  Adjust report detail line for UPC length 15*
      *****************************************************************
     fwh1705pf  ip   e           k disk
     finvdpt    if   e           k disk
     fapsupp    if   e           k disk
     finvmst    if   e           k disk
     ftblstr    if   e           k disk
     freport    o    f  132        printer oflind(*inov)

     d inwhsa          s              4
     d infdta          s              8
     d intdta          s              8
     d inallc          s              7
     d inbadc          s              7
     d inskus          s              7

     d inwhs           s              4  0
     d infdt           s              8  0
     d intdt           s              8  0
     d inall           s              7  0
     d inbad           s              7  0
     d insku           s              7  0

     d pdpt            s              3  0
     d pd_name         s             15
     d pvno            s              6  0
     d pv_name         s             18

     d hhmm            s              4  0
     d hhmmss          s              6  0
     d today           s              8  0

     d dttl_ler        s              7  0
     d dttl_ver        s              7  0
     d fttl_ler        s              7  0
     d fttl_ver        s              7  0

     d *COMPANY*          s             16    inz('*COMPANY*        ')

     d                 ds
     d dptnam                        25
     d  d_name                       15    overlay(dptnam:1)

     d                 ds
     d asname                        35
     d  v_name                       18    overlay(asname:1)

     d                 ds
     d idescr                        30
     d  desc                         20    overlay(idescr:1)

     d                 ds
     d imlab1                        15
     d  size                         10    overlay(imlab1:1)

     d                 ds
     d imlab2                        15
     d  color                        10    overlay(imlab2:1)

     irwh1705
     i                                          wkdpt         l2
     i                                          wkvno         l1

     c                   if        *inl2
     c     wkdpt         chain     rinvdpt
     c                   if        not %found
     c                   eval      dptnam = *blanks
     c                   endif
     c                   eval      pdpt = wkdpt
     c                   eval      pd_name = d_name
     c                   endif

     c                   if        *inl1
     c     wkvno         chain     rapsupp
     c                   if        not %found
     c                   eval      asname = *blanks
     c                   endif
     c                   eval      pvno = wkvno
     c                   eval      pv_name = v_name
     c                   endif

     c     wksku         chain     rinvmst

     c                   eval      dttl_ler = dttl_ler + wkler
     c                   eval      dttl_ver = dttl_ver + wkver
     c                   eval      fttl_ler = fttl_ler + wkler
     c                   eval      fttl_ver = fttl_ver + wkver

     c                   except    detail

     c                   if        *inov
     c                   eval      pdpt = wkdpt
     c                   eval      pd_name = d_name
     c                   eval      pvno = wkvno
     c                   eval      pv_name = v_name
     c                   except    header
     c                   endif

     cl2                 except    d_total
     clr                 except    f_total
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhsa
     c                   parm                    infdta
     c                   parm                    intdta
     c                   parm                    inallc
     c                   parm                    inbadc
     c                   parm                    inskus

     c                   move      inwhsa        inwhs
     c                   move      infdta        infdt
     c                   move      intdta        intdt
     c                   move      inallc        inall
     c                   move      inbadc        inbad
     c                   move      inskus        insku

     c                   if        inwhs <> 9999
     c     inwhs         chain     rtblstr
     c                   else
     c                   eval      strnam = '*All Warehouses Selected'
     c                   endif

     c     *date         mult      10000.0001    today

     c                   time                    hhmmss
     c                   movel     hhmmss        hhmm

     c                   except    header

     c                   endsr

     oreport    e            header         1 01
     o                                            6 'WH1707'
     o                       *COMPANY*              73
     o                                          126 'Page'
     o                       page          z    132

     o          e            header         1
     o                       today               10 '    -  -  '
     o                       strnam              46
     o                                           64 'Pre-Ticketed'
     o                                           78 'Error Summary'
     o                                          126 'Time'
     o                       hhmm               132 '  :  '

     o          e            header         2
     o                       infdt               62 '    -  -  '
     o                                           67 'thru'
     o                       intdt               78 '    -  -  '

     o          e            header         1
     o                                          123 'Vendor'
     o                                          130 'LNT'

     o          e            header      0  0
     o                                           10 'Department'
     o                                           27 'Vendor'
     o                                           53 'SKU'
     o                                           62 'UPC'
     o                                           82 'Description'
     o                                           96 'Size'
     o                                          108 'Color'
     o                                          122 'Error'
     o                                          131 'Error'

     o          e            header         2
     o                                           20 '____________________'
     o                                           40 '____________________'
     o                                           60 '____________________'
     o                                           80 '____________________'
     o                                          100 '____________________'
     o                                          120 '____________________'
     o                                          132 '____________'

     o          e            detail         1
     o                       pdpt          zb     3
     o                       pd_name        b    19
     o                       pvno          zb    27
     o                       pv_name        b    46
     o                       wksku         z     54
upcexo****                   wkupc         z     69
upcexo                       wkupc         z     70
     o                       desc                91
     o                       size               102
     o                       color              113
     o                       wkver         z    122
     o                       wkler         z    131

     o          e            d_total        2
     o                                          113 '* Department Total:'
     o                       dttl_ver      zb   122
     o                       dttl_ler      zb   131

     o          e            f_total        2
     o                                          113 '*** Final Total:'
     o                       fttl_ver      z    122
     o                       fttl_ler      z    131

     o          e            f_total        2
     o                                          113 '** Number of Unique SKUs:'
     o                       insku         z    122

     o          e            f_total        2
     o                                          113 '** Total Cartons:'
     o                       inall         z    122

     o          e            f_total        2
     o                                          113 '** Total Cartons in error:'
     o                       inbad         z    122

     o          e            f_total     1  1
     o                                           71 'End of Report'
