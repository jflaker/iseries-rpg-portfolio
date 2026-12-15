      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH1706                                    |*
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
      *   DATE MODIFIED.:  2002-05-17                                |*
      *   S. R. NUMBER..:  STONE                                     |*
      *   CHANGED BY....:  LXS                                       |*
      *   DESCRIPTION...:  Store Number expansion - files INAUDDPF   |*
      *                    and INAUDHST.                             |*
      *
      *   DATE MODIFIED.:  2002-07-24                                |*
      *   S. R. NUMBER..:  STONE                                     |*
      *   CHANGED BY....:  Jeff FLaker                               |*
      *   DESCRIPTION...:  Store Number expansion
      *
      *   DATE MODIFIED.:  2004-01-29                                |*
      *   S. R. NUMBER..:  UPC Expansion                             |*
      *   CHANGED BY....:  LXS                                       |*
      *   DESCRIPTION...:  Re-compile only.                           *
      *                                                               *
      *****************************************************************
     finauddl2  if   e           k disk
     finaudhle  if   e           k disk
     finvmst    if   e           k disk
     fwh1705pf  uf a e           k disk
     fwh1705a   if a e           k disk
     fwh1705b   if a e           k disk
     fwh1705c   if a e           k disk

     d inwhsa          s              4
     d infdta          s              8
     d intdta          s              8
     d inall           s              7
     d inbad           s              7
     d insku           s              7

     d inwhs           s              4  0
     d infdt           s              8  0
     d intdt           s              8  0

     d ia              s              7  0
     d ib              s              7  0
     d ic              s              7  0

     c                   exsr      dtl
     c                   exsr      hst

     c                   move      ia            inall
     c                   move      ib            inbad
     c                   move      ic            insku
     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- INAUDDPF
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     dtl           begsr

     c     d_key         setll     rinaudd
     c     inwhs         reade     rinaudd
     c                   dow       not %eof

     c                   if        ibdat > intdt
     c                   leavesr
     c                   endif

     c     iblbr         setll     rwh1705a
     c                   if        not %equal
     c                   eval      ia = ia + 1
     c                   eval      aalbr = iblbr
     c                   write     rwh1705a
     c                   endif

     c                   if        ibapt <> ' ' and
     c                             ibept <> ' ' and
     c                             ibapt <> ibept

     c     ibsku         chain     rinvmst
     c                   if        %found

     c     w_key         chain     rwh1705
     c                   if        %found
     c                   if        ibapt = 'Y'
     c                   eval      wkver = wkver + 1
     c                   else
     c                   eval      wkler = wkler + 1
     c                   endif
     c                   except

     c                   else

     c                   eval      wkdpt = idept
     c                   eval      wkvno = ibvno
     c                   eval      wksku = ibsku
     c                   eval      wkupc = ibupc
     c                   if        ibapt = 'Y'
     c                   eval      wkver = 1
     c                   eval      wkler = 0
     c                   else
     c                   eval      wkver = 0
     c                   eval      wkler = 1
     c                   endif
     c                   write     rwh1705
     c                   endif

     c                   endif

     c     iblbr         setll     rwh1705b
     c                   if        not %equal
     c                   eval      ib = ib + 1
     c                   eval      bblbr = iblbr
     c                   write     rwh1705b
     c                   endif

     c     ibsku         setll     rwh1705c
     c                   if        not %equal
     c                   eval      ic = ic + 1
     c                   eval      ccsku = ibsku
     c                   write     rwh1705c
     c                   endif

     c                   endif

     c     inwhs         reade     rinaudd
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- INAUDHST
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     hst           begsr

     c     d_key         setll     rinaudh
     c     inwhs         reade     rinaudh
     c                   dow       not %eof

     c                   if        ibdat > intdt
     c                   leavesr
     c                   endif

     c     iblbr         setll     rwh1705a
     c                   if        not %equal
     c                   eval      ia = ia + 1
     c                   eval      aalbr = iblbr
     c                   write     rwh1705a
     c                   endif

     c                   if        ibapt <> ' ' and
     c                             ibept <> ' ' and
     c                             ibapt <> ibept

     c     ibsku         chain     rinvmst
     c                   if        %found

     c     w_key         chain     rwh1705
     c                   if        %found
     c                   if        ibapt = 'Y'
     c                   eval      wkver = wkver + 1
     c                   else
     c                   eval      wkler = wkler + 1
     c                   endif
     c                   except

     c                   else

     c                   eval      wkdpt = idept
     c                   eval      wkvno = ibvno
     c                   eval      wksku = ibsku
     c                   eval      wkupc = ibupc
     c                   if        ibapt = 'Y'
     c                   eval      wkver = 1
     c                   eval      wkler = 0
     c                   else
     c                   eval      wkver = 0
     c                   eval      wkler = 1
     c                   endif
     c                   write     rwh1705
     c                   endif

     c                   endif

     c     iblbr         setll     rwh1705b
     c                   if        not %equal
     c                   eval      ib = ib + 1
     c                   eval      bblbr = iblbr
     c                   write     rwh1705b
     c                   endif

     c     ibsku         setll     rwh1705c
     c                   if        not %equal
     c                   eval      ic = ic + 1
     c                   eval      ccsku = ibsku
     c                   write     rwh1705c
     c                   endif

     c                   endif

     c     inwhs         reade     rinaudh
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhsa
     c                   parm                    infdta
     c                   parm                    intdta
     c                   parm                    inall
     c                   parm                    inbad
     c                   parm                    insku

     c     d_key         klist
     c                   kfld                    inwhs
     c                   kfld                    infdt

     c     w_key         klist
     c                   kfld                    idept
     c                   kfld                    ibvno
     c                   kfld                    ibsku

 ""  c                   move      inwhsa        inwhs
 ""  c                   move      infdta        infdt
 ""  c                   move      intdta        intdt

     c                   endsr
     orwh1705   e
     o                       wkler
     o                       wkver
