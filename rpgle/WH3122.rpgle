      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH3122                                    |*
      *   DATE CREATED..:  2001-10-15                                |*
      *   S. R. NUMBER..:  mxk____442                                |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  UPC Tracking Report for QC                |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *                                                               *
      *  -- Stand alone program --                                    *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-04-22                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                                                               *
      *   DATE MODIFIED.: 2002-05-17                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: LXS                                        |*
      *   DESCRIPTION...: Store Number Expansion - files INAUDDPF and|*
      *                   INAUDHST. Re-compile only.                 |*
      *                                                               *
      *   DATE MODIFIED.: 2004-01-29                                 |*
      *   S. R. NUMBER..: UPCCONVJDA   (UPCEX)                       |*
      *   CHANGED BY....: NXV                                        |*
      *   DESCRIPTION...: UPC EXPANSION PROJECT - RECOMPILE ONLY     |*
      *                                                               *
      *   DATE MODIFIED.: 04/15/2005                                 |*
      *   S. R. NUMBER..: SPOKEJDA                                   |*
      *   CHANGED BY....: IM01                                       |*
      *   DESCRIPTION...: BATCH/TRF NUMBER EXPANSION. Recompile only |*
      *                                                               *
      *****************************************************************
     fwh3121pf  ip   e             disk
     finauddl8  if   e           k disk
     finaudhld  if   e           k disk
     fasndetlg  if   e           k disk
     fasndethg  if   e           k disk
     faudqcdl2  if   e           k disk
     faudqcdl3  if   e           k disk    rename(raudqcd:qc_dtl)
     f                                     prefix(x)
     fwh3122pf  o    e             disk

     d frst_iso        s               d   datfmt(*ISO)
     d adat_iso        s               d   datfmt(*ISO)

     d p_fdt           s              8
     d p_tdt           s              8

     d infdt           s              8  0
     d intdt           s              8  0

     d no_days         s              5  0

     c                   clear                   asvbr
     c     wllbr         chain     rasndet
     c                   if        not %found
     c     wllbr         chain     rasndeth
     c                   endif

     c                   exsr      d
     c                   exsr      h
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Process INAUDDPF
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     d             begsr

     c     wllbr         setll     rinaudd
     c     wllbr         reade     rinaudd
     c                   dow       not %eof

     c     qc_key_1      chain     raudqcd
     c                   if        not %found
     c                   clear                   adeov
     c                   clear                   adesh
     c                   clear                   adesb
     c                   clear                   aderr
     c                   clear                   no_days
     c                   else
     c                   exsr      days
     c                   endif

     c                   eval      w3vno = ibvno
     c                   eval      w3bol = ibbol
     c                   eval      w3pot = ibpot
     c                   eval      w3pon = ibpon
     c                   eval      w3lbr = iblbr
     c                   eval      w3vbr = asvbr
     c                   eval      w3spl = ibspl
     c                   eval      w3upc = ibupc
     c                   eval      w3sku = ibsku
     c                   eval      w3whs = ibwhs
     c                   eval      w3apt = ibapt
     c                   eval      w3ept = ibept
     c                   eval      w3art = ibart
     c                   eval      w3ert = ibert
     c                   eval      w3aqt = ibaqt
     c                   eval      w3eqt = ibeqt
     c                   eval      w3dat = ibdat
     c                   z-add     adeov         w3eov
     c                   z-add     adesh         w3esh
     c                   z-add     adesb         w3esb
     c                   eval      w3err = aderr
     c                   eval      w3day = no_days
     c                   write     rwh3122

     c     wllbr         reade     rinaudd
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Process INAUDHST
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     h             begsr

     c     wllbr         setll     rinaudh
     c     wllbr         reade     rinaudh
     c                   dow       not %eof

     c     qc_key_1      chain     raudqcd
     c                   if        not %found
     c                   clear                   adeov
     c                   clear                   adesh
     c                   clear                   adesb
     c                   clear                   aderr
     c                   clear                   no_days
     c                   else
     c                   exsr      days
     c                   endif

     c                   eval      w3vno = ibvno
     c                   eval      w3bol = ibbol
     c                   eval      w3pot = ibpot
     c                   eval      w3pon = ibpon
     c                   eval      w3lbr = iblbr
     c                   eval      w3vbr = asvbr
     c                   eval      w3spl = ibspl
     c                   eval      w3upc = ibupc
     c                   eval      w3sku = ibsku
     c                   eval      w3whs = ibwhs
     c                   eval      w3apt = ibapt
     c                   eval      w3ept = ibept
     c                   eval      w3art = ibart
     c                   eval      w3ert = ibert
     c                   eval      w3aqt = ibaqt
     c                   eval      w3eqt = ibeqt
     c                   eval      w3dat = ibdat
     c                   eval      w3eov = adeov
     c                   eval      w3esh = adesh
     c                   eval      w3esb = adesb
     c                   eval      w3err = aderr
     c                   eval      w3day = no_days
     c                   write     rwh3122

     c     wllbr         reade     rinaudh
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get days
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     days          begsr

     c     qc_key_2      chain     qc_dtl
     c                   if        %found

     c     *ymd          move      ibdat         adat_iso
     c     *ymd          move      xaddat        frst_iso

     c     adat_iso      subdur    frst_iso      no_days:*d

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- First time
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     qc_key_1      klist
     c                   kfld                    asvbr
     c                   kfld                    ibupc

     c     qc_key_2      klist
     c                   kfld                    ibupc
     c                   kfld                    aderr

     c                   endsr
