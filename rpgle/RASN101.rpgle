      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  ASN101R                                   |*
      *   DATE CREATED..:  1997-10-10                                |*
      *   S. R. NUMBER..:  7237                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  ASN edit                                  |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *                                                               *
      * Stand alone ILE program                                       *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.:  1998-01-22                                |*
      *   S. R. NUMBER..:  7483                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  y2k mods                                  |*
      *                                                               *
      *   DATE MODIFIED.:  1998-06-04                                |*
      *   S. R. NUMBER..:  7623                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Add a fatal error -> non-numeric character|*
      *                    in a vendor's carton number               |*
      *                                                               *
      *   DATE MODIFIED.:  1998-06-11                                |*
      *   S. R. NUMBER..:  7656                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Add a fatal error -> blank Ship ID/Bol    |*
      *                                                               *
      *   DATE MODIFIED.:  1998-08-21                                |*
      *   S. R. NUMBER..:  7777                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  In ship early routine                     |*
      *                    check po event codes for 'STR'            |*
      *                    as well as '009'                          |*
      *                                                               *
      *   DATE MODIFIED.:  1999-06-16                                |*
      *   S. R. NUMBER..:  8768                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Look for multiple stores in a carton      |*
      *                                                               *
      *   DATE MODIFIED.:  1999-11-09                                |*
      *   S. R. NUMBER..:  9300                                      |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Write out BOLs with product not allocated |*
      *                    errors for later analysis                 |*
      *                                                               *
      *   DATE MODIFIED.:  2000-02-28                                |*
      *   S. R. NUMBER..:                                            |*
      *   CHANGED BY....:  sxc                                       |*
      *   DESCRIPTION...:  Add a check to INVMST2 for errors         |*
      *                                                               *
      *   DATE MODIFIED.:  2000-03-16                                |*
      *   S. R. NUMBER..:                                            |*
      *   CHANGED BY....:  sxc                                       |*
      *   DESCRIPTION...:  Add another check for field ICNHTS         *
      *                                                               *
      *   DATE MODIFIED.:  2002-05-01                                |*
      *   S. R. NUMBER..:  stone                                     |*
      *   CHANGED BY....:  lxs                                       |*
      *   DESCRIPTION...:  Store Number Expansion Project. After file *
      *        ASN856PF and WRK846Pf changed, delete z-add to loc4    *
      *        for tot_key, change tot_key back to d5str#, and delete *
      *        Ispec for RASNTOT.(took code out 7/12/2002 - lxs)      *
      *                                                               *
      *   DATE MODIFIED.:  2002-06-04                                |*
      *   S. R. NUMBER..:  stone                                     |*
      *   CHANGED BY....:  Jeff Flaker                               |*
      *   DESCRIPTION...:  Store Number Expansion Project.            *
      *                    WHSRADPF (took code out 7/12/2002 - lxs)   *
      *                                                               *
      *   DATE MODIFIED.:  2002-12-09                                |*
      *   S. R. NUMBER..:  MXK____731                                |*
      *   CHANGED BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Change the way error #53 generates         *
      *                    Allow cartons to pass edit until PO        *
      *                    quantity is reached                        *
      *                                                               *
      *   DATE MODIFIED.:  2003-04-04                                |*
      *   S. R. NUMBER..:  ADPURCHORD                                |*
      *   CHANGED BY....:  *REDACTED*                                |*
      *   DESCRIPTION...:  ADDED CHECK FOR NEW PO TYPE A              *
      *                                                               *
      *   DATE MODIFIED.:  2003-12-03                                |*
      *   S. R. NUMBER..:  CONSIGNPO                                 |*
      *   CHANGED BY....:  *REDACTED*                                |*
      *   DESCRIPTION...:  ADDED CHECK FOR NEW PO TYPE C              *
      *                                                               *
      *   DATE MODIFIED.:  2004-01-29                                |*
      *   S. R. NUMBER..:  UPCCONVJDA (UPCEX)                        |*
      *   CHANGED BY....:  AXG                                       |*
      *   DESCRIPTION...:  UPC EXPANSION CHANGES.                     *
     F*                                                               *
     F*   DATE MODIFIED.: 12/30/2004                                 |*
     F*   S. R. NUMBER..: BW041230B                                  |*
     F*   CHANGED BY....: BXW                                        |*
     F*   DESCRIPTION...: CHG FILE EDICTL TO EDICTLPF                |*
      *                                                              |*
      *   DATE MODIFIED.: 2005-02-17                                 |*
      *   S. R. NUMBER..: SPOKEJDA                                   |*
      *   CHANGED BY....: *REDACTED*                                     |*
      *   DESCRIPTION...: 1) FIELD SIZE CHANGE: 9 TO 16 BYTES        |*
      *                      ASNDET/ASBCH                            |*
      *                      DTSDET/ASBCH                            |*
      *                      SPKDET/ASBCH                            |*
      *                   2) RECOMPILE ONLY                          |*
      *                                                              |*
      *   DATE MODIFIED.: 2005-05-24                                 |*
      *   S. R. NUMBER..: BW050523A                                  |*
      *   CHANGED BY....: *REDACTED*                                     |*
      *   DESCRIPTION...: 1) ADDED FIELDS IN ASN856PF                |*
      *                   2) RECOMPILE ONLY                          |*
      *****************************************************************
     fasn856l5  uf   e           k disk    extind(*inu1)
     f********************asnpnapf  if a e           k disk    extind(*inu1)
     fwrk856l1  uf   e           k disk    extind(*inu2)
     fasntot    uf   e           k disk
     fasndst    uf   e           k disk
     fpomdsq    if   e           k disk
     fasnpre    uf   e           k disk
     fa856chpf  uf   e           k disk
     fbndmstl2  if   e           k disk
     fasndblpf  if   e           k disk
     fasnerspf  uf a e           k disk
     fasnerdpf  uf a e           k disk
     fasnerr    if a e           k disk
     fasnmltpf  if   e           k disk
     fasndup    if a e           k disk
     f                                     rename(rasndup:dup_byvbr)
     fasndupl1  if   e           k disk
     f                                     rename(rasndup:dup_byshp)
     fwhsintln  if   e           k disk
     fasndetlc  if   e           k disk
     fasndethc  if   e           k disk
     fasnhedlc  if   e           k disk
     fasnhedhc  if   e           k disk
731   *asnovrpf  if   e           k disk
731  fasnovrpf  uf   e           k disk
     fdtsdetl2  if   e           k disk
     fdtshedl1  if   e           k disk
     fspkbarpf  if   e           k disk
     fspkdetl2  if   e           k disk
     fspkhedl1  if   e           k disk
     fwhsradl0  if   e           k disk
     flntopt    if   e           k disk    usropn
     ftblstr    if   e           k disk    usropn
     fasnerfpf  if   e           k disk    usropn
     fpomhdr    if   e           k disk
     finvupc    if   e           k disk
     fedictlpf  if   e           k disk
     fwhsdft    if   e           k disk
     finvmst    if   e           k disk
     finvumr    if   e           k disk
     fapsupp    if   e           k disk
     fpomvndl1  if   e           k disk
     fpomdtlz3  if   e           k disk
     finvmst2   if   e           k disk
     fpoblokl2  if   e           k disk
     fctl856pf  if   e           k disk
     fasne53pf  if a e           k disk

     d wrk_iso         s               d   datfmt(*ISO)

     d str_typ         s              1    dim(9999)
     d str_num         s              4  0 dim(9999)
     d str_whs         s              4  0 dim(9999)
     d str_cmp         s              3  0 dim(9999)
     d flg             s              1    dim(100)

     d sum_err         s              1    dim(100)
     d dtl_err         s              1    dim(100)

     d hld_vnd1        s                   like(d5vnd#)

     d hld_vnd2        s                   like(d5vnd#)
     d hld_asn         s                   like(h1shid)
     d hld_bol         s                   like(d1bld#)

     d hld_upc         s                   like(d8upc)

     d err_yn          s              1
     d sku_flag        s              1
     d upc_flag        s              1
     d blk_flag        s              1
     d bar_flag        s              1
     d uom             s              3
     d eauom           s              3
     d slum            s              3
     d batch           s              8
     d new_err         s            100
     d i               s              3  0
     d ii              s              3  0
     d qty             s              5  0
     d days            s              3  0
     d past            s              3  0
     d warehouse       s              4  0
     d store5          s              5  0
     d countr          s              5  0
     d shipdate        s              8  0
     d enddat          s              8  0
     d selbuy          s             11  5
     d buysel          s             11  5
     d pono            s                   like(aspon)
     d casep           s                   like(istdpk)
     d fakepo          s                   like(d5pono)

     d new_sku         s              1    inz('N')
upcexd*new_upc         s             13  0
upcexd new_upc         s             15  0

     d                 ds
     d yyyymmdd                       8  0
     d  yymmdd                        6  0 overlay(yyyymmdd:3)

     d                 ds
     d d5pono                         7
     d  type                          1    overlay(d5pono:1)
     d  ponoa                         6    overlay(d5pono:2)

     d                 ds
     d  d8isiz                        8  1
     d  calcpk                        6  1 overlay(d8isiz:3)

     d                 ds
     d  d9u128                       20
     d  zero_four                     6    overlay(d9u128:1)
     d  carton_no                     9    overlay(d9u128:11)

     c                   if        *inu1
     c                   read      rasn856                                21
     c                   else
     c                   read      rwrk856                                21
     c                   end
      * setup break fields
     c                   eval      hld_vnd2 = d5vnd#
     c                   eval      hld_asn  = h1shid
     c                   eval      hld_bol  = d1bld#

     c                   dow       not *in21
      * vendor break - get 850 flag
     c                   if        d5vnd# <> hld_vnd1
     c                   clear                   doc850            1
41230c     ediky         klist
41230c                   kfld                    asnum
41230c                   kfld                    edityp
41230c                   z-add     d5vnd#        asnum
41230c                   movel(p)  'DOC850'      edityp
41230c     ediky         chain     edictlpf                           49
41230c                   if        *IN49 = *off
41230c                   movel(p)  ediuse        doc850
41230c                   end
     c                   eval      hld_vnd1 = d5vnd#
     c                   end
      * vendor/asn/bol break - write to error summary file
     c     d5vnd#        casne     hld_vnd2      wrt_s_errs
     c     h1shid        casne     hld_asn       wrt_s_errs
     c     d1bld#        casne     hld_bol       wrt_s_errs
     c                   end
      * reset work fields
     c                   eval      slum = 'EA '
     c                   clear                   pompk
     c                   clear                   postat
     c                   clear                   pocdat
     c                   clear                   posdat
     c                   clear                   poeven
     c                   clear                   poevn2
     c                   clear                   sku_flag
     c                   clear                   upc_flag
     c                   clear                   blk_flag

      * retrieve previous error overrides
     c     d_err_key     chain     rasnerd                            49
     c                   if        not *in49
     c     '1':'0'       xlate     ederr         new_err
     c                   movea     new_err       dtl_err
     c                   exsr      autos
     c                   else
     c                   move      *all'0'       dtl_err
     c                   end

     c                   do
      * validate vendor
     c                   exsr      valid_vno
      * character po / upc
     c                   exsr      characters
      * validate ship to store
     c                   exsr      ship_to
      * validate distribute to store
     c                   exsr      dist_to
      * character vendor barcode - 7623
     c                   exsr      char_bar
      * blank ship id/bol - 7656
     c                   exsr      blank_s_b
      * multiple stores per carton
     c                   exsr      mult_strs

      * if any errors up to this point, don't go on
     c                   if        dtl_err(1)  = '1' or
     c                             dtl_err(2)  = '1' or
     c                             dtl_err(3)  = '1' or
     c                             dtl_err(5)  = '1' or
     c                             dtl_err(6)  = '1' or
     c                             dtl_err(11) = '1' or
     c                             dtl_err(12) = '1' or
     c                             dtl_err(13) = '1'
     c                   leave
     c                   end

      * check vendor number
     c                   exsr      check_vno
     c                   if        dtl_err(21)  = '1'
     c                   leave
     c                   end

      * duplicate send
     c                   exsr      duplicate
      * duplicate carton w/in shipment
     c                   exsr      dup_cartn
      * validate ship date
     c                   exsr      ship_date
      * get unit of measure
     c                   exsr      unitofmeas
      * convert quantity
     c                   exsr      convrt_qty
      * validate quantity
     c                   exsr      zero_qty
      * validate po / store
     c                   exsr      valid_pos

      * validate d1str# / d5str#
     c                   exsr      valid_ws

      * validate one whs per bol
     c                   exsr      valid_one

      * check HTS code, quota flag and customs desc for non usa stores
     c                   if        str_cmp(d5str#) <> 1
     c                   exsr      check_sku
     c                   endif

      * if any errors up to this point, don't go on
     c                   if        dtl_err(4)  = '1' or
     c                             dtl_err(7)  = '1' or
     c                             dtl_err(8)  = '1' or
     c                             dtl_err(9)  = '1' or
     c                             dtl_err(10) = '1' or
     c                             dtl_err(14) = '1' or
     c                             dtl_err(15) = '1' or
     c                             dtl_err(16) = '1' or
     c                             dtl_err(17) = '1' or
     c                             dtl_err(18) = '1' or
     c                             dtl_err(19) = '1' or
     c                             dtl_err(20) = '1'
     c                   leave
     c                   end

      * validate upc
     c     dtl_err(51)   caseq     '0'           valid_upc
     c                   end
      * validate po
     c     dtl_err(52)   caseq     '0'           valid_po
     c                   end
      * check if po is open
     c     dtl_err(55)   caseq     '0'           open_po
     c                   end
      * check if po is blocked by QC
     c     dtl_err(66)   caseq     '0'           po_block
     c                   end
      * check if past cancel
     c                   if        doc850 <> 'B'
     c     dtl_err(56)   caseq     '0'           past_cnl
     c                   end
     c                   end
      * validate sku
     c     dtl_err(57)   caseq     '0'           valid_sku
     c                   end
      * make sure entire asn is not going to one store
     c     dtl_err(53)   caseq     '0'           one_store
     c                   end
      * validate unit of measure
     c     dtl_err(58)   caseq     '0'           valid_uom
     c                   end
      * check shiped early
     c                   if        doc850 <> 'B'
     c     dtl_err(59)   caseq     '0'           ship_early
     c                   end
     c                   end
      * check case pack
     c                   if        doc850 <> 'B'
     c     dtl_err(60)   caseq     '0'           case_pack
     c                   end
     c                   end
      * check distributions for ASN
     c     dtl_err(61)   caseq     '0'           check_dist
     c                   end
      * check mult upc for bulk order
      *--- dtl_err(62)   caseq     '0'           check_bulk
      *---               end
     c                   exsr      check_bulk
      * check direct to store
     c     dtl_err(67)   caseq     '0'           check_dts
     c                   end
      * check Spoke warehouse
     c     dtl_err(69)   caseq     '0'           check_spk
     c                   end
      * special order
     c                   exsr      special
      * overshipment
     c                   exsr      over_ship

     c                   enddo

      * setup fields OVRFLG and STAT
     c                   exsr      check_sts

      * write to ASNERR if any errors exist
     c                   select

     c                   when      ovrflg = 'Z'
     c     err_key       setll     rasnerr                                49
     c                   if        not *in49
     c                   write     rasnerr
     c                   end

     c***                when      ovrflg <> 'C' and edista = 'T'
     c                   when      edista = 'T'
     c     err_key       setll     rasnerr                                49
     c                   if        not *in49
     c                   write     rasnerr
     c                   end

     c                   endsl

      * write to error detail file
     c                   exsr      wrt_d_errs

     c                   if        *inu1
     c                   except    asn_out
     c                   read      rasn856                                21
     c                   else
     c                   except    wrk_out
     c                   read      rwrk856                                21
     c                   end

     c                   enddo

      * write to error summary file
     c                   exsr      wrt_s_errs

      * later
     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *- Write summary error file
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     wrt_s_errs    begsr

     c     s_err_key     chain     rasners                            49

     c                   movea     sum_err       eserr

     c                   if        not *in49
     c                   update    rasners
     c                   else
     c                   eval      esvno = hld_vnd2
     c                   eval      esasn = hld_asn
     c                   eval      esbol = hld_bol
     c                   eval      esboy = '0000000000'
     c                   write     rasners
     c                   end

     c                   move      *all'0'       sum_err

     c                   eval      hld_vnd2 = d5vnd#
     c                   eval      hld_asn  = h1shid
     c                   eval      hld_bol  = d1bld#

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *- Write detail error file
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     wrt_d_errs    begsr

     c     d_err_key     chain     rasnerd                            49

     c                   movea     dtl_err       ederr

     c                   if        not *in49
     c                   update    rasnerd
     c                   else
     c                   eval      edvno = d5vnd#
     c                   eval      edasn = h1shid
     c                   eval      edbol = d1bld#
     c                   eval      edvbr = d9u128
     c                   eval      edupc = d8upc
     c                   write     rasnerd
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK FOR INVALID VENDOR #
      ** WHEN VND # INVALID UPDATE ASN856PF VEND #
      ** W/ "999999"
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_vno     begsr

     c     d5vnd#        chain     rapsupp                            49
     c                   if        *in49 or d5vnd# = 999999
     c                   eval      sum_err(1) = flg(1)
     c                   eval      dtl_err(1) = flg(1)
     c                   eval      d5vnd# = 999999
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- TEST PO NUMBER/UPC NUMBER IF NUMERIC
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     characters    begsr

     c                   testn                   ponoa                49
     c                   if        not *in49
     c                   eval      sum_err(2) = flg(2)
     c                   eval      dtl_err(2) = flg(2)
     c                   end

     c                   testn                   d8upc                49
     c                   if        not *in49
     c                   if        type <> 'B'
     c                   eval      sum_err(3) = flg(3)
     c                   eval      dtl_err(3) = flg(3)
     c                   else
upcexc**                 eval      d8upc = '000000000000'
upcexc                   eval      d8upc = '00000000000000'
     c                   end
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- VALIDATE D1STR# - SHIP TO
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     ship_to       begsr

     c                   do

     c                   if        d1str# = 0
     c                   eval      sum_err(5) = flg(5)
     c                   eval      dtl_err(5) = flg(5)
     c                   leave
     c                   end

     c     d1str#        lookup    str_num                                49
     c                   if        not *in49
     c                   eval      sum_err(5) = flg(5)
     c                   eval      dtl_err(5) = flg(5)
     c                   end

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- VALIDATE D5STR# - DISTRIBUTE TO STR#
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     dist_to       begsr

     c                   do

     c                   if        d5str# = 0
     c                   eval      sum_err(6) = flg(6)
     c                   eval      dtl_err(6) = flg(6)
     c                   leave
     c                   end

     c     d5str#        lookup    str_num                                49
     c                   if        not *in49
     c                   eval      sum_err(6) = flg(6)
     c                   eval      dtl_err(6) = flg(6)
     c                   end

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK FOR CHARACTER VENDOR BAR CODE - 7623
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     char_bar      begsr

     c                   testn                   d9u128               49
     c                   if        not *in49
     c                   eval      sum_err(11) = flg(11)
     c                   eval      dtl_err(11) = flg(11)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK FOR BLANK SHIP ID / BOL - 7656
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     blank_s_b     begsr

     c                   if        h1shid = *blanks or
     c                             d1bld# = *blanks
     c                   eval      sum_err(12) = flg(12)
     c                   eval      dtl_err(12) = flg(12)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK FOR MULTIPLE STROES IN A CARTON
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     mult_strs     begsr

     c     d9u128        chain     rasnmlt                            21
     c                   dow       not *in21

     c                   if        d5str# <> mlstr
     c                   eval      sum_err(13) = flg(13)
     c                   eval      dtl_err(13) = flg(13)
     c                   leave
     c                   endif

     c     d9u128        reade     rasnmlt                                21
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK IF DUPLICATE IN ASNDTLPF
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     duplicate     begsr

     c                   eval      warehouse = str_whs(d1str#)

     c                   do

     c     asn_key_1     chain     rasndet                            49
     c                   if        not *in49
     c                   eval      sum_err(7) = flg(7)
     c                   eval      dtl_err(7) = flg(7)
     c                   leave
     c                   endif

     c     asn_key_1     chain     rasndeth                           49
     c                   if        not *in49
     c                   eval      sum_err(7) = flg(7)
     c                   eval      dtl_err(7) = flg(7)
     c                   leave
     c                   endif

     c     asn_key_2     setll     rasnhed                                49
     c                   if        *in49
     c                   eval      sum_err(8) = flg(8)
     c                   eval      dtl_err(8) = flg(8)
     c                   leave
     c                   endif

     c     asn_key_2     setll     rasnhedh                               49
     c                   if        *in49
     c                   eval      sum_err(8) = flg(8)
     c                   eval      dtl_err(8) = flg(8)
     c                   leave
     c                   endif

     c     asn_key_1     chain     rdtsdet                            49
     c                   if        not *in49
     c                   eval      sum_err(7) = flg(7)
     c                   eval      dtl_err(7) = flg(7)
     c                   leave
     c                   endif

     c     dts_key       setll     rdtshed                                49
     c                   if        *in49
     c                   eval      sum_err(8) = flg(8)
     c                   eval      dtl_err(8) = flg(8)
     c                   leave
     c                   endif

     c     asn_key_1     chain     rspkbar
     c                   if        %found and sbsts = 'AA'
      *---
     c                   clear                   inumbr
     c                   move      d8upc         new_upc
     c     upc_key       chain     rinvupc                            49
     c                   if        *in49
     c     new_upc       chain     rinvupc                            49
     c                   endif

     c                   eval      batch  = %subst(d5inv#:1:8)
     c                   eval      store5 = %dec(%subst(d5inv#:9:4):4:0)
     c     int_key       setll     rwhsint                                49
     c                   if        not *in49
     c                   eval      sum_err(23) = flg(23)
     c                   eval      dtl_err(23) = flg(23)
     c                   leave
     c                   endif

     c                   leave
     c                   endif
      *---
     c     asn_key_1     chain     rspkdet                            49
     c                   if        not *in49
     c                   eval      sum_err(7) = flg(7)
     c                   eval      dtl_err(7) = flg(7)
     c                   leave
     c                   endif

     c     spk_key       setll     rspkhed                                49
     c                   if        *in49
     c                   eval      sum_err(8) = flg(8)
     c                   eval      dtl_err(8) = flg(8)
     c                   leave
     c                   endif
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK IF DUPLICATE ASN UCC128/UPC EXISTS IN WORKFILE
      *--- & MULT UPC'S IN A CTN FOR ORDERS GOING TO A WHS
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     dup_cartn     begsr

     c                   if        str_typ(d5str#) = 'W'
     c                   eval      hld_upc = d8upc

     c     dup_key_2     chain     dup_byshp                          49
     c                   if        not *in49
     c                   eval      blk_flag = 'Y'
     c                   end

     c                   eval      d8upc = hld_upc
     c                   end

     c     dup_key_1     chain     dup_byvbr                          49
     c                   if        not *in49
     c                   eval      sum_err(9) = flg(9)
     c                   eval      dtl_err(9) = flg(9)
     c                   else
     c                   write     dup_byvbr
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- VALIDATE SHIP DATE
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     ship_date     begsr

     c                   do

     c                   if        d1shpd = 0
     c                   eval      sum_err(10) = flg(10)
     c                   eval      dtl_err(10) = flg(10)
     c                   leave
     c                   end

     c     *iso          test(D)                 d1shpd                 49
     c                   if        *in49
     c                   eval      sum_err(10) = flg(10)
     c                   eval      dtl_err(10) = flg(10)
     c                   leave
     c                   end

     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- GET UOM
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     unitofmeas    begsr

     c                   eval      bar_flag = ' '
     c     d9u128        chain     rspkbar
     c                   if        %found and sbsts = 'AA'
     c                   eval      bar_flag = 'X'
     c                   endif

     c                   move      d8upc         new_upc
     c     upc_key       chain     rinvupc                            49
     c                   if        *in49
     c     new_upc       chain     rinvupc                            49
     c                   endif

     c                   if        not *in49

     c                   eval      upc_flag = 'Y'

     c                   move      ponoa         pono
     c     po_key_3      chain     rpomdtl                            49
     c                   if        not *in49
     c                   eval      sku_flag = 'Y'
     c                   eval      slum = poslum

     c                   if        pomqty = 0
     c     rad_key       setll     rwhsrad                                49
     c                   if        not *in49 and bar_flag = ' '
     c                   eval      sum_err(65) = flg(65)
     c                   eval      dtl_err(65) = flg(65)
     c                   if        type = 'N' and dtl_err(65) <> 'A'
     c                   eval      sum_err(65) = '1'
     c                   eval      dtl_err(65) = '1'
     c                   endif
     c                   endif
     c                   endif

     c                   else

     c     inumbr        chain     rinvmst                            49
     c                   if        not *in49
     c                   eval      slum = islum
     c                   endif
     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CONVERT CVTQTY TO CTNQTY & LOAD D8ISIZ IF BLANK
      *    WITH THE CALCULATED CASE PACK
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     convrt_qty    begsr

     c                   if        slum = 'EA '
     c                   eval      ctnqty = cvtqty

     c                   else

     c                   eval      eauom = 'EA '
     c                   call      'GETUM'
     c                   parm                    eauom
     c                   parm                    slum
     c                   parm                    selbuy
     c                   parm                    buysel
     c                   parm                    err_yn

     c                   if        err_yn = 'N'
     c                   eval      ctnqty = buysel * cvtqty
     c                   else
     c                   eval      ctnqty = cvtqty
     c                   end

     c                   end

     c     slum          chain     rinvumr                            49
     c                   eval      casep  = ctnqty * ibyfac

     c                   if        d8isiz = 0
     c                   eval      d8isiz = *hival
     c                   eval      calcpk = casep
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- VALIDATE QTY
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     zero_qty      begsr

     c                   if        ctnqty <= 0
     c                   eval      sum_err(4) = flg(4)
     c                   eval      dtl_err(4) = flg(4)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF UPC IS VALID
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_upc     begsr

     c                   if        upc_flag <> 'Y'
     c                   eval      sum_err(51) = flg(51)
     c                   eval      dtl_err(51) = flg(51)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF PO IS IN POMHDR
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_po      begsr

     c                   move      ponoa         pono
     c     po_key_1      setll     rpomhdr                                49
     c                   if        not *in49
     c                   eval      sum_err(52) = flg(52)
     c                   eval      dtl_err(52) = flg(52)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF VENDOR IS THE SAME ON ASN & PURCHASE ORDER
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_vno     begsr

     c                   do

     c                   if        zero_four = '004000'
     c                   if        carton_no > '499999999' and
     c                             carton_no < '600000000'
     c                   leave
     c                   endif
     c                   endif

     c                   move      ponoa         pono
     c     po_key_1      chain     rpomhdr                            49
     c                   if        not *in49 and povnum <> d5vnd#

     c     d5vnd#        chain     rpomvnd                            49
     c                   if        *in49
     c                   eval      sum_err(21) = flg(21)
     c                   eval      dtl_err(21) = flg(21)
     c                   end

     c                   end

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF PO/STORE IS IN POMHDR
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_pos     begsr

     c                   move      ponoa         pono
     c     po_key_2      chain     rpomhdr                            49
     c                   if        *in49
     c                   eval      sum_err(14) = flg(14)
     c                   eval      dtl_err(14) = flg(14)
     c                   endif

     c                   if        sum_err(10) = '0' and
     c                             sum_err(14) = '0'
     c                   if        d1shpd < poordt
     c                   eval      sum_err(10) = flg(10)
     c                   eval      dtl_err(10) = flg(10)
     c                   endif
     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- MAKE SURE WHS/COMPANY IS SAME AS STORE/COMPANY
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_ws      begsr

     c                   do

     c                   if        str_typ(d1str#) = 'S' and
     c                             str_typ(d5str#) = 'S' and
     c                             d1str# = d5str#
     c                   leave
     c                   endif

     c                   eval      stcomp = str_cmp(d5str#)

     c                   if        stcomp <> 1
     c     bnd_key       setll     rbndmst                                49
     c                   if        not *in49
     c                   eval      sum_err(15) = flg(15)
     c                   eval      dtl_err(15) = flg(15)
     c                   endif
     c                   leave
     c                   endif

     c     d1str#        setll     rbndmst                                49
     c                   if        *in49
     c                   eval      sum_err(15) = flg(15)
     c                   eval      dtl_err(15) = flg(15)
     c                   endif

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- MAKE SURE ONE WAREHOUSE PER BOL
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_one     begsr

     c                   eval      countr = 0

     c     pna_key       chain     rasndbl                            21
     c                   dow       not *in21
     c                   eval      countr = countr + 1
     c     pna_key       reade     rasndbl                                21
     c                   enddo

     c                   if        countr > 1
     c                   eval      sum_err(16) = flg(16)
     c                   eval      dtl_err(16) = flg(16)
     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Make sure entire asn is not going to one store
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     one_store     begsr

     c     d9u128        chain     rspkbar
     c                   if        %found and sbsts = 'AA'
     c                   leavesr
     c                   endif

     c                   if        %subst(d1bld#:1:4) <> 'PRED' and
     c                             %subst(d1bld#:1:4) <> 'UNEX'

731  c                   if        ctnqty > 0
 "   c                   eval      qty = ctnqty
 "   c                   else
 "   c                   eval      qty = cvtqty
 "   c                   endif

 "   c     po_key_3      chain     rasnovr
 "   c                   if        %found
 "   c                   eval      aoqty = aoqty - qty
 "   c                   except    ovr_out
 "   c                   if        aoqty < 0
 "   c                   eval      sum_err(53) = flg(53)
 "   c                   eval      dtl_err(53) = flg(53)
 "   c     e53_key       setll     rasne53
 "   c                   if        not %equal
 "   c                   write     rasne53
 "   c                   endif
 "   c                   endif
 "   c                   endif

731  c*    po_key_3      setll     rasnovr
 "   c*                  if        %equal
 "   c*                  eval      sum_err(53) = flg(53)
 "   c*                  eval      dtl_err(53) = flg(53)
 "   c*    e53_key       setll     rasne53
 "   c*                  if        not %equal
 "   c*                  write     rasne53
 "   c*                  endif
 "   c*                  endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- MAKE SURE HTS CODE, QUOTA FLAG AND CUSTOMS DESC ARE VALID
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_sku     begsr

     c                   move      d8upc         new_upc
     c     upc_key       chain     rinvupc                            49
     c                   if        *in49
     c     new_upc       chain     rinvupc                            49
     c                   endif

     c                   clear                   icnhts
     c                   clear                   iquota
     c                   clear                   icustd
     c     inumbr        chain     inmstc                             49

     c                   if        icnhts = *blanks
     c                   eval      sum_err(17) = flg(17)
     c                   eval      dtl_err(17) = flg(17)
     c                   endif

     c                   if        iquota = 'Y'
     c                   eval      sum_err(18) = flg(18)
     c                   eval      dtl_err(18) = flg(18)
     c                   endif

     c                   if        icustd = *blanks
     c                   eval      sum_err(19) = flg(19)
     c                   eval      dtl_err(19) = flg(19)
     c                   endif

     c                   if        icnhts = 'CANADA'
     c                   eval      sum_err(20) = flg(20)
     c                   eval      dtl_err(20) = flg(20)
     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF OPEN STATUS
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     open_po       begsr

     c     po_key_2      chain     rpomhdr                            49
     c                   if        not *in49

     c                   if        postat <> '2' and postat <> '3' and
     c                             postat <> '4' and postat <> '5' and
     c                             postat <> '6' and postat <> '7' and
     c                             postat <> '8'
     c                   eval      sum_err(55) = flg(55)
     c                   eval      dtl_err(55) = flg(55)
     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Check if QC has a block on this po
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     po_block      begsr

     c     po_key_1      chain     rpoblok
     c*****>>>>>         if        %found and pbrus = *blanks
     c                   if        %found
     c                   eval      sum_err(66) = flg(66)
     c                   eval      dtl_err(66) = flg(66)
     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF PAST CANCEL DATE
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     past_cnl      begsr

     c                   if        type <> 'N' and pocdat <> 0

     c                   if        pocdat > 0
     c     *ymd          move      pocdat        wrk_iso
     c                   adddur    past:*d       wrk_iso
     c                   move      wrk_iso       yyyymmdd
     c                   else
     c                   clear                   yyyymmdd
     c                   end

     c* 7483             if        d1shpd > yymmdd
     c                   if        d1shpd > yyyymmdd
     c                   eval      sum_err(56) = flg(56)
     c                   eval      dtl_err(56) = flg(56)
     c                   end

     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF INUMBR/TYPE/PO/STORE IS IN POMDTL
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_sku     begsr

     c                   if        sku_flag <> 'Y'
     c                   eval      sum_err(57) = flg(57)
     c                   eval      dtl_err(57) = flg(57)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- VALIDATE UOM
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     valid_uom     begsr

     c                   select

     c                   when      h1stcd = '0001'
     c                   movel     d8suom        uom
     c     uom           chain     rinvumr                            49
     c                   if        *in49
     c                   eval      sum_err(58) = flg(58)
     c                   eval      dtl_err(58) = flg(58)
     c                   end

     c                   when      h1stcd = '0002'
     c                   movel     d7suom        uom
     c     uom           chain     rinvumr                            49
     c                   if        *in49
     c                   eval      sum_err(58) = flg(58)
     c                   eval      dtl_err(58) = flg(58)
     c                   end

     c                   endsl

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF SHIPPED EARLY
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     ship_early    begsr

     c                   do

     c                   if        poeven = '009' or poevn2 = '009'
     c                   leave
     c                   endif

     c                   if        poeven = 'STR' or poevn2 = 'STR'
     c                   leave
     c                   endif

     c                   if        sum_err(56) <> '0'
     c                   leave
     c                   endif

     c                   if        type = 'P' or type = 'R'
     c                                or type = 'A'  or type ='C'

     c                   if        d1shpd > 0
     c     *ymd          move      d1shpd        wrk_iso
     c                   adddur    days:*d       wrk_iso
     c                   move      wrk_iso       yyyymmdd
     c                   else
     c                   clear                   yyyymmdd
     c                   end

     c                   if        yyyymmdd < posdat
     c                   eval      sum_err(59) = flg(59)
     c                   eval      dtl_err(59) = flg(59)
     c                   end

     c                   end

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF CTNQTY IS EQUAL TO THE CASE PK IN POMDTL
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     case_pack     begsr

     c                   if        sku_flag = 'Y' and
     c                             str_typ(d5str#) = 'W'

     c                   if        ctnqty <> pompk
     c                   eval      sum_err(60) = flg(60)
     c                   eval      dtl_err(60) = flg(60)
     c                   end

     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- CHECK IF ASN HAS ORDERS TO A WHS..IF SO, CHK IF THERE ARE
      *--- ENOUGH DISTRIBUTIONS RELEASED TO THE WHS.
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_dist    begsr

     c                   if        str_typ(d5str#) = 'W'

     c     d5str#        setll     rctl856
     c                   if        %equal
     c     d1str#        setll     rctl856
     c                   if        %equal
     c                   leavesr
     c                   endif
     c     d1str#        setll     rwhsdft
     c                   if        %equal
     c                   eval      a8qty = -1
     c                   z-add     d1str#        store5
     c                   movel     d5inv#        batch
     c     a856_key      chain     ra856ch
     c                   if        %found
     c                   eval      a8qty = a8qty - ctnqty
     c                   except    a856_out
     c                   endif
     c                   if        a8qty < 0
     c                   eval      sum_err(24) = flg(24)
     c                   eval      dtl_err(24) = flg(24)
     c                   endif
     c                   leavesr
     c                   endif
     c                   endif

     c                   eval      apqty  = 0
     c                   eval      dstqty = 0

     c     pom_key       setll     rpomdsq                                49
     c                   select
     c                   when      *in49
     c     pre_key       chain     rasnpre
     c                   if        not %found
     c                   eval      apqty = -1
     c                   else
     c                   eval      apqty = apqty - ctnqty
     c                   except    pre_out
     c                   endif
     c                   other
     c     dst_key1      chain     rasndst
     c                   if        %found
     c                   eval      dstqty = dstqty - ctnqty
     c                   except    dst_out
     c                   else
     c     dst_key2      chain     rasndst
     c                   if        %found
     c                   eval      dstqty = dstqty - ctnqty
     c                   except    dst_out
     c                   else
     c                   eval      dstqty = -1
     c                   endif
     c                   endif
     c                   endsl

     c                   if        dstqty < 0 or apqty < 0
     c                   eval      sum_err(61) = flg(61)
     c                   eval      dtl_err(61) = flg(61)

     c*****              if        *inu1
     c*****pna_key       setll     rasnpna                                49
     c*****              if        not *in49
     c*****              eval      pnvno = d5vnd#
     c*****              eval      pnbol = d1bld#
     c*****              write     rasnpna
     c*****              endif
     c*****              endif

     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- MULTIPLE UPC"S IN BULK ORDER
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_bulk    begsr

     c                   if        blk_flag <> ' '
      *---               eval      sum_err(32) = '1'
      *---               eval      dtl_err(32) = '1'
     c                   eval      sum_err(62) = flg(62)
     c                   eval      dtl_err(62) = flg(62)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Make sure d1str# = d5str# if direct to store
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_dts     begsr

     c                   if        d1str# > 0 and d5str# > 0

     c                   if        str_typ(d1str#) = 'S' and
     c                             str_typ(d5str#) = 'S' and
     c                             d1str# <> d5str#
     c                   eval      sum_err(67) = flg(67)
     c                   eval      dtl_err(67) = flg(67)
     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Make sure d1str# = d5str# if Spoke Warehouse
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_spk     begsr

     c                   if        d1str# > 0 and d5str# > 0

     c                   if        str_typ(d1str#) = 'W' and
     c                             str_typ(d5str#) = 'W' and
     c                             d1str# <> d5str#
     c                   eval      sum_err(69) = flg(69)
     c                   eval      dtl_err(69) = flg(69)
     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF SPECIAL ORDER
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     special       begsr

     c                   if        type = 'B'
     c                   eval      sum_err(63) = flg(63)
     c                   eval      dtl_err(63) = flg(63)
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- SEE IF OVERSHIPMENT
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     over_ship     begsr

     c     d9u128        chain     rspkbar
     c                   if        %found and sbsts = 'AA'
     c                   leavesr
     c                   endif

     c                   if        str_typ(d1str#) = 'S' and
     c                             str_typ(d5str#) = 'S' and
     c                             d1str# = d5str#
     c                   leavesr
     c                   endif

     c     tot_key       chain     rasntot                            49
     c                   if        not *in49
     c                   eval      shpqty = shpqty - ctnqty
     c                   except    tot_out

     c                   if        shpqty < 0
     c                   eval      sum_err(64) = flg(64)
     c                   eval      dtl_err(64) = flg(64)
     c                   endif

     c                   endif

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Flip auto A/B to zero
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     autos         begsr

     c                   do        100           ii

     c                   if        flg(ii) = 'A' or flg(ii) = 'B'
     c                   eval      dtl_err(ii)  = '0'
     c                   endif

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Check for errors
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_sts     begsr

     c                   clear                   stat

      * First check for fatal errors at the summary level
     c                   do        50            i
     c                   if        sum_err(i) = '1'
     c                   move      i             stat
     c                   eval      ovrflg = 'Z'
     c                   goto      endcheck
     c                   end
     c                   enddo
      * Then check for line errors (detail level)
     c                   eval      i = 51
     c                   dou       i > 100
     c                   if        dtl_err(i) = '1'
     c                   move      i             stat
     c                   eval      ovrflg = 'Z'
     c                   goto      endcheck
     c                   end
     c                   eval      i = i + 1
     c                   enddo

     c                   if        ovrflg <> 'C'
     c                   clear                   ovrflg
     c                   end

     c     endcheck      endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- ONE TIME ROUTINE
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     pna_key       klist
     c                   kfld                    d5vnd#
     c                   kfld                    d1bld#

     c     int_key       klist
     c                   kfld                    batch
     c                   kfld                    store5
     c                   kfld                    inumbr

     c     bnd_key       klist
     c                   kfld                    d1str#
     c                   kfld                    stcomp

     c     po_key_1      klist
     c                   kfld                    type
     c                   kfld                    pono

     c     po_key_2      klist
     c                   kfld                    type
     c                   kfld                    pono
     c                   kfld                    d5str#

     c     po_key_3      klist
     c                   kfld                    inumbr
     c                   kfld                    type
     c                   kfld                    pono
     c                   kfld                    d5str#

     c     rad_key       klist
     c                   kfld                    type
     c                   kfld                    pono
     c                   kfld                    d5str#
     c                   kfld                    iupc

     c     dup_key_1     klist
     c                   kfld                    d9u128
     c                   kfld                    d8upc

     c     dup_key_2     klist
     c                   kfld                    d9u128
     c                   kfld                    d5str#

     c     tot_key       klist
     c                   kfld                    d5pono
     c                   kfld                    d5str#
     c                   kfld                    inumbr

     c     a856_key      klist
     c                   kfld                    d5str#
     c                   kfld                    store5
     c                   kfld                    batch
     c                   kfld                    inumbr

     c     pre_key       klist
     c                   kfld                    d5pono
     c                   kfld                    inumbr

     c     pom_key       klist
     c                   kfld                    type
     c                   kfld                    pono

     c     asn_key_1     klist
     c                   kfld                    d9u128

     c     asn_key_2     klist
     c                   kfld                    h1shid
     c                   kfld                    d1bld#
     c                   kfld                    d5vnd#

     c     dts_key       klist
     c                   kfld                    d1bld#
     c                   kfld                    h1shid
     c                   kfld                    d5vnd#


     c     spk_key       klist
     c                   kfld                    d1bld#
     c                   kfld                    h1shid
     c                   kfld                    d5vnd#

     c     err_key       klist
     c                   kfld                    d5vnd#
     c                   kfld                    h1shid
     c                   kfld                    d1bld#

     c     s_err_key     klist
     c                   kfld                    hld_vnd2
     c                   kfld                    hld_asn
     c                   kfld                    hld_bol

     c     d_err_key     klist
     c                   kfld                    d5vnd#
     c                   kfld                    h1shid
     c                   kfld                    d1bld#
     c                   kfld                    d9u128
     c                   kfld                    d8upc

     c     e53_key       klist
     c                   kfld                    d5vnd#
     c                   kfld                    h1shid
     c                   kfld                    d1bld#
     c                   kfld                    d9u128

     c     upc_key       klist
     c                   kfld                    new_upc
     c                   kfld                    new_sku

     c     dst_key1      klist
     c                   kfld                    inumbr
     c                   kfld                    d5pono

     c     dst_key2      klist
     c                   kfld                    inumbr
     c                   kfld                    fakepo

     c                   open      lntopt

      ** GET THE MAX # OF DAYS THAT A VENDOR
      ** CAN SHIP EARLY
     c                   eval      ctlqs# = 965
     c     ctlqs#        chain     rlntopt                            49
     c                   z-add     ctlqnv        days

      ** GET THE MAX # OF DAYS THAT A VENDOR
      ** CAN SHIP PAST THE CANCEL DATE
     c                   eval      ctlqs# = 966
     c     ctlqs#        chain     rlntopt                            49
     c                   z-add     ctlqnv        past

      ** LOAD ASN ERROR MSG/OVRFLG TABLE
      *                  eval      ctlqs# = 972
      *    ctlqs#        chain     rlntopt                            49
      *                  movea     ovr_flg       flg

     c                   close     lntopt

     c                   open      asnerfpf
     c                   read      rasnerf
     c                   movea     eferr         flg
     c                   close     asnerfpf

     c                   open      tblstr
     c                   read      rtblstr                                21
     c                   dow       not *in21
     c                   eval      str_typ(strnum) = strhdo
     c                   eval      str_num(strnum) = strnum
     c                   eval      str_whs(strnum) = strwhs
     c                   eval      str_cmp(strnum) = stcomp
     c                   read      rtblstr                                21
     c                   end
     c                   close     tblstr

     c                   move      *all'0'       sum_err

     c                   eval      fakepo = '#######'

     c                   endsr

     orasn856   e            asn_out
     o                       stat
     o                       ovrflg
     o                       ctnqty
     o                       d8isiz
     o                       d5vnd#
     o                       d8upc
     orwrk856   e            wrk_out
     o                       stat
     o                       ovrflg
     o                       ctnqty
     o                       d8isiz
     o                       d5vnd#
     o                       d8upc
     orasntot   e            tot_out
     o                       shpqty
     orasndst   e            dst_out
     o                       dstqty
     orasnpre   e            pre_out
     o                       apqty
     orasnovr   e            ovr_out
     o                       aoqty
     ora856ch   e            a856_out
     o                       a8qty
