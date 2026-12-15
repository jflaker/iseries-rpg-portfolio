      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RWH0842                                   |*
      *   DATE CREATED..:  1999-01-22                                |*
      *   S. R. NUMBER..:  8222                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  PO inquiry by lane assignment             |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *                                                               *
      * -- STAND ALONE PROGRAM --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                              *
      *   DATE MODIFIED.:  02/27/2002                                *
      *   S. R. NUMBER..:  STRCONVJDA                                *
      *   PROGRAMMER....:  *REDACTED*  (MXM)                           *
      *   DESCRIPTION...:  STONED - CHANGE FROM 3 TO 4 POS STORE     *
      *                                                              *
      ****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-04-04                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                                                               *
      *   DATE MODIFIED.: 2002-07-23                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                                                               *
      *   DATE MODIFIED.: 2004-05-12                                 |*
      *   S. R. NUMBER..: WXS040426A                                 |*
      *   CHANGED BY....: *REDACTED*                                 |*
      *   DESCRIPTION...: WHSINTPF FIELDS ADDED.                     |*
      *                                                               *
      *****************************************************************
     fwh0842fm  cf   e             workstn
     f                                     sfile(sfl1:rrn)
     ftblstr    if   e           k disk
     fpomdtl    if   e           k disk
     fupcstrl1  if   e           k disk
     ffutstrl1  if   e           k disk
     fwhsintlh  if   e           k disk    rename(rwhsint:by_batch)
     fwhsintli  if   e           k disk    rename(rwhsint:by_upc)
     fmenuctl   if   e             disk    usropn
     freport    o    f  132        printer usropn oflind(*inov)
      *****************************************************************
     d lan_str         s              4  0 dim(9999)

     d unt_arr         s              9  0 dim(9999)
     d ctn_arr         s              9  0 dim(9999)
     d cub_arr         s             11  1 dim(9999)

     d strarr          s              4  0 dim(9999)
     d qtyarr          s              7  0 dim(9999)

     d units_0         s              9  0
     d carts_0         s              9  0
     d cubes_0         s             11  1

     d units_tt        s              9  0
     d carts_tt        s              9  0
     d cubes_tt        s             11  1

     d kill            s              1
     d whs_str         s              1
     d hi_lane         s              4

     d i1              s              4  0
     d i2              s              4  0
     d i3              s              4  0
     d i4              s              4  0
     d hld_whs         s              4  0
     d work_9_0        s              9  0
     d work_11_1       s             11  1
     d rrn             s              5  0
     d hirrn           s              5  0
     d xyz             s              5  0

     d                 ds
     d  po_8                          8
     d   pot                          1    overlay(po_8:1)
     d   pon                          6    overlay(po_8:2)

     d                sds
     d  progrm           *proc
     d  user                 254    263
      *****************************************************************
      * Do until a valid PO number is entered
     c                   dou       not *in52
      * Do until a warehouse finds records in FUTLANPF
     c                   dou       not *in51
      * Do until a valid warehouse is entered
     c                   dou       not *in50
     c                   exfmt     scr1
      * F3 = End
     c                   if        *inkc
     c                   eval      *inlr = '1'
     c                   return
     c                   end
      * Validate warehouse
     c                   exsr      check_whs
     c                   enddo
      * Make sure records exist in file FUTLANPF for warehouse
     c                   exsr      check_lan
     c                   enddo
      * Validate PO number
     c                   exsr      check_po
     c                   enddo

      * Load lane/store array
     c                   exsr      load_l_s

      * Edit UPC's in UPCCUBPF (cubes and case packs)
     c                   call      'RWH0841'
     c                   parm      'N'           kill
     c                   parm                    inwhs
     c                   parm                    inpot
     c                   parm                    inpon
     c                   parm                    whsnam
     c                   parm                    ctlctr
     c                   parm                    ctlscr
      * F3 pressed in previous program?
     c                   if        kill <> 'Y'

      * Load subfile
      *   If bulk order, use WHSINTPF to get stores
      *   else use POMDTL
     c     whs_str       caseq     'W'           lodarrint
     c                   cas                     lodarrpom
     c                   end
     c                   exsr      loadsfl

      * Display subfile
     c                   dow       not *inkc
     c                   write     btm1
     c                   exfmt     ctl1

     c                   select
     c                   when      *inkc
     c                   leave
     c                   when      *inkg
     c                   exsr      print_it
     c                   endsl

     c                   enddo

     c                   end
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Print subfile
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     print_it      begsr

     c                   open      report
     c                   except    head

     c                   do        hirrn         xyz
     c     xyz           chain     sfl1                               49
     c                   except    detl
     c   ov              except    head
     c                   enddo

     c                   except    finish
     c                   close     report

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Validate warehouse
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_whs     begsr

     c                   eval      *in50 = '0'
     c                   clear                   whsnam

     c     inwhs         chain     rtblstr                            50
     c                   if        *in50
     c                   eval      errmsg = 'Invalid location entered.'
     c                   else
     c                   eval      whsnam = strnam
     c                   if        strhdo <> 'W'
     c                   eval      *in50 = '1'
     c                   eval      errmsg = 'Location is not a warehouse.'
     c                   end
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Look for records for warehouse entered
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_lan     begsr

     c                   clear                   errmsg

     c     inwhs         chain     rfutstr                            51
     c                   if        *in51
     c                   eval      errmsg = 'No records exist in future +
     c                                      lane/store file for warehouse +
     c                                      entered.'
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Validate PO number
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_po      begsr

     c                   clear                   errmsg

     c     po_key        chain     rpomdtl                            52
     c                   if        *in52
     c                   eval      errmsg = 'Invalid PO number entered.'
     c                   else
     c     poloc         chain     rtblstr                            49
     c                   eval      whs_str = strhdo
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load lane/store array
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     load_l_s      begsr

     c                   clear                   hi_lane
     c                   clear                   lan_str

      * *in69 = '0' use current lane/store file
      * *in69 = '1' use future  lane/store file
     c     inwhs         chain     rfutstr                            21
     c                   dow       not *in21

     c                   if        %subst(lslan:4:1) = *blanks
     c                   eval      %subst(lslan:3:2) = %subst(lslan:2:2)
     c                   eval      %subst(lslan:2:1) = '0'
     c                   endif

     c                   move      lslan         lan_str(lsstr)

      * Save highest lane
     c                   if        lslan > hi_lane
     c                   eval      hi_lane = lslan
     c                   end

     c     inwhs         reade     rfutstr                                21
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load arrays with unit/carton/cube data from POMDTL
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     lodarrpom     begsr

      * Message on screen - *in70 = '0' >> data derived from POMDTL
     c                   eval      *in77 = '0'

     c                   clear                   units_0
     c                   clear                   carts_0
     c                   clear                   cubes_0
     c                   clear                   unt_arr
     c                   clear                   ctn_arr
     c                   clear                   cub_arr

      * Read all po records for PO number entered
     c     po_key        chain     rpomdtl                            21
     c                   dow       not *in21

      * Retrieve cubes and case packs for upc
     c     cubcpk_key    chain     rupcstr                            49
     c                   if        *in49
     c                   eval      uccub = 1
     c                   if        pompk = 0
     c                   eval      uccpk = 1
     c                   else
     c                   eval      uccpk = pompk
     c                   end
     c                   eval      ucexc = ' '
     c                   end

      * Only continue if UPC is not excluded
     c                   if        ucexc <> 'X'

      * Calculate cartons
     c                   eval      work_9_0  = pomqty / uccpk
      * Calculate cube
     c                   eval      work_11_1 = work_9_0 * uccub

     c                   eval      i1 = lan_str(poloc)

      * Accumulate cartons/cubes
      *   If i1 = 0 it is a "catch-all"
     c                   if        i1 = 0
     c                   eval      units_0 = units_0 + pomqty
     c                   eval      carts_0 = carts_0 + work_9_0
     c                   eval      cubes_0 = cubes_0 + work_11_1
     c                   else
     c                   eval      unt_arr(i1) = unt_arr(i1) + pomqty
     c                   eval      ctn_arr(i1) = ctn_arr(i1) + work_9_0
     c                   eval      cub_arr(i1) = cub_arr(i1) + work_11_1
     c                   end

     c                   end

     c     po_key        reade     rpomdtl                                21
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load arrays with unit/carton/cube data from WHSINTPF
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     lodarrint     begsr

      * Message on screen - *in70 = '1' >> data derived from WHSINTPF
     c                   eval      *in77 = '1'

     c                   clear                   units_0
     c                   clear                   carts_0
     c                   clear                   cubes_0
     c                   clear                   unt_arr
     c                   clear                   ctn_arr
     c                   clear                   cub_arr

      * Read all po records for PO number entered
     c     po_key        chain     rpomdtl                            21
     c                   dow       not *in21

      * Retrieve cubes and case packs for upc
     c     cubcpk_key    chain     rupcstr                            49
     c                   if        *in49
     c                   eval      uccub = 1
     c                   if        pompk = 0
     c                   eval      uccpk = 1
     c                   else
     c                   eval      uccpk = pompk
     c                   end
     c                   eval      ucexc = ' '
     c                   end

      * Only continue if UPC is not excluded
     c                   if        ucexc <> 'X'

     c                   clear                   i3
     c                   clear                   strarr
     c                   clear                   qtyarr

      * Get WHSINTPF records for upc
     c                   move      inpot         pot
     c                   move      inpon         pon
     c     batch_key1    setll     by_batch                               49
     c     *in49         caseq     '1'           get_int_b
     c                   cas                     get_int_u
     c                   end

     c                   do        i3            i2

      * Calculate cartons
     c                   eval      work_9_0  = qtyarr(i2) / uccpk
      * Calculate cube
     c                   eval      work_11_1 = work_9_0 * uccub

     c                   eval      i4 = strarr(i2)
     c                   eval      i1 = lan_str(i4)

      * Accumulate cartons/cubes
      *   If i1 = 0 it is a "catch-all"
     c                   if        i1 = 0
     c                   eval      units_0 = units_0 + qtyarr(i2)
     c                   eval      carts_0 = carts_0 + work_9_0
     c                   eval      cubes_0 = cubes_0 + work_11_1
     c                   else
     c                   eval      unt_arr(i1) = unt_arr(i1) + qtyarr(i2)
     c                   eval      ctn_arr(i1) = ctn_arr(i1) + work_9_0
     c                   eval      cub_arr(i1) = cub_arr(i1) + work_11_1
     c                   end

     c                   enddo

     c                   end

     c     po_key        reade     rpomdtl                                21
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get WHSINTPF stores and quantities for upc by batch/upc
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_int_b     begsr

     c     batch_key2    chain     by_batch                           22
     c                   dow       not *in22

     c                   dou       1 = 2

      * When WHSINTPF qty is less than case pack
      *   get out of loop
     c                   if        quanty < uccpk
     c                   leave
     c                   end

      * When PO qty is less than case pack
      *   get out of loop completly
     c                   if        pomqty < uccpk
     c                   goto      tag_b
     c                   end

      * Reduce POMDTL qty by WHSINTPF qty
     c                   eval      pomqty = pomqty - uccpk
     c                   eval      quanty = quanty - uccpk

     c                   eval      i1 = 1
     c     tostor        lookup    strarr(i1)                             49
     c                   if        not *in49
     c                   eval      i3 = i3 + 1
     c                   eval      strarr(i3) = tostor
     c                   eval      qtyarr(i3) = uccpk
     c                   else
     c                   eval      qtyarr(i1) = qtyarr(i1) + uccpk
     c                   end

     c                   enddo

     c     batch_key2    reade     by_batch                               22
     c                   enddo

     c     tag_b         tag
      * Any remaining qty belongs to whs being processed
     c                   if        pomqty > 0
     c                   eval      i1 = 1
     c     poloc         lookup    strarr(i1)                             49
     c                   if        not *in49
     c                   eval      i3 = i3 + 1
     c                   eval      strarr(i3) = poloc
     c                   eval      qtyarr(i3) = pomqty
     c                   else
     c                   eval      qtyarr(i1) = qtyarr(i1) + pomqty
     c                   end
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get WHSINTPF stores and quantities for upc by upc
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_int_u     begsr

     c     upc_key       chain     by_upc                             22
     c                   dow       not *in22

     c                   dou       1 = 2

      * When WHSINTPF qty is less than case pack
      *   get out of loop
     c                   if        quanty < uccpk
     c                   leave
     c                   end

      * When PO qty is less than case pack
      *   get out of loop completly
     c                   if        pomqty < uccpk
     c                   goto      tag_u
     c                   end

      * Reduce POMDTL qty by WHSINTPF qty
     c                   eval      pomqty = pomqty - uccpk
     c                   eval      quanty = quanty - uccpk

     c                   eval      i1 = 1
     c     tostor        lookup    strarr(i1)                             49
     c                   if        not *in49
     c                   eval      i3 = i3 + 1
     c                   eval      strarr(i3) = tostor
     c                   eval      qtyarr(i3) = uccpk
     c                   else
     c                   eval      qtyarr(i1) = qtyarr(i1) + uccpk
     c                   end

     c                   enddo

     c     upc_key       reade     by_upc                                 22
     c                   enddo

     c     tag_u         tag
      * Any remaining qty belongs to whs being processed
     c                   if        pomqty > 0
     c                   eval      i1 = 1
     c     poloc         lookup    strarr(i1)                             49
     c                   if        not *in49
     c                   eval      i3 = i3 + 1
     c                   eval      strarr(i3) = poloc
     c                   eval      qtyarr(i3) = pomqty
     c                   else
     c                   eval      qtyarr(i1) = qtyarr(i1) + pomqty
     c                   end
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load subfile with lane information
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadsfl       begsr

      * Total message
     c                   clear                   total

      * Total fields
     c                   clear                   units_tt
     c                   clear                   carts_tt
     c                   clear                   cubes_tt

      * initialize subfile
     c                   eval      rrn = 0
     c                   eval      *in42 = '0'
     c                   eval      *in43 = '0'
     c                   write     ctl1

      * If "catch-all" quantities exist write them out in lane 0
     c                   if        units_0 <> 0 or
     c                             carts_0 <> 0 or
     c                             cubes_0 <> 0
     c                   eval      lane = 0
     c                   eval      units = units_0
     c                   eval      carts = carts_0
     c                   eval      cubes = cubes_0
     c                   eval      units_tt = units_tt + units
     c                   eval      carts_tt = carts_tt + carts
     c                   eval      cubes_tt = cubes_tt + cubes
     c                   eval      rrn = rrn + 1
     c                   write     sfl1
     c                   end

      * Do as many times as we have lanes
     c                   move      hi_lane       i1
     c                   do        i1            i2

     c                   if        unt_arr(i2) <> 0 or
     c                             ctn_arr(i2) <> 0 or
     c                             cub_arr(i2) <> 0

     c                   eval      lane = i2
     c                   eval      units = unt_arr(i2)
     c                   eval      carts = ctn_arr(i2)
     c                   eval      cubes = cub_arr(i2)
     c                   eval      units_tt = units_tt + units
     c                   eval      carts_tt = carts_tt + carts
     c                   eval      cubes_tt = cubes_tt + cubes

     c                   eval      rrn = rrn + 1
     c                   write     sfl1
     c                   endif

     c                   enddo

      * Total line
     c                   eval      *in68 = '1'
     c                   eval      lane  = 0
     c                   eval      units = units_tt
     c                   eval      carts = carts_tt
     c                   eval      cubes = cubes_tt
     c                   eval      total = ' *** Total *** '
     c                   eval      rrn = rrn + 1
     c                   write     sfl1
     c                   eval      *in68 = '0'

     c                   eval      hirrn = rrn

      * Setup control record
     c                   eval      *in42 = '1'
     c                   eval      *in43 = '1'

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     po_key        klist
     c                   kfld                    inpot
     c                   kfld                    inpon

     c     batch_key1    klist
     c                   kfld                    inwhs
     c                   kfld                    po_8

     c     batch_key2    klist
     c                   kfld                    inwhs
     c                   kfld                    po_8
     c                   kfld                    iupc

     c     upc_key       klist
     c                   kfld                    inwhs
     c                   kfld                    iupc

     c     cubcpk_key    klist
     c                   kfld                    inwhs
     c                   kfld                    iupc

     c                   open      menuctl
     c                   read      rmenuctl                               49
     c                   close     menuctl

     c                   endsr
     oreport    E            HEAD           3 01
     o                                            7 'P.O. #'
     o                       inpot               10
     o                       inpon               18
     o          E            HEAD           2
     o                                           20 'Lane'
     o                                           40 'Units'
     o                                           60 'Cartons'
     o                                           80 'Cube'
     o          E            detl           1
     o                       lane          z     20
     o                       units         j     40
     o                       carts         j     60
     o                       cubes         j     80
     o                       total              100
     o          e            finish      1  1
     o                                           71 'End of Report'
