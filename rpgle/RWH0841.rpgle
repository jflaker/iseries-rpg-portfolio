      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RWH0841                                   |*
      *   DATE CREATED..:  1999-01-22                                |*
      *   S. R. NUMBER..:  8222                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Work with UPCSTRPF                        |*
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
      *   DATE MODIFIED.:  02/27/2002                                |*
      *   S. R. NUMBER..:  STONE
      *   PROGRAMMER....:  Jeff Flaker
      *   DESCRIPTION...:  STONE  - store number expansion           |*
      *                                                               *
      *****************************************************************
      *===============================================================*
      *                                                               *
      *   DATE MODIFIED.: 02/11/2004                                 |*
      *   PROJECT NAME..: UPCCONVJDA                                 |*
      *   MODIFIED BY...: EXW                                        |*
      *   DESCRIPTION...: Sunrise 2005 - UPC Expansion               |*
      *                   Modified Display Screen                    |*
      *                                                               *
      *===============================================================*
     fwh0841fm  cf   e             workstn
     f                                     sfile(sfl1:rrn)
     fpomdtl    if   e           k disk
     fupcstrl1  uf a e           k disk

     d*upc_ar1         s             13  0 dim(200)                             ERROR CODES
UPC  d upc_ar1         s             15  0 dim(200)                             ERROR CODES
     d*upc_ar2         s             24    dim(200)                             ERROR CODES
UPC  d upc_ar2         s             26    dim(200)                             ERROR CODES

     d kill_pgm        s              1

     d i1              s              4  0
     d inwhs           s              4  0
     d rrn             s              5  0
     d hirrn           s              5  0

     d                 ds
     d* upc_ds                       24
     d*  upc                         13    overlay(upc_ds:1)
     d*  cpk                          5    overlay(upc_ds:14)
     d*  cub                          5    overlay(upc_ds:19)
     d*  exc                          1    overlay(upc_ds:24)
UPC  d  upc_ds                       26
UPC  d   upc                         15    overlay(upc_ds:1)
UPC  d   cpk                          5    overlay(upc_ds:16)
UPC  d   cub                          5    overlay(upc_ds:21)
UPC  d   exc                          1    overlay(upc_ds:26)

     d                sds
     d  progrm           *proc
     d  user                 254    263

     c                   write     btm1
     c                   exfmt     ctl1

     c                   select
      * F3 = End
     c                   when      *inkc
     c                   eval      kill_pgm = 'Y'
     c                   eval      *inlr = '1'
     c                   return
      * F5 = Accept entries
     c                   when      *inke
     c                   exsr      edit
     c                   if        not *in50
     c                   exsr      accept
     c                   end
      * Else = Edit entries
     c                   other
     c                   exsr      edit
     c                   endsl
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load array with UPC's, case packs, and cubes
      *---   Group by UPC
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadarr       begsr

      * Read all records for PO number in POMDTL
     c     po_key        chain     rpomdtl                            42
     c                   dow       not *in42

      * If new UPC number...
     c     iupc          lookup    upc_ar1                                49
     c                   if        not *in49

     c                   eval      i1 = i1 + 1
     c                   eval      upc_ar1(i1) = iupc

      * See if upc has been previously setup in UPCCUBPF
      *   If not, use case pack in POMDTL
     c     upccub_key    chain  (n)rupcstr                            49
     c                   if        *in49
     c                   move      pompk         cpk
     c                   clear                   cub
     c                   clear                   exc
     c                   else
     c                   move      uccpk         cpk
     c                   move      uccub         cub
     c                   move      ucexc         exc
     c                   end

     c                   move      iupc          upc
      * Add to array
     c                   eval      upc_ar2(i1) = upc_ds
     c                   end

     c     po_key        reade     rpomdtl                                42
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load subfile with array UPC_AR2
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadsfl       begsr

     c                   sorta     upc_ar2

      * Read all entries in array
     c                   do        200           i1

     c                   eval      upc_ds = upc_ar2(i1)

     c                   if        upc  <> *blanks
     c                   move      upc           iupc
     c                   move      cpk           incpk
     c                   move      cub           incub
     c                   move      exc           exclude
     c                   eval      rrn = rrn + 1
     c                   write     sfl1
     c                   end

     c                   enddo

     c                   eval      hirrn = rrn

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Edit entries
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     edit          begsr

     c                   eval      *in50   = '0'
     c                   do        hirrn         i1

     c     i1            chain     sfl1                               49
     c                   clear                   error

     c                   if        exclude <> 'X'

     c                   if        incub <= 0
     c                   eval      *in50 = '1'
     c                   eval      error = 'Invalid Cube Entered'
     c                   else
     c                   if        incpk <= 0
     c                   eval      *in50 = '1'
     c                   eval      error = 'Invalid C/P Entered '
     c                   end
     c                   end

     c                   end

     c                   update    sfl1
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Accept entries
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     accept        begsr

      * Read all records in subfile
     c                   do        hirrn         i1

     c     i1            chain     sfl1                               49

     c     upccub_key    chain     rupcstr                            49
     c                   if        *in49
     c                   eval      ucwhs = inwhs
     c                   eval      ucupc = iupc
     c                   eval      uccub = incub
     c                   eval      uccpk = incpk
     c                   eval      ucexc = exclude
     c                   write     rupcstr
     c                   else
     c                   eval      uccub = incub
     c                   eval      uccpk = incpk
     c                   eval      ucexc = exclude
     c                   except
     c                   end

     c                   enddo

      * End program
     c                   eval      *inlr = '1'
     c                   return

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    kill_pgm
     c                   parm                    inwhs
     c                   parm                    inpot
     c                   parm                    inpon
     c                   parm                    whsnam
     c                   parm                    ctlctr
     c                   parm                    ctlscr

     c     po_key        klist
     c                   kfld                    inpot
     c                   kfld                    inpon

     c     upccub_key    klist
     c                   kfld                    inwhs
     c                   kfld                    iupc

     c                   exsr      loadarr
     c                   exsr      loadsfl

     c                   endsr

     orupcstr   e
     o                       uccub
     o                       uccpk
     o                       ucexc
