      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RWH0740                                   |*
      *   DATE CREATED..:  1998-05-12                                |*
      *   S. R. NUMBER..:  7608                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Work with FUTLANPF                        |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      *                                                               *
      * -- STAND ALONE PROGRAM --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *
      *   DATE MODIFIED.: 2002-04-04
      *   S. R. NUMBER..: STONE
      *   CHANGED BY....: JEFF FLAKER
      *   DESCRIPTION...: STORE NUMBER EXPANSION
      *****************************************************************
     fwh0740fm  cf   e             workstn
     f                                     sfile(sfl1:rrn)
     ftblstr    if   e           k disk
     fmenuctl   if   e             disk    usropn
     ffutlanl1  uf   e           k disk    usropn
      *****************************************************************
STONEd*inwhs           s              3  0 Not needed************
     d hirrn           s              5  0
     d rrn             s              5  0

     d                sds
     d  progrm           *proc
     d  user                 254    263
      *****************************************************************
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

     c                   exsr      loadsfl

     c                   dow       not *inkc
     c                   write     btm1
     c                   exfmt     ctl1

     c                   select
      * F3 = End
     c                   when      *inkc
     c                   leave
      * F4 = Add stores to FUTLANPF
     c                   when      *inkd
     c                   call      'RWH0740A'
     c                   parm                    inwhs
     c                   parm                    whsnam
     c                   parm                    ctlctr
     c                   parm                    ctlscr
     c                   exsr      loadsfl
      * F5 = Accept entries
     c                   when      *inke
     c                   exsr      accept
     c                   leave
      * F7 = Refresh FUTLANPF with current lane/store file
     c                   when      *inkf
     c                   close     futlanl1
     c                   call      'WH0741CL'
     c                   open      futlanl1
     c                   exsr      loadsfl
     c                   endsl

     c                   enddo
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Validate warehouse
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_whs     begsr

     c                   clear                   errmsg
     c                   clear                   whsnam

     c                   do

STONEc*******Chain to TBLSTR w/3 pos str#---Was inwhs
     c     inwhs         chain     rtblstr                            50
     c                   if        *in50
     c                   eval      errmsg = 'Invalid location entered.'
     c                   leave
     c                   end

     c                   eval      whsnam = strnam

     c                   if        strhdo <> 'W'
     c                   eval      *in50 = '1'
     c                   eval      errmsg = 'Location is not a warehouse.'
     c                   end

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- look for records for warehouse entered
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     check_lan     begsr

     c                   clear                   errmsg

     c     inwhs         chain  (n)rfutlan                            51
     c                   if        *in51
     c                   eval      errmsg = 'No records exist in lane/+
     c                                      store file for warehouse +
     c                                      entered.'
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load subfile with lanes/stores in FUTLANPF
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadsfl       begsr

      * initialize subfile
     c                   eval      rrn = 0
     c                   eval      *in42 = '0'
     c                   clear                   error
     c                   write     ctl1

      * load subfile
     c     inwhs         chain  (n)rfutlan                            42
     c                   dow       not *in42

     c                   if        %subst(lslan:4:1) = *blanks
     c                   eval      %subst(lslan:3:2) = %subst(lslan:2:2)
     c                   eval      %subst(lslan:2:1) = '0'
     c                   endif

     c                   move      lslan         inlan
     c                   eval      instr = lsstr

      * Get store name
STONEc*******Chain to TBLSTR w/3 pos str#---Was lsstr
STONEc     lsstr         chain     rtblstr                            49
     c                   if        *in49
     c                   clear                   strnam
     c                   end

     c                   eval      rrn = rrn + 1
     c                   write     sfl1

     c     inwhs         reade  (n)rfutlan                                42
     c                   end

      * Setup control record / save highest rrn
     c                   eval      *in42 = '1'
     c                   eval      hirrn = rrn

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Accept entries
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     accept        begsr

      * Read all sfl records
     c                   do        hirrn         rrn

     c     rrn           chain     sfl1                               49
     c     lan_key       chain     rfutlan                            49
     c                   if        inlan = 0
     c                   delete    rfutlan
     c                   else
     c                   move      inlan         lslan
     c                   except
     c                   end

     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     lan_key       klist
     c                   kfld                    inwhs
     c                   kfld                    instr

     c                   open      menuctl
     c                   read      rmenuctl                               49
     c                   close     menuctl

     c                   eval      *in69 = '1'
     c                   open      futlanl1

     c                   endsr
      *****************************************************************
     orfutlan   e
     o                       lslan
