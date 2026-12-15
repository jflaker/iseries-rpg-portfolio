      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  RWH0840A                                  |*
      *   DATE CREATED..:  1999-01-22                                |*
      *   S. R. NUMBER..:  8222                                      |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Work with FUTSTRPF                        |*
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
      *
      *   DATE MODIFIED.: 2002-07-23
      *   S. R. NUMBER..: STONE
      *   CHANGED BY....: kxk
      *   DESCRIPTION...: STORE NUMBER EXPANSION
      *                                                               *
      *****************************************************************
     fwh0840fm  cf   e             workstn
     f                                     sfile(sfl1:rrn)
     ftblstr    if   e           k disk
     ffutstrl1  if a e           k disk
      *****************************************************************
     d rrn             s              5  0

     d                sds
     d  progrm           *proc
     d  user                 254    263
      *****************************************************************
     c                   write     btm1
     c                   exfmt     ctl1

     c                   select
      * F3 = end
     c                   when      *inkc
     c                   eval      *inlr = '1'
     c                   return
      * F5 = accept entries
     c                   when      *inke
     c                   exsr      edit
     c                   if        not *in50
     c                   exsr      accept
     c                   end
      * Else = edit entries
     c                   other
     c                   exsr      edit
     c                   endsl
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Accept entries
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     accept        begsr

      * Read all records in subfile
     c                   do        15            rrn

     c     rrn           chain     sfl1                               49
     c                   if        inlan <> 0
      * Make sure store does'nt already exist in file
     c     lan_key       setll     rfutstr                                49
     c                   if        not *in49
     c                   eval      lswhs = inwhs
     c                   eval      lsstr = instr
     c                   move      inlan         lslan
     c                   write     rfutstr
     c                   end
     c                   end

     c                   end

      * End program
     c                   eval      *inlr = '1'
     c                   return

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Edit subfile entries
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     edit          begsr

     c                   eval      *in50 = '0'
      * Read all records in subfile
     c                   do        15            rrn

     c     rrn           chain     sfl1                               49
     c                   clear                   error
     c                   clear                   strnam
      * Edit record if any entries were made
     c                   if        inlan <> 0 or instr <> 0

STONEc****Chain to TBLSTR w/3 pos fld****
STONEc     instr         chain     rtblstr                            49
     c                   if        *in49
     c                   eval      *in50 = '1'
     c                   eval      error = 'Invalid Store Number'
     c                   else
     c     lan_key       setll     rfutstr                                49
     c                   if        *in49
     c                   eval      *in50 = '1'
     c                   eval      error = 'Store Already Exists'
     c                   end
     c                   end

     c                   end

     c                   update    sfl1
     c                   end

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhs
     c                   parm                    whsnam
     c                   parm                    ctlctr
     c                   parm                    ctlscr

     c     lan_key       klist
     c                   kfld                    inwhs
     c                   kfld                    instr

      * Load subfile
     c                   do        15
     c                   eval      rrn = rrn + 1
     c                   write     sfl1
     c                   end
      * Setup control record
     c                   eval      *in42 = '1'

     c                   endsr
