      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  PRG306                                    |*
      *   DATE CREATED..:  2000-12-07                                |*
      *   S. R. NUMBER..:                                            |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Purge WHSPEXPF                            |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      * -- Stand-Alone Program --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-04-23                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                                                               *
      *****************************************************************
     flntopt    if   e           k disk
      *****************************************************************
     d iso_date        s               d   datfmt(*iso)

     d no_days         s              3  0
     d option          s              4  0 inz(1306)
     d prg_date        s              8  0
      *****************************************************************
     c/exec sql
     c+ delete from whspexpf where pedat < :prg_date
     c/end-exec

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     option        chain     rlntopt
     c                   if        not %found
     c                   eval      *inlr = '1'
     c                   return
     c                   endif

     c                   z-add     ctlqnv        no_days

     c                   move      *date         iso_date
     c                   subdur    no_days:*D    iso_date
     c                   move      iso_date      prg_date

     c                   endsr
