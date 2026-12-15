      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0533                                    |*
      *   DATE CREATED..:  2001-05-02                                |*
      *   S. R. NUMBER..:  mxk____257                                |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  Update non-con flags in RFPIKPF           |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      * -- stand alone program --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-07-25                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *
      *****************************************************************
     fwhsupcl1  if   e           k disk
     frfpiklb   uf   e           k disk

     d alpha_whs       s              4
     d alpha_sku       s              6
     d noncon          s              1

     d inwhs           s              4  0
     d insku           s              6  0

     c     upc_key       setll     rwhsupc
     c     upc_key       reade     rwhsupc
     c                   dow       not %eof

     c     pik_key       setll     rrfpik
     c     pik_key       reade     rrfpik
     c                   dow       not %eof

     c                   if        pksts = *blanks

     c                   if        noncon = '9'
     c                   eval      pknon = 'Y'
     c                   else
     c                   eval      pknon = 'N'
     c                   endif

     c                   except
     c                   endif

     c     pik_key       reade     rrfpik
     c                   enddo

     c     upc_key       reade     rwhsupc
     c                   enddo

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    alpha_whs
     c                   parm                    alpha_sku
     c                   parm                    noncon

     c     upc_key       klist
     c                   kfld                    inwhs
     c                   kfld                    insku

     c     pik_key       klist
     c                   kfld                    inwhs
     c                   kfld                    iupc

     c                   move      alpha_whs     inwhs
     c                   move      alpha_sku     insku

     c                   endsr

     orrfpik    e
     o                       pknon
