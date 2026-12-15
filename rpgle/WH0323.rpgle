      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0323                                    |*
      *   DATE CREATED..:  2001-02-20                                |*
      *   S. R. NUMBER..:                                            |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  QC audit error maintenance                |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      * -- BOUND BY COPY --                                           *
      *                                                               *
      * Entry module: WH0320                                          *
      *                  WH0321                                       *
      *                  WH0322                                       *
      *                  WH0323                                       *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-04-18                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                   Removed ALL stone entries..no longer needed|*
      *****************************************************************
     faudqchwk  uf   e           k disk
     faudqcdwk  uf   e           k disk
      *****************************************************************
     d inwhs           s              4  0
     d invno           s              6  0
     d inbol           s             30
      *****************************************************************
      * Header File
     c     qc_key_1      setll     raudqch
     c     qc_key_1      reade     raudqch
     c                   dow       not %eof
     c                   delete    raudqch
     c     qc_key_1      reade     raudqch
     c                   enddo

      * Deatil File
     c     qc_key_1      setll     raudqcd
     c     qc_key_1      reade     raudqcd
     c                   dow       not %eof
     c                   delete    raudqcd
     c     qc_key_1      reade     raudqcd
     c                   enddo

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhs
     c                   parm                    invno
     c                   parm                    inbol

     c     qc_key_1      klist
     c                   kfld                    inwhs
     c                   kfld                    invno
     c                   kfld                    inbol

     c                   endsr
