      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH6261                                    |*
      *   DATE CREATED..:  2001-11-01                                |*
      *   S. R. NUMBER..:  mxk____280                                |*
      *   WRITTEN BY....:  *REDACTED*                                   |*
      *   DESCRIPTION...:  View a simulator                          |*
      *                                                               *
      *****************************************************************
      *               |    PROGRAM CREATION NOTE                     |*
      * -- Stand Alone Program --                                     *
      *                                                               *
      *****************************************************************
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-06-25                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                   RFPIKPF                                     *
      *                                                               *
      *   DATE MODIFIED.: 2004-01-28                                 |*
      *   S. R. NUMBER..: UPC Expansion                              |*
      *   CHANGED BY....: LXS                                        |*
      *   DESCRIPTION...: Re-compile only.                           |*
      *                                                               *
      *****************************************************************
     fwh6261fm  cf   e             workstn
     fsimprmpf  if   e           k disk
     fsimpikpf  if   e           k disk    usropn
     frfpikpf   if   e           k disk
     ftblstr    if   e           k disk
     fmenuctl   if   e             disk

     d p_nombr         s              1

     d wrk_90          s              9  0

     d                sds
     d  program          *proc
     d  user                 254    263

     c                   exsr      get_curr
     c                   exsr      get_this
     c                   exsr      get_comb

     c                   dou       *inka
     c                   exfmt     scrn1
     c                   enddo

     c                   eval      *inlr  = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get current numbers
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_curr      begsr

     c     spwhs         setll     rrfpik
     c     spwhs         reade     rrfpik
     c                   dow       not %eof

     c                   if        pksts  = *blanks
     c                   eval      wrk_90 = pkcpk * pkqty

     c                   if        pknon = 'Y'
     c                   eval      ncc   = ncc + pkqty
     c                   eval      ncu   = ncu + wrk_90
     c                   else
     c                   eval      ccc   = ccc + pkqty
     c                   eval      ccu   = ccu + wrk_90
     c                   endif

     c                   eval      tcc   = tcc + pkqty
     c                   eval      tcu   = tcu + wrk_90
     c                   endif

     c     spwhs         reade     rrfpik
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Get this run's numbers
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_this      begsr

     c     *loval        setll     rsimpik
     c                   read      rsimpik
     c                   dow       not %eof

     c                   eval      wrk_90 = pkcpk * pkqty

     c                   if        pknon = 'Y'
     c                   eval      ntc   = ntc + pkqty
     c                   eval      ntu   = ntu + wrk_90
     c                   else
     c                   eval      ctc   = ctc + pkqty
     c                   eval      ctu   = ctu + wrk_90
     c                   endif

     c                   eval      ttc   = ttc + pkqty
     c                   eval      ttu   = ttu + wrk_90

     c                   read      rsimpik
     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Combine all numbers
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     get_comb      begsr

     c                   eval      cxc = ccc + ctc
     c                   eval      cxu = ccu + ctu

     c                   eval      nxc = ncc + ntc
     c                   eval      nxu = ncu + ntu

     c                   eval      txc = tcc + ttc
     c                   eval      txu = tcu + ttu

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    p_nombr

     c                   read      rmenuctl

     c                   if        p_nombr = 'Y'
     c                   exfmt     scrn2
     c                   eval      *inlr = '1'
     c                   return
     c                   endif

     c                   open      simpikpf

     c     user          chain     rsimprm
stonec     spwhs         chain     rtblstr

     c                   endsr
