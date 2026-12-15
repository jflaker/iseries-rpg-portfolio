      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0320                                    |*
      *   DATE CREATED..:  2001-02-14                                |*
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
      *   DATE MODIFIED.: 2002-04-22                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                                                               *
      *   DATE MODIFIED.: 02/13/2004                                 |*
      *   S. R. NUMBER..: UPCCONVJDA   (UPCEX)                       |*
      *   CHANGED BY....: LXL                                        |*
      *   DESCRIPTION...: UPC EXPANSION PROJECT                      |*
      *                   RECOMPILE                                   *
      *****************************************************************
     fwh0320fm  cf   e             workstn
     f                                     sfile(scrn1:rrn)
     fapsupp    if   e           k disk
     faudqchwk  if   e           k disk
     fwhsdft    if   e           k disk    usropn
     ftblstr    if   e           k disk    usropn

     d inwhs           s              4  0
     d killpgm         s              1
     d promote         s              1
     d rrn             s              5  0

     d                sds
     d  program          *proc
     d  user                 254    263

     c                   exsr      loadsfl

     c     start         tag
     c                   write     scrn
     c                   write     scrn0
     c                   exfmt     scrn2
      * End
     c                   if        *inkc
     c                   eval      *inlr = '1'
     c                   return
     c                   endif
      * Refresh
     c                   if        *inke
     c                   exsr      loadsfl
     c                   goto      start
     c                   endif
      * Position to
     c                   if        invno <> 0
     c                   exsr      loadsfl
     c                   eval      invno = 0
     c                   goto      start
     c                   endif
      * Select/Delete/Promote
     c                   readc     scrn1                                  21
     c                   dow       not *in21
     c                   select
     c                   when      option = '1'
     c                   eval      option = ' '
     c                   update    scrn1
     c                   callb     'WH0321'
stonec                   parm                    inwhs
     c                   parm                    ahvno
     c                   parm                    ahbol
     c                   parm                    strnam
     c                   parm                    asname
     c                   when      option = '4'
     c                   eval      option = ' '
     c                   update    scrn1
     c                   callb     'WH0323'
     c                   parm                    inwhs
     c                   parm                    ahvno
     c                   parm                    ahbol
     c                   when      option = '7'
     c                   eval      option = ' '
     c                   update    scrn1
     c                   callb     'WH0322'
     c                   parm                    inwhs
     c                   parm                    ahvno
     c                   parm                    ahbol
     c                   endsl
     c                   readc     scrn1                                  21
     c                   enddo

     c                   exsr      loadsfl
     c                   goto      start
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load the subfile
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadsfl       begsr

      * initialize subfile
     c                   eval      rrn = 0
     c                   eval      *in42 = '0'
     c                   eval      *in69 = '0'
     c                   write     scrn2

     c                   select
     c                   when      invno <> 0
     c     qc_key        setll     raudqch
     c                   other
stonec     inwhs         setll     raudqch                                      was inwhs
     c                   endsl
      * read file depending on sort
stonec     inwhs         reade     raudqch
     c                   dow       not %eof

     c     ahvno         chain     rapsupp
     c                   if        not %found
     c                   clear                   asname
     c                   endif

     c                   eval      rrn = rrn + 1
     c                   write     scrn1

stonec     inwhs         reade     raudqch
     c                   enddo

     c                   if        rrn = 0
     c                   eval      *in69 = '1'
     c                   eval      rrn = rrn + 1
     c                   clear                   ahvno
     c                   clear                   asname
     c                   clear                   ahbol
     c                   write     scrn1
     c                   endif

     c                   eval      *in42 = '1'

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     qc_key        klist
     c                   kfld                    inwhs
     c                   kfld                    invno

     c                   open      whsdft
     c                   open      tblstr

     c                   call      'GETSTR'
stonec                   parm                    inwhs

7947 c                   if        inwhs <> *hival

 ""  c     inwhs         setll     rwhsdft
 ""  c                   if        not %equal
 ""  c                   eval      *inlr = '1'
 ""  c                   return
 ""  c                   endif

 ""  c                   else

 ""  c                   call      'GETWHS'
 ""  c                   parm                    inwhs
 ""  c                   parm                    killpgm
 ""  c                   if        killpgm = 'Y'
 ""  c                   eval      *inlr = '1'
 ""  c                   return
 ""  c                   endif

 ""  c                   endif

     c     inwhs         chain     rtblstr

     c                   close     whsdft
     c                   close     tblstr

     c                   endsr
