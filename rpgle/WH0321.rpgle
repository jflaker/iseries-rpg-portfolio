      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0321                                    |*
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
      *                   Adjust field length for UPC & ADUSR         *
      *                   Change screen field ADUSR into ADUSER due   *
      *                   to lack of space for UPC.                   *
      *****************************************************************
     fwh0321fm  cf   e             workstn
     f                                     sfile(scrn1:rrn)
     ftblfld    if   e           k disk
     faudqcdl1  if   e           k disk    rename(raudqcd:promot)
     faudqcdwl  if   e           k disk
     faudqcdwk  uf   e           k disk    rename(raudqcd:workd)
      *****************************************************************
     d err             s             60    dim(1) ctdata perrcd(1)

     d inwhs           s              4  0

     d rrn             s              5  0
     d indx            s              5  0
     d hirrn           s              5  0

     d                sds
     d  program          *proc
     d  user                 254    263
      *****************************************************************
     c                   exsr      loadsfl

     c     start         tag
     c                   write     scrn0
     c                   exfmt     scrn2
      * End
     c                   if        *inkc
     c                   eval      *inlr = '1'
     c                   return
     c                   endif
      * Edit entries
     c                   exsr      editmods
     c     error         cabne     *blanks       start
      * Accept
     c                   if        *inki
     c                   exsr      movetofile
     c                   eval      *inlr = '1'
     c                   return
     c                   endif
      * Accept and Promote
     c                   if        *inkk
     c                   exsr      movetofile
     c                   callb     'WH0322'
     c                   parm                    inwhs
     c                   parm                    invno
     c                   parm                    inbol
     c                   eval      *inlr = '1'
     c                   return
     c                   endif

     c                   goto      start
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Load the subfile
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     loadsfl       begsr

      * initialize subfile
     c                   eval      rrn = 0
     c                   eval      *in42 = '0'
     c                   write     scrn2

     c     qc_key1       setll     raudqcd
     c     qc_key1       reade     raudqcd
     c                   dow       not %eof

     c     qc_key3       setll     promot
     c                   if        %equal
     c                   eval      flag  = 'Y'
     c                   eval      *in51 = '1'
     c                   else
     c                   eval      flag  = 'N'
     c                   eval      *in51 = '0'
     c                   endif

     c                   z-add     adaqt         asnq
     c                   z-add     adeov         ovrq
     c                   z-add     adesh         shtq
     c                   z-add     adesb         subq
     c                   eval      inerr = aderr

     c                   eval      rrn = rrn + 1
     c                   write     scrn1

     c     qc_key1       reade     raudqcd
     c                   enddo

     c                   eval      *in42 = '1'
     c                   eval      hirrn = rrn

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Edit modifications
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     editmods      begsr

     c                   eval      error = *blanks

     c                   do        hirrn         indx
     c     indx          chain     scrn1

     c                   eval      *in50 = '0'

     c                   if        flag = 'Y'
     c                   eval      *in51 = '1'
     c                   else
     c                   eval      *in51 = '0'
     c                   endif

     c                   if        %subst(inerr:1:1) = '?'
     c                   call      'WH0324'
     c                   parm      '    '        inerr
     c                   endif

     c                   movel     inerr         tblval
     c     tbl_key       setll     rtblfld
     c                   if        not %equal
     c                   eval      *in50 = '1'
     c                   eval      error = err(1)
     c                   endif

     c                   update    scrn1

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Put mods to file
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     movetofile    begsr

     c                   do        hirrn         indx
     c     indx          chain     scrn1

     c     qc_key2       chain     workd
     c                   eval      aderr = inerr
     c                   if        inerr = *blanks
upex c*                  clear                   adusr
upex c                   clear                   aduser
     c                   else
upex c*                  eval      adusr = user
upex c                   eval      aduser =  user
     c                   endif
     c                   except

     c                   enddo

     c                   endsr
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- One time routine
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *inzsr        begsr

     c     *entry        plist
     c                   parm                    inwhs
     c                   parm                    invno
     c                   parm                    inbol
     c                   parm                    strnam
     c                   parm                    asname

     c     tbl_key       klist
     c                   kfld                    tblnam
     c                   kfld                    tblval

     c     qc_key1       klist
     c                   kfld                    inwhs
     c                   kfld                    invno
     c                   kfld                    inbol

     c     qc_key2       klist
     c                   kfld                    inwhs
     c                   kfld                    invno
     c                   kfld                    inbol
     c                   kfld                    advbr
     c                   kfld                    adupc

     c     qc_key3       klist
     c                   kfld                    inwhs
     c                   kfld                    invno
     c                   kfld                    inbol
     c                   kfld                    advbr

     c                   movel     'QC_ERR'      tblnam

     c                   endsr

     oworkd     e
     o                       aderr
     o                       adusr
**
Errors exist. Correct errors before accepting or promoting. 01
