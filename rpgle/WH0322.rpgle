      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0322                                    |*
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
      *   DATE MODIFIED.: 2002-05-17                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: LXS                                        |*
      *   DESCRIPTION...: Store Number Expansion - file INAUDDPF     |*
      *                   re-compile only.                           |*
      *                                                               *
      *****************************************************************
     faudqchwk  uf   e           k disk    rename(raudqch:workh)
     faudqcdwk  uf   e           k disk    rename(raudqcd:workd)
     faudqchl1  uf a e           k disk    prefix(h)
     faudqcdl1  uf a e           k disk    prefix(d)
     finauddl8  if   e           k disk

     d inwhs           s              4  0
     d invno           s              6  0
     d inbol           s             30

     d vbr             s             20    dim(500)

     d indx            s              3  0
     d today           s              8  0

      * Header File
     c     qc_key_1      chain     workh
     c                   delete    workh

     c     qc_key_1      chain     raudqch
     c                   if        %found
     c***>>              if        ahadt  < hahadt
     c***>>              eval      hahadt = ahadt
     c***>>              endif
     c                   eval      hahadt = today
     c                   eval      hahcrc = ahcrc
     c                   eval      hahcau = ahcau
     c                   eval      hahurc = ahurc
     c                   eval      hahuau = ahuau
     c                   eval      hahrrc = ahrrc
     c                   except
     c                   else
     c                   eval      hahwhs = ahwhs
     c                   eval      hahvno = ahvno
     c                   eval      hahbol = ahbol
     c                   eval      hahadt = ahadt
     c                   eval      hahcrc = ahcrc
     c                   eval      hahcau = ahcau
     c                   eval      hahurc = ahurc
     c                   eval      hahuau = ahuau
     c                   eval      hahrrc = ahrrc
     c                   write     raudqch
     c                   endif

      * Deatil File
     c     qc_key_1      setll     workd
     c     qc_key_1      reade     workd
     c                   dow       not %eof

     c                   if        aderr = 'DELETE'
     c                   exsr      dlt_vbr

     c                   else

     c                   if        aderr <> *blanks

     c     adlbr         chain     rinaudd
     c                   if        not %found
     c                   eval      ibdat = 0
     c                   endif

     c                   exsr      dlt_vbr

     c                   eval      dadwhs = adwhs
     c                   eval      dadvno = advno
     c                   eval      dadbol = adbol
     c                   eval      dadvbr = advbr
     c                   eval      dadpon = adpon
     c                   eval      dadupc = adupc
     c                   eval      dadcst = adcst
     c                   eval      dadaqt = adaqt
     c                   eval      dadart = adart
     c                   eval      dadeov = adeov
     c                   eval      dadesh = adesh
     c                   eval      dadesb = adesb
     c                   eval      dadert = adert
     c                   eval      daderr = aderr
     c                   eval      dadusr = adusr
     c                   eval      daddat = ibdat
     c                   write     raudqcd
     c                   endif

     c                   endif

     c                   delete    workd
     c     qc_key_1      reade     workd
     c                   enddo

     c                   eval      *inlr = '1'
     c                   return
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
      *--- Delete record in AUDQCDPF to overlay
      *=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     dlt_vbr       begsr

     c     advbr         lookup    vbr                                    49
     c                   if        not *in49

     c                   eval      indx = indx + 1
     c                   eval      vbr(indx) = advbr

     c     qc_key_2      setll     raudqcd
     c     qc_key_2      reade     raudqcd
     c                   dow       not %eof
     c                   delete    raudqcd
     c     qc_key_2      reade     raudqcd
     c                   enddo

     c                   endif

     c                   endsr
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

     c     qc_key_2      klist
     c                   kfld                    inwhs
     c                   kfld                    invno
     c                   kfld                    inbol
     c                   kfld                    advbr

     c     *date         mult      10000.0001    today

     c                   endsr

     oraudqch   e
     o                       hahadt
     o                       hahcrc
     o                       hahcau
     o                       hahurc
     o                       hahuau
     o                       hahrrc
