c     Table of exceedance probabilities shared by the sources with virtual
c     ruptures (types 9 and 10). For models that depend on magnitude, Rrup and
c     ZTOR only (NGA-East 7001-7017, 7501-7517 and 7601-7617, whose further
c     term depends on the site's Vs30, with sigmas 7101-7106 or a
c     fixed sigma), a rupture bin of one source needs the same probabilities
c     as the same bin of any other source, thickness branch or strike set, so
c     they are computed once per site at nodes of (magnitude, ln Rrup, ZTOR)
c     and kept. Each rupture bin's rate is split linearly between the nodes on
c     either side in ln Rrup and ZTOR, which keeps its mean ln Rrup and ZTOR.
c     The hazard of a source is then the sum over nodes of rate x table.

      module rt_mod
      implicit none
c     RT_NR, RT_OFF  ln Rrup nodes: node k at (k-RT_OFF)*rtDR
c     RT_NZ          ZTOR nodes: node k at (k-1)*rtDZ km
c     RT_NM          max number of magnitudes
c     RT_NC          table entries allocated at a time
      integer RT_NR, RT_OFF, RT_NZ, RT_NM, RT_NC
      parameter (RT_NR=700, RT_OFF=200, RT_NZ=41, RT_NM=200, RT_NC=128)
      real rtDR, rtDZ
      parameter (rtDR=0.02, rtDZ=1.0)
      type rtChunk
        real, allocatable :: p(:,:,:,:)
        real*8, allocatable :: h(:,:,:), e(:,:,:), eb(:,:,:,:)
      end type
      type (rtChunk), allocatable :: rtC(:)
      integer, allocatable :: rtIdx(:,:,:,:)
      integer rtN, rtNMag, rtNA, rtNI, rtNP
      real rtMag(RT_NM)
c     nodes of the current source and magnitude: rate and place
      real*8, allocatable :: rtW(:,:)
      integer rtNode, rtKR(RT_NR*RT_NZ), rtKZ(RT_NR*RT_NZ)
      end module rt_mod

c ------------------------------------------------------------------

      subroutine S39_TabClear ()

c     Forget the table (called at the start of each site)

      use rt_mod
      implicit none
      if ( allocated(rtC) ) deallocate ( rtC )
      if ( allocated(rtIdx) ) deallocate ( rtIdx )
      if ( allocated(rtW) ) deallocate ( rtW )
      rtN = 0
      rtNMag = 0
      rtNode = 0
      return
      end

c ------------------------------------------------------------------

      logical function S39_TabOK ( nProb, nAtten, jType, jcalc, scalc )

c     True if all models of this attenuation type depend on M, Rrup and ZTOR only

      implicit none
      include 'pfrisk.h'
      integer nProb, nAtten(MAX_PROB,4), jType, jcalc(MAX_PROB,4,MAX_ATTEN),
     1        scalc(MAX_PROB,4,MAX_ATTEN), iP, iA, j, k

      S39_TabOK = .false.
      do iP=1,nProb
        do iA=1,nAtten(iP,jType)
          j = -jcalc(iP,jType,iA)
          k = scalc(iP,jType,iA)
          if ( .not. ( (j .ge. 7001 .and. j .le. 7017) .or.
     1                 (j .ge. 7501 .and. j .le. 7517) .or.
     2                 (j .ge. 7601 .and. j .le. 7617) ) ) return
          if ( k .ge. 0 .and. ( k .lt. 7101 .or. k .gt. 7106 ) ) return
        enddo
      enddo
      S39_TabOK = .true.
      return
      end

c ------------------------------------------------------------------

      subroutine S39_TabBin ( mag, rrup, ztor, hPA, hWt, nProb, nInten, nAtten,
     1           jType, jcalc, scalc, sigfix, sigvaradd, gmScale, iMixture,
     2           gm_wt, specT, lgTestInten, sigTrunc, nEps, epsBins,
     3           vs, hT, eT, ebT )

c     One rupture bin: adds its probability hPA to the nodes (for S39_TabSum)
c     and returns, by level and period, its weighted hazard (hT), hazard x
c     epsilon (eT) and hazard by epsilon bin (ebT)

      use rt_mod
      implicit none
      include 'pfrisk.h'
      integer nProb, nInten(MAX_PROB), nAtten(MAX_PROB,4), jType,
     1        jcalc(MAX_PROB,4,MAX_ATTEN), scalc(MAX_PROB,4,MAX_ATTEN),
     2        iMixture(MAX_PROB,4,MAX_ATTEN), nEps
      real mag, rrup, ztor, vs, sigfix(MAX_PROB,4,MAX_ATTEN),
     1     sigvaradd(MAX_PROB,4,MAX_ATTEN), gmScale(MAX_PROB,4,MAX_ATTEN),
     2     gm_wt(MAX_PROB,4,MAX_ATTEN), specT(MAX_PROB),
     3     lgTestInten(MAX_PROB,MAX_INTEN), sigTrunc(MAX_PROB), epsBins(MAX_EPS)
      real*8 hPA, hWt, hT(MAX_INTEN,MAX_PROB), eT(MAX_INTEN,MAX_PROB),
     1       ebT(MAX_EPS,MAX_INTEN,MAX_PROB)
      integer iM, kr, kz, ir, iz, n, ic, is, iP
      real x, y, fr, fz
      real*8 w

      hT(:,1:nProb) = 0.d0
      eT(:,1:nProb) = 0.d0
      ebT(:,:,1:nProb) = 0.d0

      if ( .not. allocated(rtIdx) ) then
        rtNI = maxval( nInten(1:nProb) )
        rtNP = nProb
        rtNA = maxval( nAtten(1:nProb,1:4) )
        allocate ( rtIdx(RT_NR,RT_NZ,RT_NM,4), rtC(RT_NR*RT_NZ), rtW(RT_NR,RT_NZ) )
        rtIdx = 0
        rtW = 0.d0
      endif
      do iM=1,rtNMag
        if ( rtMag(iM) .eq. mag ) goto 10
      enddo
      rtNMag = rtNMag + 1
      call S21_CheckDim ( rtNMag, RT_NM, 'RT_NM     ' )
      iM = rtNMag
      rtMag(iM) = mag
 10   continue

      x = log(max(rrup,0.1))/rtDR + RT_OFF
      kr = max( 1, min( RT_NR-1, int(x) ) )
      fr = max( 0., min( 1., x - kr ) )
      y = max(ztor,0.)/rtDZ + 1.
      kz = min( RT_NZ-1, int(y) )
      fz = min( 1., y - kz )

      do iz=kz,kz+1
        do ir=kr,kr+1
          w = dble( merge( 1.-fr, fr, ir .eq. kr ) )*dble( merge( 1.-fz, fz, iz .eq. kz ) )
          if ( w .eq. 0.d0 ) cycle
          n = rtIdx(ir,iz,iM,jType)
          if ( n .eq. 0 ) then
c           (the node past a bin near the tables' limit of 1500 km is put at it)
            call S39_TabNode ( mag, min( exp((ir-RT_OFF)*rtDR), max(rrup,1500.) ), (iz-1)*rtDZ, nProb,
     1           nInten, nAtten, jType, jcalc, scalc, sigfix, sigvaradd,
     2           gmScale, iMixture, gm_wt, specT, lgTestInten, sigTrunc,
     3           nEps, epsBins, vs )
            n = rtN
            rtIdx(ir,iz,iM,jType) = n
          endif
          if ( rtW(ir,iz) .eq. 0.d0 ) then
            rtNode = rtNode + 1
            rtKR(rtNode) = ir
            rtKZ(rtNode) = iz
          endif
          rtW(ir,iz) = rtW(ir,iz) + w*hPA
          w = w*hPA*hWt
          ic = (n-1)/RT_NC + 1
          is = n - (ic-1)*RT_NC
          do iP=1,nProb
            hT(1:rtNI,iP) = hT(1:rtNI,iP) + w*rtC(ic)%h(:,iP,is)
            eT(1:rtNI,iP) = eT(1:rtNI,iP) + w*rtC(ic)%e(:,iP,is)
            ebT(1:nEps,1:rtNI,iP) = ebT(1:nEps,1:rtNI,iP) + w*rtC(ic)%eb(:,:,iP,is)
          enddo
        enddo
      enddo
      return
      end

c ------------------------------------------------------------------

      subroutine S39_TabNode ( mag, rrup, ztor, nProb, nInten, nAtten, jType,
     1           jcalc, scalc, sigfix, sigvaradd, gmScale, iMixture, gm_wt,
     2           specT, lgTestInten, sigTrunc, nEps, epsBins, vs )

c     Add a node to the table

      use rt_mod
      implicit none
      include 'pfrisk.h'
      integer nProb, nInten(MAX_PROB), nAtten(MAX_PROB,4), jType,
     1        jcalc(MAX_PROB,4,MAX_ATTEN), scalc(MAX_PROB,4,MAX_ATTEN),
     2        iMixture(MAX_PROB,4,MAX_ATTEN), nEps
      real mag, rrup, ztor, vs, sigfix(MAX_PROB,4,MAX_ATTEN),
     1     sigvaradd(MAX_PROB,4,MAX_ATTEN), gmScale(MAX_PROB,4,MAX_ATTEN),
     2     gm_wt(MAX_PROB,4,MAX_ATTEN), specT(MAX_PROB),
     3     lgTestInten(MAX_PROB,MAX_INTEN), sigTrunc(MAX_PROB), epsBins(MAX_EPS)
      integer iP, iA, k, ic, is, nI, iMix(MAX_ATTEN), iflag
      real lnY(MAX_ATTEN), sig(MAX_ATTEN), lgT(MAX_INTEN), lnM(51), sg(7101:7106), s,
     1     per, adj
      logical hM(51), hS(7101:7106)
      real*8 hG(MAX_INTEN,MAX_PROB,MAX_ATTEN), wt(MAX_INTEN,MAX_PROB,MAX_ATTEN),
     1       hSum(MAX_INTEN), eBin(MAX_EPS,MAX_INTEN), eSum(MAX_INTEN),
     2       hGc(MAX_INTEN,MAX_PROB,MAX_ATTEN,MAX_FTYPE,4)

      rtN = rtN + 1
      ic = (rtN-1)/RT_NC + 1
      is = rtN - (ic-1)*RT_NC
      call S21_CheckDim ( ic, RT_NR*RT_NZ, 'RT chunks ' )
      if ( is .eq. 1 ) allocate ( rtC(ic)%p(rtNI,rtNP,rtNA,RT_NC),
     1     rtC(ic)%h(rtNI,rtNP,RT_NC), rtC(ic)%e(rtNI,rtNP,RT_NC),
     2     rtC(ic)%eb(nEps,rtNI,rtNP,RT_NC) )
      rtC(ic)%p(:,:,:,is) = 0.
      rtC(ic)%h(:,:,is) = 0.d0
      rtC(ic)%e(:,:,is) = 0.d0
      rtC(ic)%eb(:,:,:,is) = 0.d0

      do iP=1,nProb
        nI = nInten(iP)
        hM = .false.
        hS = .false.
        do iA=1,nAtten(iP,jType)
c         k = 1-17 for models 7001-7017, 18-34 for 7501-7517, 35-51 for 7601-7617
          k = mod( -jcalc(iP,jType,iA), 100 )
          if ( -jcalc(iP,jType,iA) .gt. 7500 ) k = k + 17
          if ( -jcalc(iP,jType,iA) .gt. 7600 ) k = k + 17
          if ( .not. hM(k) ) then
            call S34_NGAEast_Med ( mag, rrup, specT(iP), mod(k-1,17)+1, per, lnM(k), iflag )
            if ( k .gt. 17 ) then
              call S34_NGAEast_ZtorAdj ( mag, ztor, specT(iP), adj, iflag )
              lnM(k) = lnM(k) + adj
            endif
            if ( k .gt. 34 ) then
              call S34_NGAEast_RS24Adj ( vs, specT(iP), per, adj, iflag )
              lnM(k) = lnM(k) + adj
            endif
            lnM(k) = lnM(k) - 6.89
            hM(k) = .true.
          endif
          lnY(iA) = lnM(k) + gmScale(iP,jType,iA)
          k = scalc(iP,jType,iA)
          if ( k .lt. 0 ) then
            s = sigfix(iP,jType,iA)
          else
            if ( .not. hS(k) ) then
              if ( k .eq. 7101 ) call S32_NGAEast_CompErgSig_Low ( mag, specT(iP), sg(k), iflag )
              if ( k .eq. 7102 ) call S32_NGAEast_CompErgSig_Cen ( mag, specT(iP), sg(k), iflag )
              if ( k .eq. 7103 ) call S32_NGAEast_CompErgSig_High ( mag, specT(iP), sg(k), iflag )
              if ( k .eq. 7104 ) call S32_NGAEast_CompSSSig_Low ( mag, specT(iP), sg(k), iflag )
              if ( k .eq. 7105 ) call S32_NGAEast_CompSSSig_Cen ( mag, specT(iP), sg(k), iflag )
              if ( k .eq. 7106 ) call S32_NGAEast_CompSSSig_High ( mag, specT(iP), sg(k), iflag )
              hS(k) = .true.
            endif
            s = sg(k)
          endif
          if ( sigvaradd(iP,jType,iA) .ne. 0. ) s = sqrt( s*s + sigvaradd(iP,jType,iA) )
          sig(iA) = max( s, 0.0001 )
          iMix(iA) = iMixture(iP,jType,iA)
          wt(1:nI,1,iA) = gm_wt(iP,jType,iA)
          hG(1:nI,1,iA) = 0.d0
        enddo
        lgT(1:nI) = lgTestInten(iP,1:nI)
        hSum(1:nI) = 0.d0
        eSum(1:nI) = 0.d0
        eBin = 0.d0
        call S39_RupHaz ( nAtten(iP,jType), nI, lnY, sig, iMix, lgT, sigTrunc(iP),
     1       1.d0, wt, nEps, epsBins, hG, hSum, eBin, eSum, .false., 1, hGc,
     2       iP, lgTestInten )
        do iA=1,nAtten(iP,jType)
          rtC(ic)%p(1:nI,iP,iA,is) = hG(1:nI,1,iA)
        enddo
        rtC(ic)%h(1:nI,iP,is) = hSum(1:nI)
        rtC(ic)%e(1:nI,iP,is) = eSum(1:nI)
        rtC(ic)%eb(:,1:nI,iP,is) = eBin(1:nEps,1:nI)
      enddo
      return
      end

c ------------------------------------------------------------------

      subroutine S39_TabSum ( mag, jType, nProb, nInten, nAtten, hG )

c     Add the sum over the nodes of rate x probability to hG, and clear the
c     nodes for the next magnitude

      use rt_mod
      implicit none
      include 'pfrisk.h'
      integer jType, nProb, nInten(MAX_PROB), nAtten(MAX_PROB,4), iM, i, n, ic, is,
     1        iP, iA
      real mag
      real*8 hG(MAX_INTEN,MAX_PROB,MAX_ATTEN), a(rtNI*rtNP*rtNA)

      if ( rtNode .eq. 0 ) return
      do iM=1,rtNMag
        if ( rtMag(iM) .eq. mag ) exit
      enddo
      a = 0.d0
      do i=1,rtNode
        n = rtIdx(rtKR(i),rtKZ(i),iM,jType)
        ic = (n-1)/RT_NC + 1
        is = n - (ic-1)*RT_NC
        call S39_Axpy ( rtNI*rtNP*rtNA, rtW(rtKR(i),rtKZ(i)), rtC(ic)%p(1,1,1,is), a )
        rtW(rtKR(i),rtKZ(i)) = 0.d0
      enddo
      rtNode = 0
      do iA=1,rtNA
        do iP=1,nProb
          if ( iA .gt. nAtten(iP,jType) ) cycle
          n = rtNI*( iP-1 + rtNP*(iA-1) )
          hG(1:nInten(iP),iP,iA) = hG(1:nInten(iP),iP,iA) + a(n+1:n+nInten(iP))
        enddo
      enddo
      return
      end

      subroutine S39_Axpy ( n, w, p, a )
      implicit none
      integer n, i
      real p(n)
      real*8 w, a(n)
      do i=1,n
        a(i) = a(i) + w*p(i)
      enddo
      return
      end
