c     Hazard of one rupture (or bin) at one period for all ground-motion
c     models at once. Same sums as the loops over iAtten, jInten and iParam in
c     the main program, which keeps those loops for source type 7, the PC
c     method, synchronous ruptures and directivity.

      subroutine S39_RupHaz ( nA, nI, lnY, sig, iMix, lgT, sigTrunc,
     1           hPA, hWt, nEps, epsBins, hG, hSum, eBin, eSum,
     2           gcSpread, nGc, hGc, iProb, lgTest )

c     nA, nI        numbers of GMMs and test levels
c     lnY, sig      ln median and sigma of each GMM
c     iMix          mixture-model flag of each GMM
c     lgT           ln test levels
c     hPA           aleatory probability of the rupture (without magnitude)
c     hWt           rate of the magnitude, weighted over the branches, by level
c                   and GMM, times the GMM's weight
c     hG            + pRock*hPA by level and GMM
c     hSum          weighted hazard by level
c     eBin, eSum    weighted hazard by epsilon bin and level, and times epsilon
c     epsBins       the first and last bins are widened to take every epsilon,
c                   as S23_SetBin_Eps does
c     gcSpread      Gulf Coast adjustment with a spread of shifts (S38_Pex)
c     nGc, hGc      if nGc > 1 (probability pass of a cluster), + probability
c                   * hPA by adjustment branch

      use gcr_mod, only: gcPx, gcPb, gcDe, gcIb
      implicit none
      include 'pfrisk.h'
      logical gcSpread
      integer nGc, iGc, iProb
      real lgTest(MAX_PROB,MAX_INTEN)
      real*8 hGc(MAX_INTEN,MAX_PROB,MAX_ATTEN,MAX_FTYPE,4)
      integer nA, nI, iMix(MAX_ATTEN), nEps, iA, j, i
      real lnY(MAX_ATTEN), sig(MAX_ATTEN), lgT(MAX_INTEN),
     1     sigTrunc, epsBins(MAX_EPS), eps(MAX_INTEN), w(MAX_INTEN),
     2     w2(MAX_INTEN), s1, s2, eMin, eMax
      real*8 hPA, hWt(MAX_INTEN,MAX_PROB,MAX_ATTEN), hG(MAX_INTEN,MAX_PROB,MAX_ATTEN),
     1       hSum(MAX_INTEN),
     2       eBin(MAX_EPS,MAX_INTEN), eSum(MAX_INTEN), p(MAX_INTEN),
     3       p2(MAX_INTEN), hQ, hHw(MAX_INTEN)

      eMin = epsBins(1)
      eMax = epsBins(nEps)
      do iA=1,nA
        if ( sig(iA) .le. 0.0001 ) then
          eps(1:nI) = 0.
        else
          do j=1,nI
            eps(j) = ( lgT(j) - lnY(iA) )/sig(iA)
          enddo
        endif
        if ( gcSpread ) then
          call S38_Pex ( lnY(iA), lgTest, sig(iA), iProb, nI, sigTrunc, iMix(iA) )
          do j=1,nI
            p(j) = gcPx(j)
            if ( sig(iA) .gt. 0.0001 ) eps(j) = eps(j) - gcDe(j)/sig(iA)
          enddo
          if ( nGc .gt. 1 ) then
            do iGc=1,nGc
              do j=1,nI
                hGc(j,1,iA,1,iGc) = hGc(j,1,iA,1,iGc) + gcPb(gcIb(iGc),j)*hPA
              enddo
            enddo
          endif
        elseif ( iMix(iA) .eq. 0 ) then
          do j=1,nI
            w(j) = ( lgT(j) - lnY(iA) )/sig(iA)
          enddo
          call S39_Pex ( nI, w, sigTrunc, p )
        else
          s1 = sig(iA)*0.8
          s2 = sig(iA)*1.2
          do j=1,nI
            w(j) = ( lgT(j) - lnY(iA) )/s1
            w2(j) = ( lgT(j) - lnY(iA) )/s2
          enddo
          call S39_Pex ( nI, w, sigTrunc, p )
          call S39_Pex ( nI, w2, sigTrunc, p2 )
          do j=1,nI
            p(j) = 0.5*p(j) + 0.5*p2(j)
          enddo
        endif

        do j=1,nI
          hQ = p(j)*hPA
          hG(j,1,iA) = hG(j,1,iA) + hQ
          hHw(j) = hQ*hWt(j,1,iA)
          hSum(j) = hSum(j) + hHw(j)
          eSum(j) = eSum(j) + hHw(j)*eps(j)
        enddo

c       Epsilon bin: the first whose upper edge is not exceeded, searched
c       from the last level's bin
        i = 1
        do j=1,nI
          do while ( i .lt. nEps-1 )
            if ( eps(j) .le. epsBins(i+1) ) exit
            i = i + 1
          enddo
          do while ( i .gt. 1 )
            if ( eps(j) .gt. epsBins(i) ) exit
            i = i - 1
          enddo
          eBin(i,j) = eBin(i,j) + hHw(j)
        enddo
        do j=1,nI
          eMin = min( eMin, eps(j) )
          eMax = max( eMax, eps(j) )
        enddo
      enddo
      epsBins(1) = eMin
      epsBins(nEps) = eMax
      return
      end

c ------------------------------------------------------------------

      subroutine S39_Pex ( n, w, sigTrunc, p )

c     Probability of exceeding w standard deviations, truncated at -/+
c     sigTrunc and renormalised: pxceed3 and S27_NDTR3 (Abramowitz and Stegun
c     7.1.26) for n values at once. The exponential is written out so that the
c     loop vectorises: reduction to |r| < ln(2)/2 and a Taylor series to r**9
c     (relative error below 1e-11).

      implicit none
      include 'pfrisk.h'
      integer n, j
      real w(n), sigTrunc, tSave
      real*8 p(n), g1, cn, x2, t, x, r, e, g, p1, a1, a2, a3, a4, a5, ak,
     1       wd(MAX_INTEN), wT, rt2, ri2, cni, c5(MAX_INTEN), two(MAX_INTEN)
      integer*8 k(MAX_INTEN)
      equivalence (k, two)
      save tSave, g1, cn
      data tSave / -999.0 /
      data p1, a1, a2, a3, a4, a5 / 0.3275911, 0.254829592,
     1     -0.284496736, 1.421413741, -1.453152027, 1.061405429 /

      if ( sigTrunc .ne. tSave ) then
        call S27_NDTR3 ( sigTrunc, g1 )
        cn = 1.d0 - 2.d0*g1
        tSave = sigTrunc
      endif
      wT = sigTrunc
      rt2 = sqrt(2.)
      ri2 = 1.d0/rt2
      cni = 1.d0/cn

      do j=1,n
        wd(j) = w(j)
      enddo
      do j=1,n
        x2 = min( abs(wd(j)), 30.d0 )*ri2
        t = 1.d0/(1.d0 + p1*x2)
        x = -(x2*x2)
        ak = aint( x*1.4426950408889634d0 - 0.5d0 )
        r = ( x - ak*6.93147180369123816490d-1 ) - ak*1.90821492927058770002d-10
        e = 1.d0 + r*(1.d0 + r*(5.d-1 + r*(1.6666666666666667d-1
     1    + r*(4.1666666666666667d-2 + r*(8.3333333333333333d-3
     2    + r*(1.3888888888888889d-3 + r*(1.9841269841269841d-4
     3    + r*(2.4801587301587302d-5 + r*2.7557319223985891d-6))))))))
        c5(j) = 0.5d0*t*(a1 + t*(a2 + t*(a3 + t*(a4 + t*a5))))*e
        k(j) = ( int( ak, 8 ) + 1023_8 )*4503599627370496_8
      enddo
      do j=1,n
c       g is the upper tail for |w|; two = 2**ak. 1-(1-g) is not simplified:
c       it rounds as S27_NDTR3 does (in steps of 1e-16)
        g = c5(j)*two(j)
        g = 1.d0 - g
        g = merge( 1.d0 - g, g, wd(j) .gt. 0.d0 )
        g = ( g - g1 )*cni
        g = merge( 0.d0, g, wd(j) .gt. wT )
        p(j) = merge( 1.d0, g, wd(j) .lt. -wT )
      enddo
      return
      end

c ------------------------------------------------------------------

      subroutine S39_MomOn ( nProb, nAtten, jType, jcalc, scalc, mode )

c     ZTOR adjustment by moments if all models are 7501-7517 or 7601-7617 (otherwise the
c     ZTOR bins are kept)

      implicit none
      include 'pfrisk.h'
      integer nProb, nAtten(MAX_PROB,4), jType, jcalc(MAX_PROB,4,MAX_ATTEN),
     1        scalc(MAX_PROB,4,MAX_ATTEN), mode, iP, iA, j

      mode = 0
      do iP=1,nProb
        do iA=1,nAtten(iP,jType)
          j = -jcalc(iP,jType,iA)
          if ( .not. ( (j .ge. 7501 .and. j .le. 7517) .or.
     1                 (j .ge. 7601 .and. j .le. 7617) ) ) return
        enddo
      enddo
      mode = 1
      return
      end
