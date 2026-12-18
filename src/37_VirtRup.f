c ---------------------------------------------------------------------
c     Source type 9: gridded seismicity with virtual finite ruptures
c
c     The input is that of source type 3 (gridded seismicity, a .dat grid
c     file) plus a strike distribution (S37_RdStrikes). A type-9 source is
c     stored as source type 3 with vrFlag = 1, so the grid, rate, magnitude,
c     width-branch and depth code of type 3 is used unchanged.
c
c     Instead of the point-source correction (psCorFlag), each earthquake is
c     modelled as a rectangular rupture (length and width from the source's
c     area and aspect-ratio relations, width capped at the zone thickness)
c     placed with its hypocentre at a fraction HDR of the rupture width below
c     the top edge (HDR = 0.5, the default, centres it), and moved along dip,
c     if needed, to fit inside the zone [top, top + thickness]. For each
c     magnitude and rupture size the
c     geometry pass (S37_VirtRupDensity) goes over
c        horizontal distance bin x azimuth sector (10 deg)
c        x hypocentre depth (the type-3 depth steps and depth model)
c        x strike (the input strikes; each also with the opposite dip
c          direction when bothDir = 1)
c     computes Rrup and Rjb to each rectangle exactly (S37_RectDist), and adds
c     its rate fraction to a bin of ln(Rrup) of width VR_DLNR, optionally
c     split further into ZTOR bins of width dZtor (for ZTOR-dependent ground-
c     motion models). The ground-motion pass in the main program then loops
c     over the occupied bins (nLocX = vrNBin, nLocY = 1), using the
c     rate-weighted mean ln(Rrup), Rjb, ZTOR and hypocentre depth of each bin.
c
c     NGA-East medians depend on M and Rrup only (plus ZTOR with the ZTOR
c     adjustment, models 7501-7517), so for those models the binning only
c     approximates Rrup within a bin (about 1%).
c ---------------------------------------------------------------------

      module vr_mod

      implicit none

c     VR_MAXSTR   max number of strike axes per source (before adding the
c                 opposite dip direction)
c     VR_NBIN     number of ln(Rrup) bins; bin k holds
c                 (k-VR_OFF)*VR_DLNR <= ln(max(Rrup,0.1 km)) < (k-VR_OFF+1)*VR_DLNR
c     VR_SECT     azimuth sector width (deg)
c     VR_NZT      max number of ZTOR bins per Rrup bin (ZTOR beyond
c                 (VR_NZT-1)*dZtor goes in the last one)
c     VR_NOUT     max number of occupied bins
      integer VR_MAXSTR, VR_NBIN, VR_OFF, VR_MAXSECT, VR_NZT, VR_NOUT
      real VR_DLNR, VR_SECT
      parameter (VR_MAXSTR=72, VR_NBIN=700, VR_OFF=200, VR_MAXSECT=36,
     1           VR_DLNR=0.02, VR_SECT=10.0, VR_NZT=40,
     2           VR_NOUT=VR_NBIN*VR_NZT)

c     Per source (allocated to MAX_FLT by the fault-file reader)
c     vrFlag      1 = source type 9 (virtual ruptures), 0 = otherwise
c     vrNStr      number of strike axes
c     vrBoth      1 = each strike axis also with the opposite dip direction
c                 (strike + 180 deg), each with half the weight; 0 = as given
c     vrStr       strike axes (deg clockwise from north; dip to the right)
c     vrStrWt     weights of the strike axes (sum to 1)
c     vrHdr       hypocentre position down the rupture width, as a fraction of
c                 the width from the top edge (0.5 = centred)
c     vrDZt       ZTOR bin width (km); 0 = no ZTOR bins
      integer, allocatable :: vrFlag(:), vrNStr(:), vrBoth(:)
      real, allocatable :: vrStr(:,:), vrStrWt(:,:), vrHdr(:), vrDZt(:)

c     Horizontal rate density of the current source by distance bin and
c     azimuth sector (S37_CalcDistDensityAz)
      integer vrNSect
      real, allocatable :: vrDens(:,:)

c     Occupied (Rrup, ZTOR) bins of the current rupture (S37_VirtRupDensity)
      integer vrNBin
      real vrW(VR_NOUT), vrRrup(VR_NOUT), vrRjb(VR_NOUT), vrZtor(VR_NOUT),
     1     vrHypo(VR_NOUT)

      end module vr_mod

c ---------------------------------------------------------------------

      subroutine S37_Init ( maxFlt )

c     Allocate and clear the per-source type-9 arrays (called by the
c     fault-file reader before any source is read)

      use vr_mod
      implicit none
      integer maxFlt

      if ( allocated(vrFlag) ) deallocate ( vrFlag, vrNStr, vrBoth, vrStr, vrStrWt,
     1     vrHdr, vrDZt )
      allocate ( vrFlag(maxFlt), vrNStr(maxFlt), vrBoth(maxFlt),
     1           vrStr(maxFlt,VR_MAXSTR), vrStrWt(maxFlt,VR_MAXSTR),
     2           vrHdr(maxFlt), vrDZt(maxFlt) )
      vrFlag = 0
      vrNStr = 0
      vrBoth = 1
      vrStr = 0.
      vrStrWt = 0.
      vrHdr = 0.5
      vrDZt = 0.
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_RdStrikes ( iFlt, fName )

c     Read the strike distribution of a type-9 source from the fault file
c     (unit 10), after the grid file name:
c        nStrike  bothDir  [HDR  [dZtor]]
c                                 number of strike axes, opposite dip direction
c                                 flag; optionally the hypocentre position down
c                                 the rupture width as a fraction from the top
c                                 edge (default 0.5, centred) and the ZTOR bin
c                                 width in km (default 0, no ZTOR bins)
c        strike(1..nStrike)       strike axes (deg)
c        weight(1..nStrike)       weights
c     A negative nStrike gives -nStrike axes evenly spaced over 0-180 deg
c     (bothDir = 1) or 0-360 deg (bothDir = 0), at the centres of equal
c     intervals, with equal weights; the strike and weight lines are then
c     omitted.

      use vr_mod
      implicit none
      integer iFlt, n, i, ios
      real span, sum, hdr, dzt
      character*80 fName
      character*256 line

c     The optional values are taken only if they read as numbers, so a
c     trailing comment after nStrike and bothDir is still allowed
      read (10,'(a)',err=3001) line
      read (line,*,err=3001) n, vrBoth(iFlt)
      if ( vrBoth(iFlt) .ne. 0 .and. vrBoth(iFlt) .ne. 1 ) goto 3001
c     (a '/' ends a list-directed read without error, leaving the rest as set)
      hdr = 0.5
      dzt = 0.
      read (line,*,iostat=ios) i, i, hdr, dzt
      if ( ios .ne. 0 ) then
        hdr = 0.5
        dzt = 0.
        read (line,*,iostat=ios) i, i, hdr
        if ( ios .ne. 0 ) hdr = 0.5
      endif
      vrHdr(iFlt) = hdr
      vrDZt(iFlt) = dzt
      if ( vrHdr(iFlt) .lt. 0. .or. vrHdr(iFlt) .gt. 1. .or.
     1     vrDZt(iFlt) .lt. 0. ) then
        write (*,'( 2x,''Flt file error: HDR must be 0 to 1 and dZtor >= 0 (source type 9)'')')
        write (*,'( 2x,''From fault segment: '',a80)') fName
        stop 99
      endif
      if ( n .eq. 0 .or. abs(n) .gt. VR_MAXSTR ) then
        write (*,'( 2x,''Flt file error: number of strikes (source type 9) must be 1 to '',i3)')
     1        VR_MAXSTR
        write (*,'( 2x,''or -1 to -'',i3,'' for evenly spaced strikes'')') VR_MAXSTR
        write (*,'( 2x,''From fault segment: '',a80)') fName
        stop 99
      endif

      if ( n .lt. 0 ) then
        n = -n
        span = 180.
        if ( vrBoth(iFlt) .eq. 0 ) span = 360.
        do i=1,n
          vrStr(iFlt,i) = (i-0.5)*span/n
          vrStrWt(iFlt,i) = 1./n
        enddo
      else
        read (10,*,err=3002) (vrStr(iFlt,i),i=1,n)
        read (10,*,err=3003) (vrStrWt(iFlt,i),i=1,n)
        call S21_CheckWt ( vrStrWt(iFlt,1:n), n, fName, 'Strike              ' )
        sum = 0.
        do i=1,n
          sum = sum + vrStrWt(iFlt,i)
        enddo
        do i=1,n
          vrStrWt(iFlt,i) = vrStrWt(iFlt,i) / sum
        enddo
      endif
      vrNStr(iFlt) = n
      return

 3001 write (*,'( 2x,''Flt file error: nStrike, bothDir (source type 9)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
 3002 write (*,'( 2x,''Flt file error: strikes (source type 9)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
 3003 write (*,'( 2x,''Flt file error: strike weights (source type 9)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
      end

c ---------------------------------------------------------------------

      subroutine S37_CalcDistDensityAz ( iFlt, grid_a, grid_x, grid_y,
     1           grid_dx, grid_dy, grid_n, x0, y0, step, VarXstepFlag, xStep )

c     Rate density by horizontal distance bin and azimuth sector, as
c     S14_CalcDistDensity1 (same sub-cells, same distance bins, same
c     normalisation) with the azimuth of each sub-cell from the site.
c     With bothDir = 1 every rupture set is symmetric under a 180 deg
c     rotation, so azimuths are folded to 0-180 deg (18 sectors);
c     otherwise 36 sectors over 0-360 deg.

      use vr_mod
      implicit none
      include 'pfrisk.h'

      integer grid_n(MAX_FLT), iFlt, i, nx, ny, ix, iy, iBin, iSec,
     1        VarXstepFlag
      real grid_a(MAX_FLT,MAX_GRID), grid_x(MAX_GRID), grid_y(MAX_GRID),
     1     grid_dx, grid_dy, x0, y0, step, xStep, x, y, horDist, az, span, dr
      real*8 sum, rate1

      vrNSect = 18
      span = 180.
      if ( vrBoth(iFlt) .eq. 0 ) then
        vrNSect = 36
        span = 360.
      endif
      if ( .not. allocated(vrDens) ) allocate ( vrDens(MAX_DIST1,VR_MAXSECT) )
      vrDens = 0.

      nx = grid_dx/step + 1
      ny = grid_dy/step + 1
      sum = 0.d0

      do i=1,grid_n(iFlt)
        sum = sum + grid_a(iFlt,i)
        rate1 = grid_a(iFlt,i)/(nx*ny)
        if ( rate1 .eq. 0.d0 ) cycle
        x = step/2. + grid_x(i)
        do ix=1,nx
          y = step/2. + grid_y(i)
          do iy=1,ny
             horDist = sqrt( (x-x0)**2 + (y-y0)**2 )
             if (VarXstepFlag .eq. 1) then
               if (horDist .lt. 10.) then
                 iBin = int(horDist) + 1
               else if (horDist .lt. 26.) then
                 iBin = int((horDist-10.)/2.) + 11
               else if (horDist .lt. 59.) then
                 iBin = int((horDist-26.)/3.) + 19
               else if (horDist .lt. 151.) then
                 iBin = int((horDist-59.)/4.) + 30
               else
                 iBin = int((horDist-151.)/5.) + 53
               endif
             else
               dr = xStep
               iBin = int( horDist / dr ) + 1
             endif
             call S21_CheckDim ( iBin, MAX_DIST1, 'MAX_DIST1  ' )
             if ( horDist .gt. 0. ) then
               az = atan2( x-x0, y-y0 ) * 180./3.1415926
             else
               az = 0.
             endif
             az = modulo( az, span )
             iSec = min( int(az/VR_SECT) + 1, vrNSect )
             vrDens(iBin,iSec) = vrDens(iBin,iSec) + rate1
             y = y + step
          enddo
          x = x + step
        enddo
      enddo

      if ( sum .ne. 0.d0 ) vrDens = vrDens / sum

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_RectDist ( ex, ey, zc, hdr, sinS, cosS, sinD, cosD, rupLen,
     1           rupWidth, zTop, zBot, rrup, rjb, ztor )

c     Distances from the site (at the origin, on the surface) to a
c     rectangular rupture of length rupLen and down-dip width rupWidth with
c     the hypocentre (ex, ey, zc) (x east, y north, z down, km) at mid-length
c     and a fraction hdr of the width below the top edge (hdr = 0.5: the
c     hypocentre is the centre), moved along dip if needed so that the
c     rupture lies inside [zTop, zBot].
c     The strike (sinS, cosS) is clockwise from north, with the rupture
c     dipping to the right of the strike direction.
c     Returns Rrup, Rjb and the depth to the top of the rupture.

      implicit none
      real ex, ey, zc, hdr, sinS, cosS, sinD, cosD, rupLen, rupWidth, zTop,
     1     zBot, rrup, rjb, ztor
      real hz, shift, sd, cx, cy, cz, vx, vy, vz, a, b, qx, qy, qz, L2, W2, wh2,
     1     d0, c0x, c0y, c0z

      L2 = rupLen/2.
      W2 = rupWidth/2.

c     Down-dip unit vector (right of strike), z positive down
      vx = cosS*cosD
      vy = -sinS*cosD
      vz = sinD

c     Rupture centre: (0.5 - hdr) widths down dip of the hypocentre
      d0 = (0.5 - hdr)*rupWidth
      c0x = ex + d0*vx
      c0y = ey + d0*vy
      c0z = zc + d0*vz

c     Move the rupture along dip so that it fits inside the zone
      hz = W2*sinD
      shift = 0.
      if ( c0z - hz .lt. zTop ) shift = zTop - (c0z - hz)
      if ( c0z + hz + shift .gt. zBot ) shift = zBot - (c0z + hz)
      if ( c0z - hz + shift .lt. zTop ) shift = zTop - (c0z - hz)
      sd = 0.
      if ( sinD .gt. 1.e-6 ) sd = shift / sinD
      cx = c0x + sd*vx
      cy = c0y + sd*vy
      cz = c0z + sd*vz
      ztor = cz - hz

c     Rrup: closest point on the rectangle (clamped local coordinates)
      a = -(cx*sinS + cy*cosS)
      a = max( -L2, min( L2, a ) )
      b = -(cx*vx + cy*vy + cz*vz)
      b = max( -W2, min( W2, b ) )
      qx = cx + a*sinS + b*vx
      qy = cy + a*cosS + b*vy
      qz = cz + b*vz
      rrup = sqrt( qx*qx + qy*qy + qz*qz )

c     Rjb: closest point on the surface projection (a rectangle of length
c     rupLen and width rupWidth*cosD; across-strike unit vector (cosS,-sinS))
      wh2 = W2*cosD
      a = -(cx*sinS + cy*cosS)
      a = max( -L2, min( L2, a ) )
      b = -(cx*cosS - cy*sinS)
      b = max( -wh2, min( wh2, b ) )
      qx = cx + a*sinS + b*cosS
      qy = cy + a*cosS - b*sinS
      rjb = sqrt( qx*qx + qy*qy )

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_VirtRupDensity ( iFlt, distDensity, nLocXAS, xStep, yStep,
     1           thick, top, dip, rupLen, rupWidth, VarXstepFlag, VarYstepFlag,
     2           iDepthModel, depthParam, distmax )

c     Geometry pass for a type-9 source: the rate fraction of the source in
c     each ln(Rrup) bin (split into ZTOR bins of width vrDZt when vrDZt > 0)
c     for one magnitude and rupture size, with the rate-weighted mean
c     ln(Rrup), Rjb, ZTOR and hypocentre depth of each bin (vrNBin, vrW,
c     vrRrup, vrRjb, vrZtor, vrHypo in vr_mod).
c     The horizontal distance bins, depth steps and depth probabilities are
c     those of source type 3 (S28_nLocYcells, S13_CalcDepthProb).
c     Ruptures with both Rrup and Rjb beyond distmax are left out.

      use vr_mod
      implicit none
      include 'pfrisk.h'

      integer iFlt, nLocXAS, VarXstepFlag, VarYstepFlag, iDepthModel
      real distDensity(MAX_DIST1), xStep, yStep, thick, top, dip, rupLen,
     1     rupWidth, depthParam(MAX_FLT,3), distmax

      integer iLocX, iLocY, nLocY, iSec, iS, nS, k, kz
      real r_horiz, xs, ys, pLocY(MAXFLT_AS), sinS(2*VR_MAXSTR),
     1     cosS(2*VR_MAXSTR), wS(2*VR_MAXSTR), sinD, cosD, az, ex, ey, zc,
     2     rrup, rjb, ztor, zBot, st, pi, hdr, dzt
      real*8 w0, w1, w
      real*8, allocatable, save :: accW(:,:), accLnR(:,:), accRjb(:,:),
     1       accZtor(:,:), accHypo(:,:)

      if ( .not. allocated(accW) ) allocate ( accW(VR_NBIN,VR_NZT),
     1     accLnR(VR_NBIN,VR_NZT), accRjb(VR_NBIN,VR_NZT),
     2     accZtor(VR_NBIN,VR_NZT), accHypo(VR_NBIN,VR_NZT) )
      hdr = vrHdr(iFlt)
      dzt = vrDZt(iFlt)

      pi = 3.1415926
      sinD = sin(abs(dip)*pi/180.)
      cosD = cos(abs(dip)*pi/180.)
      zBot = top + thick

c     Strikes, each also with the opposite dip direction if bothDir = 1
      nS = 0
      do iS=1,vrNStr(iFlt)
        st = vrStr(iFlt,iS)*pi/180.
        nS = nS + 1
        sinS(nS) = sin(st)
        cosS(nS) = cos(st)
        wS(nS) = vrStrWt(iFlt,iS)
        if ( vrBoth(iFlt) .eq. 1 ) then
          wS(nS) = 0.5*wS(nS)
          nS = nS + 1
          sinS(nS) = -sin(st)
          cosS(nS) = -cos(st)
          wS(nS) = wS(nS-1)
        endif
      enddo

      if ( dzt .gt. 0. ) then
        accW = 0.d0
        accLnR = 0.d0
        accRjb = 0.d0
        accZtor = 0.d0
        accHypo = 0.d0
      else
        accW(:,1) = 0.d0
        accLnR(:,1) = 0.d0
        accRjb(:,1) = 0.d0
        accZtor(:,1) = 0.d0
        accHypo(:,1) = 0.d0
      endif

      do iLocX=1,nLocXAS
        if ( distDensity(iLocX) .eq. 0. ) cycle

c       Horizontal distance and depth step of this bin (as S28_nLocYcells)
        if (VarXstepFlag .eq. 1) then
          if (iLocX .lt. 11) then
            r_horiz = iLocX-0.5
          else if (iLocX .lt. 19) then
            r_horiz = 10. + 2.*(iLocX-10.5)
          else if (iLocX .lt. 30) then
            r_horiz = 26. + 3.*(iLocX-18.5)
          else if (iLocX .lt. 53) then
            r_horiz = 59. + 4.*(iLocX-29.5)
          else
            r_horiz = 151. + 5.*(iLocX-52.5)
          endif
        else
          xs = xStep
          r_horiz = xs*(iLocX-0.5)
        endif
        ys = yStep
        if (VarYstepFlag .eq. 1) then
          if (r_horiz .lt. 10.) then
            ys = 1.0
          else if (r_horiz .lt. 25.) then
            ys = 2.0
          else if (r_horiz .lt. 60.) then
            ys = 3.0
          else if (r_horiz .lt. 150.) then
            ys = 4.0
          else
            ys = 5.0
          endif
        endif
        nLocY = nint(thick / ys)
        if (nLocY .eq. 0) nLocY = 1
        ys = thick / nLocY
        call S21_CheckDim ( nLocY, MAXFLT_AS, 'MAXFLT_AS  ' )
        call S13_CalcDepthProb ( iDepthModel, depthParam, iFlt, pLocY,
     1       3, nLocY, ys, top, thick, rupWidth, dip )

        do iSec=1,vrNSect
          w0 = vrDens(iLocX,iSec)
          if ( w0 .eq. 0.d0 ) cycle
          az = (iSec-0.5)*VR_SECT*pi/180.
          ex = r_horiz*sin(az)
          ey = r_horiz*cos(az)
          do iLocY=1,nLocY
            if ( pLocY(iLocY) .eq. 0. ) cycle
            zc = top + (iLocY-0.5)*ys
            w1 = w0*pLocY(iLocY)
            do iS=1,nS
              call S37_RectDist ( ex, ey, zc, hdr, sinS(iS), cosS(iS), sinD,
     1             cosD, rupLen, rupWidth, top, zBot, rrup, rjb, ztor )
              if ( rrup .gt. distmax .and. rjb .gt. distmax ) cycle
              k = floor( log(max(rrup,0.1))/VR_DLNR ) + VR_OFF
              k = max( 1, min( VR_NBIN, k ) )
              kz = 1
              if ( dzt .gt. 0. ) kz = min( VR_NZT, floor( max(ztor,0.)/dzt ) + 1 )
              w = w1*wS(iS)
              accW(k,kz) = accW(k,kz) + w
              accLnR(k,kz) = accLnR(k,kz) + w*log(max(rrup,0.1))
              accRjb(k,kz) = accRjb(k,kz) + w*rjb
              accZtor(k,kz) = accZtor(k,kz) + w*ztor
              accHypo(k,kz) = accHypo(k,kz) + w*zc
            enddo
          enddo
        enddo
      enddo

c     Occupied bins, nearest first (shallowest first within an Rrup bin)
      vrNBin = 0
      do k=1,VR_NBIN
        do kz=1,VR_NZT
          if ( accW(k,kz) .gt. 0.d0 ) then
            vrNBin = vrNBin + 1
            vrW(vrNBin) = accW(k,kz)
            vrRrup(vrNBin) = exp( accLnR(k,kz)/accW(k,kz) )
            vrRjb(vrNBin) = min( accRjb(k,kz)/accW(k,kz), vrRrup(vrNBin) )
            vrZtor(vrNBin) = accZtor(k,kz)/accW(k,kz)
            vrHypo(vrNBin) = accHypo(k,kz)/accW(k,kz)
          endif
          if ( dzt .eq. 0. ) exit
        enddo
      enddo

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_VirtRupDist ( iBin, seismoDepth, dip, hypoDepth, distJB,
     1           distRup, ZTOR, distSeismo, distepi, disthypo, dipavgd, Rx, Ry,
     2           Ry0, HWFlag )

c     Distance parameters of Rrup bin iBin of a type-9 source (the bin's
c     rate-weighted means), in place of S14_CalcDist

      use vr_mod
      implicit none
      integer iBin, HWFlag
      real seismoDepth, dip, hypoDepth, distJB, distRup, ZTOR, distSeismo,
     1     distepi, disthypo, dipavgd, Rx, Ry, Ry0

      distRup = vrRrup(iBin)
      distJB = vrRjb(iBin)
      ZTOR = vrZtor(iBin)
      hypoDepth = vrHypo(iBin)
      if ( ZTOR .lt. seismoDepth ) then
        distSeismo = sqrt( distJB**2 + seismoDepth**2 )
      else
        distSeismo = distRup
      endif
      distepi = distJB
      disthypo = distRup
      Rx = distJB
      Ry = 0.0
      Ry0 = 0.0
      HWFlag = 0
      dipavgd = dip

      return
      end
