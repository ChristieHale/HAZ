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
c     adjustment, models 7501-7517, 7601-7617), so for those models the binning only
c     approximates Rrup within a bin (about 1%).
c
c     Source type 10: areal source zone (polygon) with virtual finite
c     ruptures. Its input is that of source type 2 plus, after the polygon
c     vertices, the type-9 strike lines (S37_RdStrikes) and one line of edge
c     flags (S37_RdEdges): 1 = strict (ruptures may not extend beyond the
c     edge), 0 = leaky (the epicentre is inside, the rupture may extend
c     beyond). It is stored as source type 2 with vrFlag = 2. The zone is
c     filled with a lattice of epicentres (spacing = the source's sample
c     step), defined in geographic coordinates so the ruptures are the same
c     at every site. For each magnitude and rupture size the geometry pass
c     (S37_PolyRupDensity) goes over every epicentre x hypocentre depth x
c     strike, with the exact rupture position, and bins the ruptures as for
c     type 9. With strict edges, for each strike only the ruptures that lie
c     inside the strict edges are kept and their rates scaled up so the
c     rate is unchanged (ruptures uniform among the positions that fit); if
c     no rupture fits, the ruptures on the longest chords along strike are
c     used, cut to the chord.
c
c     Strikes are clockwise from north at the rupture (geographic). With
c     latitude/longitude input each is turned into the site's map frame
c     (azimuthal equidistant about the site, S20_ConvertCoordinates2) by the
c     angle between north at the rupture and the frame's y axis, so all
c     sites see the same ruptures. For type 9 the angle is taken at the
c     centre of each distance bin and azimuth sector.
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
c     VR_MAXEDGE  max number of polygon edges (source type 10)
      integer VR_MAXSTR, VR_NBIN, VR_OFF, VR_MAXSECT, VR_NZT, VR_NOUT,
     1        VR_MAXEDGE
      real VR_DLNR, VR_SECT
      parameter (VR_MAXSTR=72, VR_NBIN=700, VR_OFF=200, VR_MAXSECT=36,
     1           VR_DLNR=0.02, VR_SECT=10.0, VR_NZT=40,
     2           VR_NOUT=VR_NBIN*VR_NZT, VR_MAXEDGE=100)

c     Per source (allocated to MAX_FLT by the fault-file reader)
c     vrFlag      1 = source type 9 (gridded, virtual ruptures),
c                 2 = source type 10 (polygon, virtual ruptures), 0 = otherwise
c     vrNStr      number of strike axes
c     vrBoth      1 = each strike axis also with the opposite dip direction
c                 (strike + 180 deg), each with half the weight; 0 = as given
c     vrStr       strike axes (deg clockwise from north; dip to the right)
c     vrStrWt     weights of the strike axes (sum to 1)
c     vrHdr       hypocentre position down the rupture width, as a fraction of
c                 the width from the top edge (0.5 = centred)
c     vrDZt       ZTOR bin width (km); 0 = no ZTOR bins
c     vrNEdge     number of polygon edges (source type 10)
c     vrStrict    edge flags: 1 = strict, 0 = leaky (edge i joins vertices
c                 i and i+1; the last edge closes the polygon)
      integer, allocatable :: vrFlag(:), vrNStr(:), vrBoth(:), vrNEdge(:),
     1        vrStrict(:,:)
      real, allocatable :: vrStr(:,:), vrStrWt(:,:), vrHdr(:), vrDZt(:)

c     Epicentre lattice of each type-10 source (site independent): longitude
c     and latitude (or x, y in km), and rate fractions (sum to 1)
      type vr_lattice
        integer :: n = 0
        real*8, allocatable :: lon(:), lat(:)
        real, allocatable :: w(:)
      end type vr_lattice
      type(vr_lattice), allocatable :: vrLatt(:)

c     Current site (S37_SetSite): coordinates, and 1 if they are longitude
c     and latitude (iCoor = 1), so strikes are turned into the site frame
      integer vrGeo
      real*8 vrSiteLon, vrSiteLat

c     Horizontal rate density of the current source by distance bin and
c     azimuth sector, and the cosine and sine of the angle from the site
c     frame's y axis to north at the centre of each bin
c     (S37_CalcDistDensityAz)
      integer vrNSect
      real, allocatable :: vrDens(:,:), vrGc(:,:), vrGs(:,:)

c     Current type-10 source in the site frame (S37_PolySetup): epicentres,
c     their horizontal distance, rate fraction and north angle (cos, sin),
c     the polygon (vrNV edges, closed) and the strict edges
      integer vrNP, vrNSE, vrNV
      real vpvX(VR_MAXEDGE+1), vpvY(VR_MAXEDGE+1)
      real, allocatable :: vpX(:), vpY(:), vpR(:), vpW(:), vpCg(:), vpSg(:)
      real vsX1(VR_MAXEDGE), vsY1(VR_MAXEDGE), vsX2(VR_MAXEDGE),
     1     vsY2(VR_MAXEDGE)

c     Accumulators of the geometry pass, by ln(Rrup) bin, ZTOR bin and Gulf
c     Coast path class (one class without the adjustment); accG1 and accG2
c     are for the Gulf Coast path terms and their squares (38_GulfCoast.f)
      real*8, allocatable :: accW(:,:,:), accLnR(:,:,:), accRjb(:,:,:),
     1       accZtor(:,:,:), accHypo(:,:,:), accG1(:,:,:,:), accG2(:,:,:,:)

c     Occupied (Rrup, ZTOR) bins of the current rupture (S37_VirtRupDensity)
      integer vrNBin
      real vrW(VR_NOUT), vrRrup(VR_NOUT), vrRjb(VR_NOUT), vrZtor(VR_NOUT),
     1     vrHypo(VR_NOUT), vrG1(4,VR_NOUT), vrG2(4,VR_NOUT)

c     ZTOR adjustment by moments (S39_MomOn): the bins are not split by ZTOR;
c     each keeps the rate-weighted mean and variance of dZTOR of the NGA-East
c     ZTOR adjustment (S34_dZTOR, for magnitude vrMag) instead
c     vrMom       0 = ZTOR bins, 1 = mean and variance, 2 = mean only
c     ztOn, ztDz  the adjustment uses dZTOR = ztDz in place of the ZTOR argument
c     ztFm        its coefficient f_M, returned by S34_NGAEast_ZtorAdj
      integer vrMom
      logical ztOn
      real vrMag, ztDz, ztFm, vrDzM(VR_NOUT), vrDzV(VR_NOUT)
      real*8, allocatable :: accDz(:,:,:), accDz2(:,:,:)
      data vrMom, ztOn / 0, .false. /

      end module vr_mod

c ---------------------------------------------------------------------

      subroutine S37_Init ( maxFlt )

c     Allocate and clear the per-source type-9 arrays (called by the
c     fault-file reader before any source is read)

      use vr_mod
      implicit none
      integer maxFlt

      if ( allocated(vrFlag) ) deallocate ( vrFlag, vrNStr, vrBoth, vrStr, vrStrWt,
     1     vrHdr, vrDZt, vrNEdge, vrStrict, vrLatt )
      allocate ( vrFlag(maxFlt), vrNStr(maxFlt), vrBoth(maxFlt),
     1           vrStr(maxFlt,VR_MAXSTR), vrStrWt(maxFlt,VR_MAXSTR),
     2           vrHdr(maxFlt), vrDZt(maxFlt), vrNEdge(maxFlt),
     3           vrStrict(maxFlt,VR_MAXEDGE), vrLatt(maxFlt) )
      vrNEdge = 0
      vrStrict = 0
      vrGeo = 0
      vrSiteLon = 0.d0
      vrSiteLat = 0.d0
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
        write (*,'( 2x,''Flt file error: HDR must be 0 to 1 and dZtor >= 0 (source type 9 or 10)'')')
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

 3001 write (*,'( 2x,''Flt file error: nStrike, bothDir (source type 9 or 10)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
 3002 write (*,'( 2x,''Flt file error: strikes (source type 9 or 10)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
 3003 write (*,'( 2x,''Flt file error: strike weights (source type 9 or 10)'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
      end

c ---------------------------------------------------------------------

      subroutine S37_CalcDistDensityAz ( iFlt, grid_a, grid_x, grid_y,
     1           grid_dx, grid_dy, grid_n, x0, y0, step, VarXstepFlag, xStep,
     2           grid_long, grid_lat, grid_dlong, grid_dlat )

c     Rate density by horizontal distance bin and azimuth sector, as
c     S14_CalcDistDensity1 (same sub-cells, same distance bins, same
c     normalisation) with the azimuth of each sub-cell from the site.
c     With bothDir = 1 and x, y input every rupture set is symmetric under a
c     180 deg rotation, so azimuths are folded to 0-180 deg (18 sectors);
c     otherwise 36 sectors over 0-360 deg. With latitude and longitude the
c     angle to north at the centre of each bin is set too (vrGc, vrGs).

      use vr_mod
      use gcr_mod, only: gcOn, gcK, gcZ, gcD1, gcD2, gcDk
      implicit none
      include 'pfrisk.h'

      integer grid_n(MAX_FLT), iFlt, i, nx, ny, ix, iy, iBin, iSec,
     1        VarXstepFlag
      real grid_a(MAX_FLT,MAX_GRID), grid_x(MAX_GRID), grid_y(MAX_GRID),
     1     grid_dx, grid_dy, x0, y0, step, xStep, x, y, horDist, az, span, dr,
     2     r_horiz, cg, sg, f(4), S38_Size, a, amax,
     3     grid_long(MAX_FLT,MAX_GRID), grid_lat(MAX_FLT,MAX_GRID),
     4     grid_dlong(MAX_FLT), grid_dlat(MAX_FLT)
      real*8 sum, rate1
      integer nIn
      logical, allocatable :: mask(:,:)

      vrNSect = 18
      span = 180.
      if ( vrBoth(iFlt) .eq. 0 .or. vrGeo .eq. 1 ) then
        vrNSect = 36
        span = 360.
      endif
      if ( .not. allocated(vrDens) ) allocate ( vrDens(MAX_DIST1,VR_MAXSECT),
     1     vrGc(MAX_DIST1,VR_MAXSECT), vrGs(MAX_DIST1,VR_MAXSECT) )
      vrDens = 0.
      vrGc = 1.
      vrGs = 0.
      if ( gcOn ) then
        if ( .not. allocated(gcD1) ) allocate ( gcD1(4,MAX_DIST1,VR_MAXSECT),
     1       gcD2(4,MAX_DIST1,VR_MAXSECT), gcDk(MAX_DIST1,VR_MAXSECT) )
        gcD1 = 0.
        gcD2 = 0.
        gcDk = 1
      endif

      nx = grid_dx/step + 1
      ny = grid_dy/step + 1
      allocate ( mask(nx,ny) )
      sum = 0.d0

      do i=1,grid_n(iFlt)
        sum = sum + grid_a(iFlt,i)
        if ( grid_a(iFlt,i) .eq. 0. ) cycle
c       Sub-cells inside the source zone (all without a CLIP polygon)
        call S40_CellMask ( iFlt, grid_long(iFlt,i), grid_lat(iFlt,i),
     1       grid_dlong(iFlt), grid_dlat(iFlt), nx, ny, mask, nIn )
        rate1 = grid_a(iFlt,i)/nIn
c       Gulf Coast path: from the cell's closest point (0 in the site's cell;
c       of the whole cell also when it is clipped)
        if ( gcOn ) call S38_Path ( max(grid_x(i),min(x0,grid_x(i)+grid_dx)) - x0,
     1       max(grid_y(i),min(y0,grid_y(i)+grid_dy)) - y0, gcZ, f )
        x = step/2. + grid_x(i)
        do ix=1,nx
          y = step/2. + grid_y(i)
          do iy=1,ny
             if ( .not. mask(ix,iy) ) then
               y = y + step
               cycle
             endif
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
             if ( gcOn ) then
               gcD1(:,iBin,iSec) = gcD1(:,iBin,iSec) + rate1*f
               gcD2(:,iBin,iSec) = gcD2(:,iBin,iSec) + rate1*f**2
             endif
             y = y + step
          enddo
          x = x + step
        enddo
      enddo

      deallocate ( mask )

c     Gulf Coast path terms: means of each bin and sector, and its class
      if ( gcOn ) then
        amax = 0.
        do i=1,2
          do iBin=1,MAX_DIST1
            do iSec=1,vrNSect
              if ( vrDens(iBin,iSec) .eq. 0. ) cycle
              if ( i .eq. 1 ) then
                gcD1(:,iBin,iSec) = gcD1(:,iBin,iSec)/vrDens(iBin,iSec)
                gcD2(:,iBin,iSec) = gcD2(:,iBin,iSec)/vrDens(iBin,iSec)
                amax = max( amax, S38_Size(gcD1(1,iBin,iSec)) )
              elseif ( gcK .gt. 1 .and. amax .gt. 0. ) then
                a = S38_Size(gcD1(1,iBin,iSec))/amax
                gcDk(iBin,iSec) = min( gcK, int(a*gcK) + 1 )
              endif
            enddo
          enddo
        enddo
      endif

      if ( sum .ne. 0.d0 ) vrDens = vrDens / sum

c     North angle at the centre of each occupied bin
      if ( vrGeo .eq. 1 ) then
        do iBin=1,MAX_DIST1
          call S37_BinDist ( iBin, VarXstepFlag, xStep, r_horiz )
          do iSec=1,vrNSect
            if ( vrDens(iBin,iSec) .eq. 0. ) cycle
            az = (iSec-0.5)*VR_SECT*3.1415926/180.
            call S37_NorthXY ( r_horiz*sin(az), r_horiz*cos(az), cg, sg )
            vrGc(iBin,iSec) = cg
            vrGs(iBin,iSec) = sg
          enddo
        enddo
      endif

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_BinDist ( iLocX, VarXstepFlag, xStep, r_horiz )

c     Horizontal distance at the centre of distance bin iLocX (as
c     S28_nLocYcells)

      implicit none
      integer iLocX, VarXstepFlag
      real xStep, r_horiz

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
        r_horiz = xStep*(iLocX-0.5)
      endif
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_DepthStep ( r_horiz, yStep, VarYstepFlag, thick, nLocY, ys )

c     Number of hypocentre depth steps and step size at horizontal distance
c     r_horiz (as S28_nLocYcells)

      implicit none
      include 'pfrisk.h'
      integer VarYstepFlag, nLocY
      real r_horiz, yStep, thick, ys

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
      real cx, cy, cz

      call S37_RectPlace ( ex, ey, zc, hdr, sinS, cosS, sinD, cosD,
     1     rupWidth, zTop, zBot, cx, cy, cz, ztor )
      call S37_RectDistC ( cx, cy, cz, sinS, cosS, sinD, cosD, rupLen,
     1     rupWidth, rrup, rjb )
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_RectPlace ( ex, ey, zc, hdr, sinS, cosS, sinD, cosD,
     1           rupWidth, zTop, zBot, cx, cy, cz, ztor )

c     Centre (cx, cy, cz) and depth to top of the rupture of S37_RectDist

      implicit none
      real ex, ey, zc, hdr, sinS, cosS, sinD, cosD, rupWidth, zTop, zBot,
     1     cx, cy, cz, ztor
      real hz, shift, sd, vx, vy, vz, W2, d0, c0x, c0y, c0z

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
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_RectDistC ( cx, cy, cz, sinS, cosS, sinD, cosD, rupLen,
     1           rupWidth, rrup, rjb )

c     Rrup and Rjb from the site (origin) to the rectangle of length rupLen
c     and width rupWidth centred at (cx, cy, cz), strike (sinS, cosS), dip
c     (sinD, cosD), dipping to the right of the strike direction

      implicit none
      real cx, cy, cz, sinS, cosS, sinD, cosD, rupLen, rupWidth, rrup, rjb
      real vx, vy, vz, a, b, qx, qy, qz, L2, W2, wh2

      L2 = rupLen/2.
      W2 = rupWidth/2.
      vx = cosS*cosD
      vy = -sinS*cosD
      vz = sinD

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
      use gcr_mod, only: gcOn, gcCls, gcP1, gcP2, gcD1, gcD2, gcDk
      implicit none
      include 'pfrisk.h'

      integer iFlt, nLocXAS, VarXstepFlag, VarYstepFlag, iDepthModel
      real distDensity(MAX_DIST1), xStep, yStep, thick, top, dip, rupLen,
     1     rupWidth, depthParam(MAX_FLT,3), distmax

      integer iLocX, iLocY, nLocY, iSec, iS, nS
      real r_horiz, xs, ys, pLocY(MAXFLT_AS), sinS(2*VR_MAXSTR),
     1     cosS(2*VR_MAXSTR), wS(2*VR_MAXSTR), sinD, cosD, az, ex, ey, zc,
     2     rrup, rjb, ztor, zBot, st, pi, hdr, dzt, cg, sg, sinR, cosR
      real*8 w0, w1

      hdr = vrHdr(iFlt)
      dzt = vrDZt(iFlt)
      if ( vrMom .gt. 0 ) dzt = 0.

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

      call S37_AccClear ( dzt )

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
c         angle from the site frame's y axis to north at this bin
          cg = vrGc(iLocX,iSec)
          sg = vrGs(iLocX,iSec)
          if ( gcOn ) then
            gcP1 = gcD1(:,iLocX,iSec)
            gcP2 = gcD2(:,iLocX,iSec)
            gcCls = gcDk(iLocX,iSec)
          endif
          do iLocY=1,nLocY
            if ( pLocY(iLocY) .eq. 0. ) cycle
            zc = top + (iLocY-0.5)*ys
            w1 = w0*pLocY(iLocY)
            do iS=1,nS
              sinR = sinS(iS)*cg + cosS(iS)*sg
              cosR = cosS(iS)*cg - sinS(iS)*sg
              call S37_RectDist ( ex, ey, zc, hdr, sinR, cosR, sinD,
     1             cosD, rupLen, rupWidth, top, zBot, rrup, rjb, ztor )
              if ( rrup .gt. distmax .and. rjb .gt. distmax ) cycle
              call S37_AccAdd ( rrup, rjb, ztor, zc, w1*wS(iS), dzt )
            enddo
          enddo
        enddo
      enddo

      call S37_AccOut ( dzt )

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_AccClear ( dzt )

c     Clear the geometry-pass accumulators (only the first ZTOR bin is used
c     when dzt = 0)

      use vr_mod
      use gcr_mod, only: gcOn, gcK
      implicit none
      real dzt
      integer nz, nc

      nc = 1
      if ( gcOn ) nc = gcK
      if ( allocated(accW) ) then
        if ( size(accW,3) .ne. nc ) deallocate ( accW, accLnR, accRjb,
     1       accZtor, accHypo )
      endif
      if ( vrMom .gt. 0 ) then
        if ( allocated(accDz) ) deallocate ( accDz, accDz2 )
        allocate ( accDz(VR_NBIN,1,nc), accDz2(VR_NBIN,1,nc) )
        accDz = 0.d0
        accDz2 = 0.d0
      endif
      if ( .not. allocated(accW) ) allocate ( accW(VR_NBIN,VR_NZT,nc),
     1     accLnR(VR_NBIN,VR_NZT,nc), accRjb(VR_NBIN,VR_NZT,nc),
     2     accZtor(VR_NBIN,VR_NZT,nc), accHypo(VR_NBIN,VR_NZT,nc) )
      nz = 1
      if ( dzt .gt. 0. ) nz = VR_NZT
      accW(:,1:nz,:) = 0.d0
      accLnR(:,1:nz,:) = 0.d0
      accRjb(:,1:nz,:) = 0.d0
      accZtor(:,1:nz,:) = 0.d0
      accHypo(:,1:nz,:) = 0.d0

      if ( gcOn ) then
        if ( allocated(accG1) ) then
          if ( size(accG1,4) .ne. nc ) deallocate ( accG1, accG2 )
        endif
        if ( .not. allocated(accG1) ) allocate ( accG1(4,VR_NBIN,VR_NZT,nc),
     1       accG2(4,VR_NBIN,VR_NZT,nc) )
        accG1(:,:,1:nz,:) = 0.d0
        accG2(:,:,1:nz,:) = 0.d0
      endif
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_AccAdd ( rrup, rjb, ztor, zc, w, dzt )

c     Add a rupture of rate fraction w to its (ln Rrup, ZTOR) bin, in the
c     Gulf Coast path class gcCls (1 without the adjustment)

      use vr_mod
      use gcr_mod, only: gcOn, gcCls, gcP1, gcP2
      implicit none
      real rrup, rjb, ztor, zc, dzt
      real*8 w
      real lr
      integer k, kz, kc
      real dz

      lr = log(max(rrup,0.1))
      k = floor( lr/VR_DLNR ) + VR_OFF
      k = max( 1, min( VR_NBIN, k ) )
      kz = 1
      if ( dzt .gt. 0. ) kz = min( VR_NZT, floor( max(ztor,0.)/dzt ) + 1 )
      kc = gcCls
      accW(k,kz,kc) = accW(k,kz,kc) + w
      accLnR(k,kz,kc) = accLnR(k,kz,kc) + w*lr
      accRjb(k,kz,kc) = accRjb(k,kz,kc) + w*rjb
      accZtor(k,kz,kc) = accZtor(k,kz,kc) + w*ztor
      accHypo(k,kz,kc) = accHypo(k,kz,kc) + w*zc
      if ( vrMom .gt. 0 ) then
        call S34_dZTOR ( vrMag, ztor, dz )
        accDz(k,1,kc) = accDz(k,1,kc) + w*dz
        accDz2(k,1,kc) = accDz2(k,1,kc) + w*dz*dz
      endif
      if ( gcOn ) then
        accG1(:,k,kz,kc) = accG1(:,k,kz,kc) + w*gcP1
        accG2(:,k,kz,kc) = accG2(:,k,kz,kc) + w*gcP2
      endif
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_AccOut ( dzt )

c     Occupied bins, nearest first (shallowest first within an Rrup bin),
c     with the rate-weighted means of each bin

      use vr_mod
      use gcr_mod, only: gcOn
      implicit none
      real dzt
      integer k, kz, kc

      vrNBin = 0
      do k=1,VR_NBIN
        do kz=1,VR_NZT
          do kc=1,size(accW,3)
            if ( accW(k,kz,kc) .gt. 0.d0 ) then
              vrNBin = vrNBin + 1
              call S21_CheckDim ( vrNBin, VR_NOUT, 'VR_NOUT   ' )
              vrW(vrNBin) = accW(k,kz,kc)
              vrRrup(vrNBin) = exp( accLnR(k,kz,kc)/accW(k,kz,kc) )
              vrRjb(vrNBin) = min( accRjb(k,kz,kc)/accW(k,kz,kc), vrRrup(vrNBin) )
              vrZtor(vrNBin) = accZtor(k,kz,kc)/accW(k,kz,kc)
              vrHypo(vrNBin) = accHypo(k,kz,kc)/accW(k,kz,kc)
              if ( vrMom .gt. 0 ) then
                vrDzM(vrNBin) = accDz(k,kz,kc)/accW(k,kz,kc)
                vrDzV(vrNBin) = max( 0.d0, accDz2(k,kz,kc)/accW(k,kz,kc)
     1                          - (accDz(k,kz,kc)/accW(k,kz,kc))**2 )
                if ( vrMom .eq. 2 ) vrDzV(vrNBin) = 0.
              endif
              if ( gcOn ) then
                vrG1(:,vrNBin) = accG1(:,k,kz,kc)/accW(k,kz,kc)
                vrG2(:,vrNBin) = accG2(:,k,kz,kc)/accW(k,kz,kc)
              endif
            endif
          enddo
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

c ---------------------------------------------------------------------

      subroutine S37_SetSite ( siteX, siteY, iCoor )

c     Current site, for turning geographic strikes into the site frame

      use vr_mod
      implicit none
      integer iCoor
      real siteX, siteY

      vrSiteLon = siteX
      vrSiteLat = siteY
      vrGeo = 0
      if ( iCoor .eq. 1 ) vrGeo = 1
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_Fwd ( lon, lat, x, y )

c     Site-frame x (east), y (north) in km of a point, as
c     S20_ConvertCoordinates2 (azimuthal equidistant about the site,
c     spherical earth of radius 6371 km), in double precision

      use vr_mod
      implicit none
      real*8 lon, lat, x, y
      real*8 d2r, p1, p2, dl, a, c, dist, b

      d2r = 3.14159265358979d0/180.d0
      p1 = vrSiteLat*d2r
      p2 = lat*d2r
      dl = (lon - vrSiteLon)*d2r
      a = sin((p2-p1)/2.d0)**2 + cos(p1)*cos(p2)*sin(dl/2.d0)**2
      c = 2.d0*atan2( sqrt(a), sqrt(max(1.d0-a,0.d0)) )
      dist = 6371.d0*c
      if ( dist .eq. 0.d0 ) then
        b = 0.d0
      else
        b = atan2( sin(dl)*cos(p2), cos(p1)*sin(p2) - sin(p1)*cos(p2)*cos(dl) )
      endif
      x = dist*sin(b)
      y = dist*cos(b)
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_NorthLL ( lon, lat, cg, sg )

c     Cosine and sine of the angle (clockwise) from the site frame's y axis
c     to north at the point (lon, lat)

      implicit none
      real*8 lon, lat, x1, y1, x2, y2, g
      real cg, sg

      call S37_Fwd ( lon, lat, x1, y1 )
      call S37_Fwd ( lon, lat + 1.d-3, x2, y2 )
      g = atan2( x2-x1, y2-y1 )
      cg = cos(g)
      sg = sin(g)
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_NorthXY ( x, y, cg, sg )

c     As S37_NorthLL for the point at site-frame (x, y) km

      use vr_mod
      implicit none
      real x, y, cg, sg
      real*8 d2r, d, b, p1, l1, p2, l2

      d2r = 3.14159265358979d0/180.d0
      d = sqrt( dble(x)**2 + dble(y)**2 ) / 6371.d0
      b = atan2( dble(x), dble(y) )
      p1 = vrSiteLat*d2r
      l1 = vrSiteLon*d2r
      p2 = asin( sin(p1)*cos(d) + cos(p1)*sin(d)*cos(b) )
      l2 = l1 + atan2( sin(b)*sin(d)*cos(p1), cos(d) - sin(p1)*sin(p2) )
      call S37_NorthLL ( l2/d2r, p2/d2r, cg, sg )
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_RdEdges ( iFlt, n, lon, lat, fName )

c     Read the edge flags of a type-10 source from the fault file (unit 10),
c     after its strike lines: one flag per polygon edge, in vertex order
c     (edge i joins vertices i and i+1; the last edge closes the polygon,
c     so a polygon whose last vertex repeats the first has n-1 edges),
c     1 = strict, 0 = leaky; or a single flag for all edges.

      use vr_mod
      implicit none
      integer iFlt, n, nE, i, ios, f(VR_MAXEDGE)
      real lon(n), lat(n)
      character*80 fName
      character*512 line

      nE = n
      if ( lon(n) .eq. lon(1) .and. lat(n) .eq. lat(1) ) nE = n - 1
      if ( nE .lt. 3 .or. nE .gt. VR_MAXEDGE ) then
        write (*,'( 2x,''Flt file error: a type-10 polygon needs 3 to '',i4,'' edges'')')
     1        VR_MAXEDGE
        write (*,'( 2x,''From fault segment: '',a80)') fName
        stop 99
      endif
      vrNEdge(iFlt) = nE

      read (10,'(a)',err=3001) line
      read (line,*,iostat=ios) (f(i),i=1,nE)
      if ( ios .ne. 0 ) then
        read (line,*,err=3001) f(1)
        do i=2,nE
          f(i) = f(1)
        enddo
      endif
      do i=1,nE
        if ( f(i) .ne. 0 .and. f(i) .ne. 1 ) goto 3001
        vrStrict(iFlt,i) = f(i)
      enddo
      return

 3001 write (*,'( 2x,''Flt file error: edge flags (source type 10): one per edge'',
     1        '' (1 = strict, 0 = leaky), or one for all edges'')')
      write (*,'( 2x,''From fault segment: '',a80)') fName
      stop 99
      end

c ---------------------------------------------------------------------

      subroutine S37_PolyLattice ( iFlt, n, lon, lat, step )

c     Epicentre lattice of a type-10 source: points at spacing step (km)
c     inside the polygon, on a square lattice in a local frame about the
c     polygon's mean vertex (east-west scaled by cos(latitude) of that
c     point), each with a rate fraction proportional to the area it
c     represents. With x, y input the lattice is in those units.

      use vr_mod
      implicit none
      integer iFlt, n
      real lon(n), lat(n), step
      integer nv, i, j, k, nx, ny, np, m
      real*8 lon0, lat0, kx, ky, xmin, xmax, ymin, ymax, x, y, ox, oy,
     1       xv(n), yv(n), sw, d2r
      real*8, allocatable :: tl(:), tb(:)
      real, allocatable :: tw(:)
      logical inside

      nv = n
      if ( lon(n) .eq. lon(1) .and. lat(n) .eq. lat(1) ) nv = n - 1
      d2r = 3.14159265358979d0/180.d0
      lon0 = 0.d0
      lat0 = 0.d0
      do i=1,nv
        lon0 = lon0 + lon(i)/nv
        lat0 = lat0 + lat(i)/nv
      enddo
      if ( vrGeo .eq. 1 ) then
        kx = 111.12d0*cos(lat0*d2r)
        ky = 111.12d0
      else
        kx = 1.d0
        ky = 1.d0
      endif
      do i=1,nv
        xv(i) = (lon(i) - lon0)*kx
        yv(i) = (lat(i) - lat0)*ky
      enddo
      xmin = minval(xv(1:nv))
      xmax = maxval(xv(1:nv))
      ymin = minval(yv(1:nv))
      ymax = maxval(yv(1:nv))
      nx = max( 1, ceiling( (xmax-xmin)/step ) )
      ny = max( 1, ceiling( (ymax-ymin)/step ) )
c     lattice centred on the bounding box
      ox = xmin + ( (xmax-xmin) - nx*step )/2.d0
      oy = ymin + ( (ymax-ymin) - ny*step )/2.d0
      allocate ( tl(nx*ny), tb(nx*ny), tw(nx*ny) )
      np = 0
      do i=1,nx
        x = ox + (i-0.5d0)*step
        do j=1,ny
          y = oy + (j-0.5d0)*step
c         even-odd rule
          inside = .false.
          k = nv
          do m=1,nv
            if ( (yv(m) .gt. y) .neqv. (yv(k) .gt. y) ) then
              if ( x .lt. xv(m) + (y-yv(m))*(xv(k)-xv(m))/(yv(k)-yv(m)) )
     1          inside = .not. inside
            endif
            k = m
          enddo
          if ( .not. inside ) cycle
          np = np + 1
          tl(np) = lon0 + x/kx
          tb(np) = lat0 + y/ky
          tw(np) = 1.
          if ( vrGeo .eq. 1 ) tw(np) = cos(tb(np)*d2r)/cos(lat0*d2r)
        enddo
      enddo
      if ( np .eq. 0 ) then
c       zone smaller than the lattice spacing: one point at its mean vertex
        np = 1
        tl(1) = lon0
        tb(1) = lat0
        tw(1) = 1.
      endif

      if ( allocated(vrLatt(iFlt)%lon) ) deallocate ( vrLatt(iFlt)%lon,
     1     vrLatt(iFlt)%lat, vrLatt(iFlt)%w )
      allocate ( vrLatt(iFlt)%lon(np), vrLatt(iFlt)%lat(np),
     1           vrLatt(iFlt)%w(np) )
      sw = 0.d0
      do i=1,np
        sw = sw + tw(i)
      enddo
      do i=1,np
        vrLatt(iFlt)%lon(i) = tl(i)
        vrLatt(iFlt)%lat(i) = tb(i)
        vrLatt(iFlt)%w(i) = tw(i)/sw
      enddo
      vrLatt(iFlt)%n = np
      deallocate ( tl, tb, tw )
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_PolySetup ( iFlt, n, lon, lat, xv, yv, step )

c     Put the current type-10 source in the site frame: its epicentre
c     lattice (built on first use) with the horizontal distance and north
c     angle of each point, and its strict edges from the site-frame
c     vertices (xv, yv) of S20_ConvertCoordinates2

      use vr_mod
      implicit none
      integer iFlt, n
      real lon(n), lat(n), xv(n), yv(n), step
      integer i, i2, np
      real*8 x, y

      if ( vrLatt(iFlt)%n .eq. 0 ) call S37_PolyLattice ( iFlt, n, lon, lat, step )
      np = vrLatt(iFlt)%n
      if ( allocated(vpX) ) then
        if ( size(vpX) .lt. np ) deallocate ( vpX, vpY, vpR, vpW, vpCg, vpSg )
      endif
      if ( .not. allocated(vpX) ) allocate ( vpX(np), vpY(np), vpR(np),
     1     vpW(np), vpCg(np), vpSg(np) )
      vrNP = np
      do i=1,np
        if ( vrGeo .eq. 1 ) then
          call S37_Fwd ( vrLatt(iFlt)%lon(i), vrLatt(iFlt)%lat(i), x, y )
          call S37_NorthLL ( vrLatt(iFlt)%lon(i), vrLatt(iFlt)%lat(i),
     1         vpCg(i), vpSg(i) )
        else
          x = vrLatt(iFlt)%lon(i) - vrSiteLon
          y = vrLatt(iFlt)%lat(i) - vrSiteLat
          vpCg(i) = 1.
          vpSg(i) = 0.
        endif
        vpX(i) = x
        vpY(i) = y
        vpR(i) = sqrt( x*x + y*y )
        vpW(i) = vrLatt(iFlt)%w(i)
      enddo

      vrNV = vrNEdge(iFlt)
      do i=1,vrNV
        vpvX(i) = xv(i)
        vpvY(i) = yv(i)
      enddo
      vpvX(vrNV+1) = xv(1)
      vpvY(vrNV+1) = yv(1)

      vrNSE = 0
      do i=1,vrNEdge(iFlt)
        if ( vrStrict(iFlt,i) .ne. 1 ) cycle
        i2 = i + 1
        if ( i2 .gt. n ) i2 = 1
        vrNSE = vrNSE + 1
        vsX1(vrNSE) = xv(i)
        vsY1(vrNSE) = yv(i)
        vsX2(vrNSE) = xv(i2)
        vsY2(vrNSE) = yv(i2)
      enddo
      return
      end

c ---------------------------------------------------------------------

      logical function S37_Inside ( x, y )

c     True if (x, y) is inside the current type-10 polygon in the site frame
c     (even-odd rule)

      use vr_mod
      implicit none
      real x, y
      integer i

      S37_Inside = .false.
      do i=1,vrNV
        if ( (vpvY(i) .gt. y) .neqv. (vpvY(i+1) .gt. y) ) then
          if ( x .lt. vpvX(i) + (y-vpvY(i))*(vpvX(i+1)-vpvX(i))/(vpvY(i+1)-vpvY(i)) )
     1      S37_Inside = .not. S37_Inside
        endif
      enddo
      return
      end

c ---------------------------------------------------------------------

      logical function S37_Crosses ( ax, ay, bx, by )

c     True if the segment A-B crosses a strict edge of the current type-10
c     source (touching an edge at an end of A-B, or running along it, is
c     not crossing)

      use vr_mod
      implicit none
      real ax, ay, bx, by
      integer i
      real*8 rx, ry, qx, qy, den, t, u, wx, wy

      S37_Crosses = .false.
      rx = bx - ax
      ry = by - ay
      do i=1,vrNSE
        qx = vsX2(i) - vsX1(i)
        qy = vsY2(i) - vsY1(i)
        den = rx*qy - ry*qx
        if ( abs(den) .lt. 1.d-12*sqrt((rx*rx+ry*ry)*(qx*qx+qy*qy)) ) cycle
        wx = vsX1(i) - ax
        wy = vsY1(i) - ay
        t = (wx*qy - wy*qx)/den
        u = (wx*ry - wy*rx)/den
        if ( t .gt. 1.d-6 .and. t .lt. 1.d0-1.d-6 .and.
     1       u .ge. -1.d-9 .and. u .le. 1.d0+1.d-9 ) then
          S37_Crosses = .true.
          return
        endif
      enddo
      return
      end

c ---------------------------------------------------------------------

      logical function S37_Fits ( cx, cy, sinS, cosS, L2, wh )

c     True if the surface projection of the rupture centred at (cx, cy),
c     half-length L2 along strike and half-width wh across it, crosses no
c     strict edge (a vertical rupture is its trace) and its centre is inside
c     the polygon

      implicit none
      real cx, cy, sinS, cosS, L2, wh
      real ux, uy, hx, hy, p1x, p1y, p2x, p2y, p3x, p3y, p4x, p4y
      logical S37_Crosses, S37_Inside

      S37_Fits = .false.
      if ( .not. S37_Inside ( cx, cy ) ) return
      ux = L2*sinS
      uy = L2*cosS
      if ( wh .lt. 1.e-3 ) then
        S37_Fits = .not. S37_Crosses ( cx-ux, cy-uy, cx+ux, cy+uy )
        return
      endif
      hx = wh*cosS
      hy = -wh*sinS
      p1x = cx - ux - hx
      p1y = cy - uy - hy
      p2x = cx + ux - hx
      p2y = cy + uy - hy
      p3x = cx + ux + hx
      p3y = cy + uy + hy
      p4x = cx - ux + hx
      p4y = cy - uy + hy
      S37_Fits = .not. ( S37_Crosses ( p1x, p1y, p2x, p2y ) .or.
     1                   S37_Crosses ( p2x, p2y, p3x, p3y ) .or.
     2                   S37_Crosses ( p3x, p3y, p4x, p4y ) .or.
     3                   S37_Crosses ( p4x, p4y, p1x, p1y ) )
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_Chord ( cx, cy, sinS, cosS, wh, tm, tp )

c     Distances along strike from the rupture centre (cx, cy) to the nearest
c     strict edge behind (tm) and ahead (tp), the smallest over the rupture's
c     centre line and (if wh > 0) its two long sides; 1e9 if none (the
c     caller then bounds that side by the rupture length)

      use vr_mod
      implicit none
      real cx, cy, sinS, cosS, wh, tm, tp
      integer i, j, nl
      real*8 ox, oy, qx, qy, den, t, u, wx, wy, off

      tm = 1.e9
      tp = 1.e9
      nl = 1
      if ( wh .ge. 1.e-3 ) nl = 3
      do j=1,nl
        off = 0.d0
        if ( j .eq. 2 ) off = -wh
        if ( j .eq. 3 ) off = wh
        ox = cx + off*cosS
        oy = cy - off*sinS
        do i=1,vrNSE
          qx = vsX2(i) - vsX1(i)
          qy = vsY2(i) - vsY1(i)
          den = sinS*qy - cosS*qx
          if ( abs(den) .lt. 1.d-12*sqrt(qx*qx+qy*qy) ) cycle
          wx = vsX1(i) - ox
          wy = vsY1(i) - oy
          t = (wx*qy - wy*qx)/den
          u = (wx*cosS - wy*sinS)/den
          if ( u .lt. -1.d-9 .or. u .gt. 1.d0+1.d-9 ) cycle
          if ( t .ge. 0.d0 ) then
            tp = min( tp, real(t) )
          else
            tm = min( tm, real(-t) )
          endif
        enddo
      enddo
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_ChordB ( cx, cy, sinS, cosS, wh, rupLen, tm, tp )

c     S37_Chord with an open side (no strict edge that way, e.g. beyond a
c     leaky edge) bounded so that a rupture of length rupLen has its other
c     end at the strict edge; with both sides open, a centred rupture

      implicit none
      real cx, cy, sinS, cosS, wh, rupLen, tm, tp

      call S37_Chord ( cx, cy, sinS, cosS, wh, tm, tp )
      if ( tm .ge. 1.e8 .and. tp .ge. 1.e8 ) then
        tm = rupLen/2.
        tp = rupLen/2.
      elseif ( tp .ge. 1.e8 ) then
        tp = max( rupLen - tm, 0. )
      elseif ( tm .ge. 1.e8 ) then
        tm = max( rupLen - tp, 0. )
      endif
      return
      end

c ---------------------------------------------------------------------

      subroutine S37_PolyRupDensity ( iFlt, yStep, thick, top, dip, rupLen,
     1           rupWidth, VarYstepFlag, iDepthModel, depthParam, distmax,
     2           step )

c     Geometry pass for a type-10 source (as S37_VirtRupDensity), over every
c     epicentre of the lattice. The hypocentre depth steps and depth
c     probabilities are those of type 9 at the epicentre's distance.
c     Strict edges, for each strike separately:
c     - the ruptures whose surface projection crosses no strict edge are
c       kept, with their rates scaled by (all / kept), so the rate is
c       unchanged and spread uniformly over the positions that fit;
c     - if none fits, the ruptures on the longest chords along strike
c       (within one lattice step of the longest) are used, each cut to its
c       chord and centred on it (a chord open at one end, beyond a leaky
c       edge, is the rupture length from the strict edge);
c     - epicentres outside the polygon in the site frame (the lattice is
c       inside it in longitude and latitude, so these are within metres of
c       an edge) are not used.
c     Ruptures with both Rrup and Rjb beyond distmax are left out after the
c     rates are scaled.

      use vr_mod
      use gcr_mod, only: gcCls
      implicit none
      include 'pfrisk.h'

      integer iFlt, VarYstepFlag, iDepthModel
      real yStep, thick, top, dip, rupLen, rupWidth, depthParam(MAX_FLT,3),
     1     distmax, step

      integer iS, nS, ip, iy, ic, nC, nLy(5), mode
      real pLy(MAXFLT_AS,5), ysC(5), rC(5), thS(2*VR_MAXSTR),
     1     wS(2*VR_MAXSTR), sinD, cosD, zBot, pi, hdr, dzt, st, s0, c0,
     2     sinR, cosR, zc, cx, cy, cz, ztor, L2, wh, tm, tp, chMax, Lr,
     3     cxx, cyy, rrup, rjb, ys
      real*8 wTot, wFit, scale, w
      logical S37_Fits, S37_Inside, ok
      data rC / 5., 15., 40., 100., 200. /

      hdr = vrHdr(iFlt)
      dzt = vrDZt(iFlt)
      if ( vrMom .gt. 0 ) dzt = 0.
      pi = 3.1415926
      sinD = sin(abs(dip)*pi/180.)
      cosD = cos(abs(dip)*pi/180.)
      zBot = top + thick
      L2 = rupLen/2.
      wh = 0.5*rupWidth*cosD

c     Strikes (geographic), each also with the opposite dip direction if
c     bothDir = 1
      nS = 0
      do iS=1,vrNStr(iFlt)
        st = vrStr(iFlt,iS)*pi/180.
        nS = nS + 1
        thS(nS) = st
        wS(nS) = vrStrWt(iFlt,iS)
        if ( vrBoth(iFlt) .eq. 1 ) then
          wS(nS) = 0.5*wS(nS)
          nS = nS + 1
          thS(nS) = st + pi
          wS(nS) = wS(nS-1)
        endif
      enddo

c     Depth steps and probabilities by distance class (one class without
c     variable depth steps)
      nC = 1
      if ( VarYstepFlag .eq. 1 ) nC = 5
      do ic=1,nC
        call S37_DepthStep ( rC(ic), yStep, VarYstepFlag, thick, nLy(ic), ysC(ic) )
        call S13_CalcDepthProb ( iDepthModel, depthParam, iFlt, pLy(1,ic),
     1       3, nLy(ic), ysC(ic), top, thick, rupWidth, dip )
      enddo

      gcCls = 1
      call S37_AccClear ( dzt )

      do iS=1,nS
        s0 = sin(thS(iS))
        c0 = cos(thS(iS))

c       Rate scaling for strict edges
        mode = 0
        scale = 1.d0
        chMax = 0.
        if ( vrNSE .gt. 0 ) then
          wTot = 0.d0
          wFit = 0.d0
          do ip=1,vrNP
            sinR = s0*vpCg(ip) + c0*vpSg(ip)
            cosR = c0*vpCg(ip) - s0*vpSg(ip)
            call S37_DistClass ( vpR(ip), nC, ic )
            ys = ysC(ic)
            do iy=1,nLy(ic)
              if ( pLy(iy,ic) .eq. 0. ) cycle
              w = vpW(ip)*dble(pLy(iy,ic))
              wTot = wTot + w
              zc = top + (iy-0.5)*ys
              call S37_RectPlace ( vpX(ip), vpY(ip), zc, hdr, sinR, cosR,
     1             sinD, cosD, rupWidth, top, zBot, cx, cy, cz, ztor )
              if ( S37_Fits ( cx, cy, sinR, cosR, L2, wh ) ) wFit = wFit + w
            enddo
          enddo
          if ( wTot .eq. 0.d0 ) cycle
          if ( wFit .gt. 0.d0 ) then
            mode = 1
            scale = wTot/wFit
          else
c           nothing fits: the longest chords
            mode = 2
            do ip=1,vrNP
              sinR = s0*vpCg(ip) + c0*vpSg(ip)
              cosR = c0*vpCg(ip) - s0*vpSg(ip)
              call S37_DistClass ( vpR(ip), nC, ic )
              ys = ysC(ic)
              do iy=1,nLy(ic)
                if ( pLy(iy,ic) .eq. 0. ) cycle
                zc = top + (iy-0.5)*ys
                call S37_RectPlace ( vpX(ip), vpY(ip), zc, hdr, sinR, cosR,
     1               sinD, cosD, rupWidth, top, zBot, cx, cy, cz, ztor )
                if ( .not. S37_Inside ( cx, cy ) ) cycle
                call S37_ChordB ( cx, cy, sinR, cosR, wh, rupLen, tm, tp )
                chMax = max( chMax, tm+tp )
              enddo
            enddo
            wFit = 0.d0
            do ip=1,vrNP
              sinR = s0*vpCg(ip) + c0*vpSg(ip)
              cosR = c0*vpCg(ip) - s0*vpSg(ip)
              call S37_DistClass ( vpR(ip), nC, ic )
              ys = ysC(ic)
              do iy=1,nLy(ic)
                if ( pLy(iy,ic) .eq. 0. ) cycle
                zc = top + (iy-0.5)*ys
                call S37_RectPlace ( vpX(ip), vpY(ip), zc, hdr, sinR, cosR,
     1               sinD, cosD, rupWidth, top, zBot, cx, cy, cz, ztor )
                if ( .not. S37_Inside ( cx, cy ) ) cycle
                call S37_ChordB ( cx, cy, sinR, cosR, wh, rupLen, tm, tp )
                if ( tm+tp .ge. chMax - step )
     1            wFit = wFit + vpW(ip)*dble(pLy(iy,ic))
              enddo
            enddo
            scale = wTot/wFit
          endif
        endif

c       Distances
        do ip=1,vrNP
          if ( mode .ne. 2 .and. vpR(ip) - L2 - rupWidth .gt. distmax ) cycle
          sinR = s0*vpCg(ip) + c0*vpSg(ip)
          cosR = c0*vpCg(ip) - s0*vpSg(ip)
          call S37_DistClass ( vpR(ip), nC, ic )
          ys = ysC(ic)
          do iy=1,nLy(ic)
            if ( pLy(iy,ic) .eq. 0. ) cycle
            zc = top + (iy-0.5)*ys
            call S37_RectPlace ( vpX(ip), vpY(ip), zc, hdr, sinR, cosR,
     1           sinD, cosD, rupWidth, top, zBot, cx, cy, cz, ztor )
            Lr = rupLen
            cxx = cx
            cyy = cy
            if ( mode .eq. 1 ) then
              ok = S37_Fits ( cx, cy, sinR, cosR, L2, wh )
              if ( .not. ok ) cycle
            elseif ( mode .eq. 2 ) then
              if ( .not. S37_Inside ( cx, cy ) ) cycle
              call S37_ChordB ( cx, cy, sinR, cosR, wh, rupLen, tm, tp )
              if ( tm+tp .lt. chMax - step ) cycle
              Lr = min( rupLen, tm+tp )
              cxx = cx + 0.5*(tp-tm)*sinR
              cyy = cy + 0.5*(tp-tm)*cosR
            endif
            call S37_RectDistC ( cxx, cyy, cz, sinR, cosR, sinD, cosD, Lr,
     1           rupWidth, rrup, rjb )
            if ( rrup .gt. distmax .and. rjb .gt. distmax ) cycle
            w = vpW(ip)*dble(pLy(iy,ic))*wS(iS)*scale
            call S37_AccAdd ( rrup, rjb, ztor, zc, w, dzt )
          enddo
        enddo
      enddo

      call S37_AccOut ( dzt )

      return
      end

c ---------------------------------------------------------------------

      subroutine S37_DistClass ( r, nC, ic )

c     Depth-step class of horizontal distance r (S37_DepthStep thresholds)

      implicit none
      integer nC, ic
      real r

      ic = 1
      if ( nC .eq. 1 ) return
      if ( r .lt. 10. ) then
        ic = 1
      else if ( r .lt. 25. ) then
        ic = 2
      else if ( r .lt. 60. ) then
        ic = 3
      else if ( r .lt. 150. ) then
        ic = 4
      else
        ic = 5
      endif
      return
      end
