c ---------------------------------------------------------------------
c     NGA-East Gulf Coast Region (GCR) adjustment of the median (PEER
c     2018/08, Section 13.2 and Appendix H.2), for sites inside a region.
c
c     ln(median) is changed by, with R the horizontal path length inside the
c     region (km):
c        PEER model (0.67)  -0.00221 * max( 0, R - 100 )
c        DASG model (0.33)  gamma(f) * R
c     for each of two regions, Large (0.6) and Small (0.4). R is measured
c     from the site to the first point where the straight path to the source
c     leaves the region: R = min( distance, Rcross(azimuth) ), and 0 if the
c     site is outside the region. A site outside both regions has no
c     adjustment and its hazard is not changed in any way.
c
c     The adjustment depends on the path and the period only, not on the
c     GMM, so it is added after the (cached) median, and the four branches
c     are averaged inside each GMM: the GMM logic tree is not expanded.
c
c     Path of each source type:
c        1, 8, 2, 10   one path per source, from its closest point to the
c                  site (types 1 and 8: the top edge; types 2 and 10: the
c                  polygon, R = 0 if the site is inside it)
c        9         one path per grid cell, from its closest point. The four
c                  path terms below and their squares are averaged over the
c                  ruptures of each ln(Rrup) x ZTOR bin
c     Other source types, synchronous rupture and the PC method are refused.
c
c     Run file: two optional lines after the soil amplification flag,
c        GCR  mode  K  zonePath
c        folder with NGAE_GCR_Large.csv, NGAE_GCR_Small.csv and
c        DASG_GCR_Adjustment.csv
c     mode 1  one shift, the mean over branches (and over a bin's paths)
c          2  types 1, 2, 8, 10 as 3. Type 9 one shift as 1, with the
c             variance of the shift over the branches and over a bin's paths
c             added to that of the ground motion: one exceedance
c             probability, right to second order
c          3  the four branches, each with its own mean shift and variance
c             over a bin's paths, exceedance probabilities averaged. Branches
c             with the same shift are merged. The members of a cluster
c             (type 8) are combined on each branch, then averaged.
c     K (1 or more): type 9 splits each bin into K classes by size of
c     adjustment. Each class is a further set of GMM calls.
c     zonePath, type 9 only: 1 = R as above; 2 = every piece of the
c     path that is inside the region (also a region the site is outside of,
c     if the site is inside the other)
c     Without these lines there is no adjustment.
c ---------------------------------------------------------------------

      module gcr_mod

      implicit none

      integer GC_MAXV, GC_NAZ, GC_MAXK, GC_MAXX
      parameter (GC_MAXV=500, GC_NAZ=3600, GC_MAXK=20, GC_MAXX=30)

c     Input
c     gcMode     0 = no adjustment, else as above
c     gcK        number of path classes per bin
c     gcZ        path definition for type 9
c     gcNV, gcLon, gcLat   polygons (1 = Large, 2 = Small)
c     gcC        coefficients of the four path terms, by period
      integer gcMode, gcK, gcZ, gcNV(2)
      real*8 gcLon(GC_MAXV,2), gcLat(GC_MAXV,2)
      real gcC(4,100)
      data gcMode / 0 /, gcK / 1 /, gcZ / 1 /

c     Branches: 1 PEER Large, 2 PEER Small, 3 DASG Large, 4 DASG Small.
c     Path terms: 1, 2 max(0,R-100) and 3, 4 R, for Large and Small
      real gcWt(4)
      data gcWt / 0.402, 0.268, 0.198, 0.132 /

c     Current site
c     gcOn       true if there is an adjustment at this site
c     gcIn       true if the site is inside the region
c     gcRc       distance to the first crossing, by azimuth in the site frame
c                (0 if the site is outside)
c     gcNX, gcX  number of crossings and their distances, nearest first
      logical gcOn, gcIn(2)
      real gcRc(0:GC_NAZ-1,2), gcX(GC_MAXX,0:GC_NAZ-1,2)
      integer gcNX(0:GC_NAZ-1,2)
      data gcOn / .false. /

c     Mean path terms and mean squares of the current source (types 1, 2, 8, 10)
c     and of the rupture being added to a bin; its class
      real gcS1(4), gcS2(4), gcP1(4), gcP2(4)
      integer gcCls
      data gcCls / 1 /

c     Type 9: means by distance bin and azimuth sector, and class.
      real, allocatable :: gcD1(:,:,:), gcD2(:,:,:)
      integer, allocatable :: gcDk(:,:)

c     Shift of the current rupture and period (S38_Shift)
c     gcIb       term that holds branch i
c     and its exceedance probabilities by test level (S38_Pex)
      integer gcNB, gcIb(4)
      real gcMu, gcDl(4), gcVr(4), gcWb(4)
      integer GC_MAXI
      parameter (GC_MAXI=50)
      real gcDe(GC_MAXI)
      real*8 gcPb(4,GC_MAXI), gcPx(GC_MAXI)

      end module gcr_mod

c ---------------------------------------------------------------------

      subroutine S38_RdInput ( line, nProb, specT, PCflag )

c     Reads the GCR lines of the run file (unit 13; line holds the first)
c     and the polygons and coefficients they point to

      use gcr_mod
      implicit none
      include 'pfrisk.h'
      character*(*) line
      integer nProb, PCflag(MAX_PROB), i, ios
      real specT(MAX_PROB), g
      character*512 folder

      read (line(4:),*,iostat=ios) gcMode, gcK, gcZ
      if ( ios .ne. 0 .or. gcMode .lt. 1 .or. gcMode .gt. 3 .or.
     1     gcK .lt. 1 .or. gcK .gt. GC_MAXK .or. gcZ .lt. 1 .or. gcZ .gt. 2 ) then
        write (*,'( 2x,''input file error: GCR line: mode (1 to 3), K (1 to '',i3,''), zone path (1 or 2)'')') GC_MAXK
        stop 99
      endif
      read (13,'(a)',iostat=ios) folder
      if ( ios .ne. 0 ) then
        write (*,'( 2x,''input file error: GCR folder'')')
        stop 99
      endif
      call S38_RdPoly ( trim(folder)//'/NGAE_GCR_Large.csv', 1 )
      call S38_RdPoly ( trim(folder)//'/NGAE_GCR_Small.csv', 2 )

      write (18,'( 2x,''Gulf Coast (GCR) adjustment: mode '',i2,'', path classes '',i3,
     1      '', zone path '',i2)') gcMode, gcK, gcZ
      call S21_CheckDim ( nProb, 100, 'GCR periods' )
      call S21_CheckDim ( MAX_INTEN, GC_MAXI, 'GC_MAXI   ' )
      do i=1,nProb
        if ( PCflag(i) .ne. 0 ) then
          write (*,'( 2x,''Run file error: the PC method is not available with the GCR adjustment'')')
          stop 99
        endif
        call S38_Gamma ( trim(folder)//'/DASG_GCR_Adjustment.csv', specT(i), g )
        gcC(1,i) = -0.00221
        gcC(2,i) = -0.00221
        gcC(3,i) = g
        gcC(4,i) = g
        write (18,'( 4x,''period '',f9.4,''  DASG gamma '',e12.4)') specT(i), g
      enddo
      write (18,*)
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_NextLine ( iu, line, eof )

c     Next non-blank line of a file open for stream access; lines may end
c     in CR, LF or both

      implicit none
      integer iu, n, ios
      character*(*) line
      character ch
      logical eof

      eof = .false.
 10   line = ' '
      n = 0
 20   read (iu,iostat=ios) ch
      if ( ios .ne. 0 ) then
        eof = ( line .eq. ' ' )
        return
      endif
      if ( ch .eq. char(13) .or. ch .eq. char(10) ) then
        if ( line .eq. ' ' ) goto 10
        return
      endif
      n = n + 1
      if ( n .le. len(line) ) line(n:n) = ch
      goto 20
      end

c ---------------------------------------------------------------------

      subroutine S38_RdPoly ( file, ir )

      use gcr_mod
      implicit none
      character*(*) file
      integer ir, n, ios
      character*200 line
      logical eof
      real*8 x, y

      open (78,file=file,status='old',access='stream',form='unformatted',
     1      action='read',iostat=ios)
      if ( ios .ne. 0 ) then
        write (*,'( 2x,''GCR file does not exist: '',a)') file
        stop 99
      endif
c     header
      call S38_NextLine ( 78, line, eof )
      n = 0
 10   call S38_NextLine ( 78, line, eof )
      if ( .not. eof ) then
        read (line,*,iostat=ios) x, y
        if ( ios .ne. 0 ) then
          write (*,'( 2x,''GCR file error: '',a)') file
          stop 99
        endif
        n = n + 1
        call S21_CheckDim ( n, GC_MAXV-1, 'GC_MAXV   ' )
        gcLon(n,ir) = x
        gcLat(n,ir) = y
        goto 10
      endif
      close (78)
c     closed polygon
      if ( gcLon(n,ir) .ne. gcLon(1,ir) .or. gcLat(n,ir) .ne. gcLat(1,ir) ) then
        n = n + 1
        gcLon(n,ir) = gcLon(1,ir)
        gcLat(n,ir) = gcLat(1,ir)
      endif
      gcNV(ir) = n
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_Gamma ( file, per, g )

c     DASG gamma for period per (s; 0 = PGA), linear in ln(frequency). The
c     end values are used outside the table's frequencies.

      implicit none
      character*(*) file
      real per, g
      integer ios, k
      character*200 line
      logical eof, done
      real f, v, f0, v0, fr

      open (78,file=file,status='old',access='stream',form='unformatted',
     1      action='read',iostat=ios)
      if ( ios .ne. 0 ) then
        write (*,'( 2x,''GCR file does not exist: '',a)') file
        stop 99
      endif
      call S38_NextLine ( 78, line, eof )
      f0 = 0.
      v0 = 0.
      g = 0.
      done = .false.
      fr = 0.
      if ( per .gt. 0. ) fr = 1./per
 10   call S38_NextLine ( 78, line, eof )
      if ( .not. eof .and. .not. done ) then
        k = index( line, ',' )
        read (line(k+1:),*) v
        if ( line(1:3) .eq. 'PGA' ) then
          if ( per .le. 0. ) then
            g = v
            done = .true.
          endif
        elseif ( line(1:1) .ne. 'P' .and. per .gt. 0. ) then
          read (line(1:k-1),*) f
          if ( fr .le. f ) then
            g = v
            if ( f0 .gt. 0. ) g = v0 + (v-v0)*log(fr/f0)/log(f/f0)
            done = .true.
          else
            g = v
            f0 = f
            v0 = v
          endif
        endif
        goto 10
      endif
      close (78)
      if ( g .eq. 0. ) then
        write (*,'( 2x,''GCR file error: no gamma for period '',f9.4)') per
        stop 99
      endif
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_SetSite ( siteX, siteY, iCoor, nFlt, sourceType, synchron,
     1           vrFlag )

c     Is the site inside a region, and at what distance does each azimuth
c     (site frame, S37_Fwd) first cross the boundary. Straight lines through
c     the site are great circles in this frame. The edges are straight in
c     longitude and latitude and are cut into pieces of at most 5 km.
c     S37_SetSite must have been called for this site.

      use gcr_mod
      implicit none
      include 'pfrisk.h'
      real siteX, siteY
      integer iCoor, nFlt, sourceType(MAX_FLT), synchron(MAX_FLT),
     1        vrFlag(MAX_FLT)
      integer ir, i, j, k, n, m
      real*8 x, y, x1, y1, x2, y2, lo, la, th, s, c, qx, qy, den, t, u, d2r
      logical odd
      character*3 txt(2)

      gcOn = .false.
      gcCls = 1
      if ( gcMode .eq. 0 ) return
      if ( iCoor .ne. 1 ) then
        write (*,'( 2x,''The GCR adjustment needs longitude and latitude (iCoor = 1)'')')
        stop 99
      endif

      x = siteX
      y = siteY
      do ir=1,2
        gcIn(ir) = .false.
        do i=1,gcNV(ir)-1
          if ( (gcLat(i,ir) .gt. y) .neqv. (gcLat(i+1,ir) .gt. y) ) then
            if ( x .lt. gcLon(i,ir) + (y-gcLat(i,ir))*(gcLon(i+1,ir)-gcLon(i,ir))
     1               /(gcLat(i+1,ir)-gcLat(i,ir)) ) gcIn(ir) = .not. gcIn(ir)
          endif
        enddo
      enddo
      gcOn = gcIn(1) .or. gcIn(2)
      txt = 'out'
      if ( gcIn(1) ) txt(1) = 'in '
      if ( gcIn(2) ) txt(2) = 'in '
      write (18,'( 2x,''GCR adjustment, site '',2f10.4,'': Large '',a3,'', Small '',a3)')
     1      siteX, siteY, txt(1), txt(2)
      if ( .not. gcOn ) return

      do i=1,nFlt
        if ( sourceType(i) .ne. 1 .and. sourceType(i) .ne. 2 .and.
     1       sourceType(i) .ne. 8 .and. vrFlag(i) .eq. 0 .or.
     2       synchron(i) .ne. 0 ) then
          write (*,'( 2x,''The GCR adjustment is for source types 1, 2, 8, 9 and 10, without synchronous rupture'')')
          write (*,'( 2x,''Source '',i5)') i
          stop 99
        endif
      enddo

      d2r = 3.14159265358979d0/180.d0
      do ir=1,2
        gcNX(:,ir) = 0
        do i=1,gcNV(ir)-1
          call S37_Fwd ( gcLon(i,ir), gcLat(i,ir), x1, y1 )
          call S37_Fwd ( gcLon(i+1,ir), gcLat(i+1,ir), x2, y2 )
          n = int( sqrt((x2-x1)**2+(y2-y1)**2)/5.d0 ) + 1
          do j=1,n
            lo = gcLon(i,ir) + (gcLon(i+1,ir)-gcLon(i,ir))*j/n
            la = gcLat(i,ir) + (gcLat(i+1,ir)-gcLat(i,ir))*j/n
            call S37_Fwd ( lo, la, x2, y2 )
            qx = x2 - x1
            qy = y2 - y1
            do m=0,GC_NAZ-1
              th = (m+0.5d0)*360.d0/GC_NAZ*d2r
              s = sin(th)
              c = cos(th)
              if ( s*x1+c*y1 .le. 0.d0 .and. s*x2+c*y2 .le. 0.d0 ) cycle
              den = s*qy - c*qx
              if ( den .eq. 0.d0 ) cycle
              t = (x1*qy - y1*qx)/den
              u = (x1*c - y1*s)/den
              if ( t .gt. 0.d0 .and. u .ge. 0.d0 .and. u .lt. 1.d0 ) then
c               insert in order
                call S21_CheckDim ( gcNX(m,ir)+1, GC_MAXX, 'GC_MAXX   ' )
                gcNX(m,ir) = gcNX(m,ir) + 1
                k = gcNX(m,ir)
                do while ( k .gt. 1 )
                  if ( gcX(k-1,m,ir) .le. t ) exit
                  gcX(k,m,ir) = gcX(k-1,m,ir)
                  k = k - 1
                enddo
                gcX(k,m,ir) = t
              endif
            enddo
            x1 = x2
            y1 = y2
          enddo
        enddo
c       A path ends outside, so the number of crossings is odd if the site
c       is inside; where a vertex upsets that, use the azimuth before
        do m=0,GC_NAZ-1
          odd = mod( gcNX(m,ir), 2 ) .eq. 1
          if ( odd .neqv. gcIn(ir) ) then
            k = modulo( m-1, GC_NAZ )
            gcNX(m,ir) = gcNX(k,ir)
            gcX(:,m,ir) = gcX(:,k,ir)
          endif
          gcRc(m,ir) = 0.
          if ( gcIn(ir) ) gcRc(m,ir) = gcX(1,m,ir)
        enddo
      enddo
      write (18,'( 4x,''Distance to the boundary by azimuth (site frame): az, Large, Small (km)'')')
      do k=0,35
        m = k*GC_NAZ/36
        write (18,'( 4x,i5,2f9.1)') k*10, gcRc(m,1), gcRc(m,2)
      enddo
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_Path ( dx, dy, iDef, f )

c     The four path terms of a path from the site to the point (dx, dy) km
c     east and north of it (site frame), with R to the first crossing
c     (iDef = 1) or of all pieces inside the region (iDef = 2)

      use gcr_mod
      implicit none
      real dx, dy, f(4), r, rr(2), az, x0
      integer m, iDef, ir, i
      logical in

      r = sqrt( dx*dx + dy*dy )
      az = 0.
      if ( r .gt. 0. ) az = atan2( dx, dy )*180./3.1415926
      m = modulo( floor( az*GC_NAZ/360. ), GC_NAZ )
      do ir=1,2
        if ( iDef .eq. 1 ) then
          rr(ir) = min( r, gcRc(m,ir) )
        else
          rr(ir) = 0.
          x0 = 0.
          in = gcIn(ir)
          do i=1,gcNX(m,ir)
            if ( gcX(i,m,ir) .ge. r ) exit
            if ( in ) rr(ir) = rr(ir) + gcX(i,m,ir) - x0
            x0 = gcX(i,m,ir)
            in = .not. in
          enddo
          if ( in ) rr(ir) = rr(ir) + r - x0
        endif
        f(ir) = max( 0., rr(ir)-100. )
        f(ir+2) = rr(ir)
      enddo
      return
      end

c ---------------------------------------------------------------------

      real function S38_Size ( f )

c     Size of the adjustment for path terms f (>= 0), to sort paths into
c     classes: minus the branch-weighted mean ln shift at the first period

      use gcr_mod
      implicit none
      real f(4)
      integer i

      S38_Size = 0.
      do i=1,4
        S38_Size = S38_Size - gcWt(i)*gcC(i,1)*f(i)
      enddo
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_SrcPath ( iFlt, sType, nfp, xf, yf, x0, y0 )

c     Path terms of a source of type 1, 8, 2 or 10 (stored as type 2): from the closest point of
c     its top edge (xf, yf) or polygon

      use gcr_mod
      implicit none
      integer iFlt, sType, nfp, i, k, n
      real xf(nfp), yf(nfp), x0, y0, ax, ay, ux, uy, t, d, dmin, cx, cy
      logical inside

      dmin = 1.e30
      cx = xf(1) - x0
      cy = yf(1) - y0
      n = nfp - 1
      if ( sType .eq. 2 ) n = nfp
      inside = .false.
      do i=1,n
        k = i + 1
        if ( k .gt. nfp ) k = 1
        ax = xf(i) - x0
        ay = yf(i) - y0
        ux = xf(k) - xf(i)
        uy = yf(k) - yf(i)
        t = 0.
        if ( ux .ne. 0. .or. uy .ne. 0. )
     1    t = max( 0., min( 1., -(ax*ux+ay*uy)/(ux*ux+uy*uy) ) )
        d = sqrt( (ax+t*ux)**2 + (ay+t*uy)**2 )
        if ( d .lt. dmin ) then
          dmin = d
          cx = ax + t*ux
          cy = ay + t*uy
        endif
        if ( (yf(i) .gt. y0) .neqv. (yf(k) .gt. y0) ) then
          if ( x0 .lt. xf(i) + (y0-yf(i))*ux/uy ) inside = .not. inside
        endif
      enddo
      if ( sType .eq. 2 .and. inside ) then
        cx = 0.
        cy = 0.
        dmin = 0.
      endif
      call S38_Path ( cx, cy, 1, gcS1 )
      do i=1,4
        gcS2(i) = gcS1(i)**2
      enddo
      write (18,'( 2x,''GCR path: source '',i4,'', closest point '',f7.1,'' km, inside Large '',f7.1,'', Small '',f7.1)')
     1      iFlt, dmin, gcS1(3), gcS1(4)
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_Shift ( iProb, f1, f2, zone )

c     Shift(s) for one rupture or bin at period iProb from the means f1 and
c     mean squares f2 of the path terms: the number of terms gcNB, their
c     weights gcWb, ln shifts gcDl relative to the mean shift gcMu, and
c     variances gcVr. zone is true for source type 9.

      use gcr_mod
      implicit none
      integer iProb, i, j
      logical zone
      real f1(4), f2(4), d(4), v(4), var, w

      gcMu = 0.
      do i=1,4
        d(i) = gcC(i,iProb)*f1(i)
        v(i) = gcC(i,iProb)**2 * max( 0., f2(i)-f1(i)**2 )
c       rounding in the averages
        if ( v(i) .lt. 1.e-7 ) v(i) = 0.
        gcMu = gcMu + gcWt(i)*d(i)
      enddo
      gcNB = 1
      gcWb(1) = 1.
      gcDl(1) = 0.
      gcVr(1) = 0.
      gcIb = 1
      if ( gcMode .eq. 1 ) return
      if ( gcMode .eq. 2 .and. zone ) then
        var = 0.
        do i=1,4
          var = var + gcWt(i)*( v(i) + (d(i)-gcMu)**2 )
        enddo
        gcVr(1) = var
        return
      endif

c     Branches; those that agree are merged
      gcNB = 0
      do i=1,4
        do j=1,gcNB
          if ( abs(d(i)-gcMu-gcDl(j)) .lt. 1.e-3 .and. abs(v(i)-gcVr(j)) .lt. 1.e-5 ) then
            w = gcWb(j) + gcWt(i)
            gcDl(j) = ( gcWb(j)*gcDl(j) + gcWt(i)*(d(i)-gcMu) )/w
            gcVr(j) = ( gcWb(j)*gcVr(j) + gcWt(i)*v(i) )/w
            gcWb(j) = w
            gcIb(i) = j
            goto 10
          endif
        enddo
        gcNB = gcNB + 1
        gcDl(gcNB) = d(i) - gcMu
        gcVr(gcNB) = v(i)
        gcWb(gcNB) = gcWt(i)
        gcIb(i) = gcNB
 10     continue
      enddo
      return
      end

c ---------------------------------------------------------------------

      subroutine S38_Pex ( lgInten, lgTestInten, sigma, iProb, nInten,
     1           sigTrunc, iMix )

c     Probability of exceeding each test level, averaged over the shifts of
c     S38_Shift (lgInten includes the mean shift gcMu), with the 0.8/1.2
c     sigma mixture if iMix is not 0: gcPx, by branch term gcPb, and the
c     mean shift gcDe of the terms, relative to gcMu, weighted by their
c     exceedance probabilities (for epsilon).
c     As pxceed3, from a table of S27_NDTR3 (linear between steps of 0.002
c     standard deviations: within 1e-5 of the value, relative), because
c     there are up to 8 terms.

      use gcr_mod
      implicit none
      include 'pfrisk.h'
      integer NT
      real*8 HT
      parameter (NT=10000, HT=0.002d0)
      real lgInten, lgTestInten(MAX_PROB,MAX_INTEN), sigma, sigTrunc, sigSave
      integer iProb, nInten, iMix, i, j, k, m, nm
      real*8 tab(-NT/2:NT/2+1), g1, cn, w, wt, p, u, wTr, f(2), s, x
      logical first
      save tab, first, sigSave, g1, cn, wTr
      data first / .true. /, sigSave / -999. /

      if ( first ) then
        do i=-NT/2,NT/2+1
          call S27_NDTR3 ( real(i*HT), tab(i) )
        enddo
        first = .false.
      endif
      if ( sigTrunc .ne. sigSave ) then
        call S27_NDTR3 ( sigTrunc, g1 )
        cn = 1.d0/(1.d0 - 2.d0*g1)
        wTr = min( dble(sigTrunc), NT/2*HT )
        sigSave = sigTrunc
      endif

      nm = 1
      f(1) = 1.d0
      if ( iMix .ne. 0 ) then
        nm = 2
        f(1) = 0.8d0
        f(2) = 1.2d0
      endif

      gcPb(1:gcNB,1:nInten) = 0.d0
      do j=1,gcNB
        x = dble(lgInten) + gcDl(j)
        do m=1,nm
          s = 1.d0/sqrt( (f(m)*sigma)**2 + gcVr(j) )
          do i=1,nInten
            w = ( lgTestInten(iProb,i) - x )*s
            if ( w .gt. wTr ) then
              p = 0.d0
            elseif ( w .lt. -wTr ) then
              p = 1.d0
            else
              u = w/HT
              k = floor( u )
              u = u - k
              p = ( (1.d0-u)*tab(k) + u*tab(k+1) - g1 )*cn
            endif
            gcPb(j,i) = gcPb(j,i) + p
          enddo
        enddo
      enddo

      wt = 1.d0/nm
      do i=1,nInten
        p = 0.d0
        x = 0.d0
        do j=1,gcNB
          gcPb(j,i) = gcPb(j,i)*wt
          p = p + gcWb(j)*gcPb(j,i)
          x = x + gcWb(j)*gcPb(j,i)*gcDl(j)
        enddo
        gcPx(i) = p
        gcDe(i) = 0.
        if ( p .gt. 0.d0 ) gcDe(i) = x/p
      enddo
      return
      end
