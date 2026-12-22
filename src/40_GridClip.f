c     Zone boundary of a gridded source (types 3 and 9). A grid cell cut by the
c     boundary of its source zone has the rate of the part inside the zone, so
c     the rate is placed on that part only and not on the whole cell.
c
c     The polygon is an optional block at the end of the grid file, after the
c     cells:
c         CLIP  nVert
c         long  lat          (nVert lines; the last vertex may repeat the first)
c     Without it every cell is used whole, as before.

      module clip_mod
      implicit none
      type clPoly
        real*8, allocatable :: x(:), y(:)
      end type
c     clN    number of vertices of each source's polygon (0 = no polygon)
      type (clPoly), allocatable :: clP(:)
      integer, allocatable :: clN(:)
      end module clip_mod

c ------------------------------------------------------------------

      subroutine S40_RdClip ( iFlt, iu )

c     Read the optional polygon from the grid file, open on unit iu and read
c     up to the last cell

      use clip_mod
      implicit none
      include 'pfrisk.h'
      integer iFlt, iu, n, i, ios
      character*80 line
      character*4 key

      if ( .not. allocated(clN) ) then
        allocate ( clN(MAX_FLT), clP(MAX_FLT) )
        clN = 0
      endif
      clN(iFlt) = 0
      if ( allocated(clP(iFlt)%x) ) deallocate ( clP(iFlt)%x, clP(iFlt)%y )

      do
        read (iu,'( a80)',iostat=ios) line
        if ( ios .ne. 0 ) return
        if ( line .ne. ' ' ) exit
      enddo
      line = adjustl(line)
      if ( line(1:4) .ne. 'CLIP' ) return
      read (line,*,err=3001,end=3001) key, n
      if ( n .lt. 3 ) goto 3001
      allocate ( clP(iFlt)%x(n+1), clP(iFlt)%y(n+1) )
      do i=1,n
        read (iu,*,err=3001,end=3001) clP(iFlt)%x(i), clP(iFlt)%y(i)
      enddo
      clP(iFlt)%x(n+1) = clP(iFlt)%x(1)
      clP(iFlt)%y(n+1) = clP(iFlt)%y(1)
      clN(iFlt) = n
      write (*,'( 2x,''cells clipped to the zone boundary, vertices:'',i6)') n
      return

 3001 write (*,'( 2x,''gridded seismicity file error: CLIP, number of vertices, long, lat'')')
      stop 99
      end

c ------------------------------------------------------------------

      subroutine S40_CellMask ( iFlt, lon, lat, dlon, dlat, nx, ny, mask, nIn )

c     Which of the nx by ny sub-cells of a grid cell (SW corner lon, lat; size
c     dlon, dlat) have their centres inside the source's polygon. nIn is their
c     number. If the part inside is too small to hold a centre, the sub-cell
c     closest to the boundary is used. A cell away from the boundary and outside
c     it is an error (the wrong polygon).

      use clip_mod
      implicit none
      integer iFlt, nx, ny, nIn, i, ix, iy, n, kx, ky, nX2
      real lon, lat, dlon, dlat
      logical mask(nx,ny), cut
      real*8 px, py, x1, x2, y1, y2, cl, t, d, dmin, dx, dy

      mask = .true.
      nIn = nx*ny
      if ( .not. allocated(clN) ) return
      n = clN(iFlt)
      if ( n .eq. 0 ) return

c     Only the cells that an edge may cross
      cut = .false.
      do i=1,n
        if ( max(clP(iFlt)%x(i),clP(iFlt)%x(i+1)) .ge. lon .and.
     1       min(clP(iFlt)%x(i),clP(iFlt)%x(i+1)) .le. lon+dlon .and.
     2       max(clP(iFlt)%y(i),clP(iFlt)%y(i+1)) .ge. lat .and.
     3       min(clP(iFlt)%y(i),clP(iFlt)%y(i+1)) .le. lat+dlat ) then
          cut = .true.
          exit
        endif
      enddo
      if ( .not. cut ) then
c       The cell is wholly inside, or the polygon is not this grid's
        nX2 = 0
        do i=1,n
          x1 = clP(iFlt)%x(i)
          x2 = clP(iFlt)%x(i+1)
          if ( (x1 .gt. lon) .eqv. (x2 .gt. lon) ) cycle
          y1 = clP(iFlt)%y(i)
          y2 = clP(iFlt)%y(i+1)
          if ( lat .lt. y1 + (y2-y1)*(lon-x1)/(x2-x1) ) nX2 = nX2 + 1
        enddo
        if ( mod(nX2,2) .eq. 1 ) return
        write (*,'( 2x,''gridded seismicity file error: cell outside the CLIP polygon'')')
        write (*,'( 2x,''source, long, lat of the cell corner:'',i5,2f10.4)') iFlt, lon, lat
        stop 99
      endif

c     Sub-cells with an odd number of edges to their north
      mask = .false.
      do ix=1,nx
        px = lon + dlon*(ix-0.5d0)/nx
        do i=1,n
          x1 = clP(iFlt)%x(i)
          x2 = clP(iFlt)%x(i+1)
          if ( (x1 .gt. px) .eqv. (x2 .gt. px) ) cycle
          y1 = clP(iFlt)%y(i)
          y2 = clP(iFlt)%y(i+1)
          t = y1 + (y2-y1)*(px-x1)/(x2-x1)
          do iy=1,ny
            py = lat + dlat*(iy-0.5d0)/ny
            if ( py .lt. t ) mask(ix,iy) = .not. mask(ix,iy)
          enddo
        enddo
      enddo
      nIn = count( mask )
      if ( nIn .gt. 0 ) return

      cl = cos( lat*3.14159265d0/180.d0 )
      dmin = 1.d30
      kx = 1
      ky = 1
      do i=1,n
        x1 = clP(iFlt)%x(i)
        y1 = clP(iFlt)%y(i)
        dx = ( clP(iFlt)%x(i+1) - x1 )*cl
        dy = clP(iFlt)%y(i+1) - y1
        do ix=1,nx
          px = ( lon + dlon*(ix-0.5d0)/nx - x1 )*cl
          do iy=1,ny
            py = lat + dlat*(iy-0.5d0)/ny - y1
            t = 0.d0
            if ( dx*dx+dy*dy .gt. 0.d0 ) t = max( 0.d0, min( 1.d0, (px*dx+py*dy)/(dx*dx+dy*dy) ) )
            d = (px-t*dx)**2 + (py-t*dy)**2
            if ( d .lt. dmin ) then
              dmin = d
              kx = ix
              ky = iy
            endif
          enddo
        enddo
      enddo
      mask(kx,ky) = .true.
      nIn = 1
      return
      end
