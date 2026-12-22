C
C******************************NOD_CELL*********************************
C
C   transfer nodal values to dem cell values taking into account
C   coarsening of triangulation (dostep>1)
C
C***********************************************************************
C
      subroutine nod_cell(ncell,nrow,ncol,dostep,ncell_coarse,
     1                   nnod,cell,dem_map,indcelwl,cellcoarse,nodvalue,
     2                   cellvalue,arenod,delta_x,delta_y)

      implicit none
      include 'CATHY.H'
      include 'IOUNITS.H'

      integer nrow,ncol
      integer icell,k,l,ncell,nnod,i,j,icell_coarse,m,n
      integer dostep,ncell_coarse,nonnull
      integer cell(5,*),indcelwl(rowmax,*)
      real*8 delta_x,delta_y
      real*8 cellvalue(maxcel),nodvalue(*),arenod(*)
      real*8 cellcoarse(maxcel)
      REAL*8 dem_map(rowmax,colmax) 
 
C     (NODCELL) no in-place division: nodvalue is left in m3/s
      
c
c dai nodi alle celle grandi
c
      do icell_coarse=1,ncell_coarse
         cellcoarse(icell_coarse)=0.0d0
         do k=1,4
            cellcoarse(icell_coarse)=cellcoarse(icell_coarse)+
     1                        nodvalue(cell(k,icell_coarse))/
     2                        arenod(cell(k,icell_coarse))
         end do
         cellcoarse(icell_coarse)=cellcoarse(icell_coarse)*0.25d0
      end do

ccccd      write(99,*) 'i   cellcoarse(i)'
ccccd      do icell_coarse=1,ncell_coarse
ccccd         write(99,*) icell_coarse,cellcoarse(icell_coarse)
cccccd      end do
      
c
c dalle celle grandi alle piccole
c      
      icell_coarse = 0
      do i=1,nrow,dostep
         do j=1,ncol,dostep
          nonnull=0
          do m=1,dostep
           do n=1,dostep 
            if(dem_map(i+m-1,j+n-1).ne.0 .and. i+dostep-1.le.nrow
     &                         .and. j+dostep-1.le.ncol) then
               nonnull=nonnull+1
            end if
           end do
          end do
ccccd          write(99,*) 'i=',i,'j=',j,'nonnull=',nonnull
            if (nonnull.gt.0) then   
               icell_coarse = icell_coarse + 1
               do k=1,dostep
                 do l=1,dostep 
                  if (dem_map(i+k-1,j+l-1).ne.0) then
                   icell = indcelwl(i+k-1,j+l-1)
cccccd                   write(99,*) 'cella non nulla=',icell
                   cellvalue(icell) = cellcoarse(icell_coarse)*
     1                                delta_x*delta_y*dostep*dostep/
     2                                nonnull
ccccc                   write(99,*)'i=',icell,'cellvalue=',cellvalue(icell)
                  end if
                 end do
               end do
            end if
         end do
      end do
 
      return

      end

C**************************** NOD_CELL_VOL ******************************
C  (NODVOL) as NOD_CELL for DOSTEP=1, but a NEGATIVE nodal exchange
C  (removal of ponded water) is split among the adjacent cells in
C  proportion to the water volume they hold at the start of the step
C  (VOLCEL, subsurface cell index). Positive exchange: unchanged weights.
C  Exactly conservative for negative values; falls back to the original
C  weights when no adjacent cell holds water.
C***********************************************************************
      subroutine nod_cell_vol(nrow,ncol,dostep,ncell_coarse,
     1                   nnod,cell,dem_map,indcelwl,nodvalue,
     2                   cellvalue,arenod,delta_x,delta_y,volcel)
      implicit none
      include 'CATHY.H'
      include 'IOUNITS.H'
      integer nrow,ncol,dostep,ncell_coarse,nnod
      integer i,j,k,n,ic,icell
      integer cell(5,*),indcelwl(rowmax,*)
      integer icof(maxcel)
      real*8 delta_x,delta_y,q,v
      real*8 cellvalue(maxcel),nodvalue(*),arenod(*),volcel(*)
      real*8 sv(nodmax)
      real*8 dem_map(rowmax,colmax)
      if (dostep.ne.1) then
         write(6,*) 'NOD_CELL_VOL requires DOSTEP=1'
         stop
      end if
c     coarse cell -> subsurface cell index (same loop order as NOD_CELL)
      ic=0
      do i=1,nrow
         do j=1,ncol
            if (dem_map(i,j).ne.0) then
               ic=ic+1
               icof(ic)=indcelwl(i,j)
            end if
         end do
      end do
      if (ic.ne.ncell_coarse) then
         write(6,*) 'NOD_CELL_VOL: cell count mismatch',ic,ncell_coarse
         stop
      end if
      do n=1,nnod
         sv(n)=0.0d0
      end do
      do ic=1,ncell_coarse
         cellvalue(icof(ic))=0.0d0
         v=max(0.0d0,volcel(icof(ic)))
         do k=1,4
            sv(cell(k,ic))=sv(cell(k,ic))+v
         end do
      end do
      do ic=1,ncell_coarse
         icell=icof(ic)
         v=max(0.0d0,volcel(icell))
         do k=1,4
            n=cell(k,ic)
            q=nodvalue(n)
            if (q.lt.0.0d0 .and. sv(n).gt.0.0d0) then
               cellvalue(icell)=cellvalue(icell)+q*v/sv(n)
            else
               cellvalue(icell)=cellvalue(icell)+
     1              0.25d0*q/arenod(n)*delta_x*delta_y
            end if
         end do
      end do
      return
      end
