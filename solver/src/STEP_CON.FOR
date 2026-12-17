c=====================================================
c     function i_con(l,n,j)
c     function f_conc(l,n,j)
c     function f_concnod(l,m,j)
c     function con_nod(m_0)
c     subroutine step_cons
c     subroutine writeconc(name)
c     subroutine readconc(name)
c     subroutine writecon_out(name)
c     subroutine readcon_out(name)
c=====================================================
c       include  'fgraph.fi'
c       include 'flib.fi'
c=====================================================
      function i_con(l,n,j)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      i_con=lcon*idotseg(n)+(l-1)*(linkjmax(n)+1)+(j+1)
      return
      end
c=====================================================
      function f_conc(l,n,j)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      f_conc=l*n*j*0.
      return
      end
c=====================================================
      function f_concnod(l,m,j)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      f_concnod=l*m*j*0.
      return
      end
c=====================================================
      function con_nod(m_0,l)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      if((t.ge.argc1(m_0,l)).and.(t.le.argc2(m_0,l))) then
         con_nod=c_top(m_0,l)
         else
         con_nod=c_bot(m_0,l)
      endif
      return
      end
c=====================================================
      function con_mu(n,j)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      con_mu=a_muln+j*0
      return
      end
c=====================================================
      subroutine step_cons
c     flow+diffusion
c     parametrs to define
c     a_lambln a_muln sgc
c     functions to define
c     f_conc(l,n,j) con_nod(m_0)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
c      include 'flib.fd'
c      include 'fgraph.fd'
      include'common1.f'
c-------------------------------------------------
      integer*4  z_y12,snr_y12,rnr_y12,ha_y12
      real*8  a_y12,pivot_y12,aflag_y12,delta_y
       dimension  a_y12(60000),snr_y12(60000),rnr_y12(60000),
     #        pivot_y12(20000),ha_y12(20000,11),aflag_y12(8),
     #        iflag_y12(10),delta_y(20000),y_k(20000)
c-------------------------------------------------
c---initial----------------------
      i_eq=0
      i_av=0
c-------------------------initial
        delta_t=f_delta_t(t)
c---internale points--------------
      do n=1,nlinks                !! link cycle
        delta_x=f_delta_x(n)
        delta_x2=delta_x*delta_x
        gamma=delta_t/delta_x
        do l=1,lcon                !! concentration cycle
c          a_lambln=0.              !! dispertion coeff
c          a_muln=0.                !! diffusive coeff
          do j=1,linkjmax(n)-1     !! points cycle
            i_eq=i_eq+1

            i_av=i_av+1
            a_y12(i_av)=-gamma*y(iu(n,j))*sgc/2.-a_lambln/delta_x2-
     *      con_mu(n,j)*gamma/(2.*delta_x)
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_con(l,n,j-1)

            i_av=i_av+1
            a_y12(i_av)=1.+2.*a_lambln/delta_x2+
     *      con_mu(n,j)*gamma/delta_x
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_con(l,n,j)

            i_av=i_av+1
            a_y12(i_av)=gamma*y(iu(n,j))*sgc/2.-a_lambln/delta_x2-
     *      con_mu(n,j)*gamma/(2.*delta_x)
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_con(l,n,j+1)

            i_p1=i_con(l,n,j+1)
            i_m1=i_con(l,n,j-1)
            i_0=i_con(l,n,j)

            fcl=c(i_0)-gamma*y(iu(n,j))*(1.-sgc)*(c(i_p1)-c(i_m1))/2.+
     *      (c(i_p1)-2.*c(i_0)+c(i_m1))*
     *      (gamma*con_mu(n,j)/(2.*delta_x)-a_lambln/delta_x2)+
     *      f_conc(l,n,j)
            delta_y(i_eq)=fcl

          enddo!!(j)
        enddo!!(l)
      enddo!!(n)
c      write(*,*) i_eq
c      read(*,*)
c------------------internal points
c---boundary points----------------
      do m=0,mnodes                !! node cycle
        if(nodetype(m).ne.0) then  !! if nodeytpe.ne.0
c       internal node----------------
        do l=1,lcon                !! concentration cycle

            i_eq=i_eq+1
            do j=1,nodedeg(m)            !! link flow sycle
              l_0=nodelinks(m,j)
              if(linkbeg(l_0).eq.m) then
                iz=-1
                j_end=0
                j_end0=1
                else
                iz=1
                j_end=linkjmax(l_0)
                j_end0=j_end-1
              endif

              s12=(s(y(ip(l_0,j_end)),l_0)+s(y(ip(l_0,j_end0)),l_0))/2.
              i_av=i_av+1
              a_y12(i_av)=iz*s(y(ip(l_0,j_end)),l_0)*y(iu(l_0,j_end))
     *        -s12*con_mu(l_0,j_end)/f_delta_x(l_0)
              rnr_y12(i_av)=i_eq
              snr_y12(i_av)=i_con(l,l_0,j_end)

              i_av=i_av+1
              a_y12(i_av)=s12*con_mu(l_0,j_end0)/f_delta_x(l_0)
              rnr_y12(i_av)=i_eq
              snr_y12(i_av)=i_con(l,l_0,j_end0)

              delta_y(i_eq)= f_concnod(l,m,j)
            enddo !!(j)                        flow link sycle end

            do j=1,nodedeg(m)-1                !! con eq sycle

              l_0=nodelinks(m,j)
              if(linkbeg(l_0).eq.m) then
                iz=-1
                j_end=0
                else
                iz=1
                j_end=linkjmax(l_0)
              endif
              l_1=nodelinks(m,j+1)
              if(linkbeg(l_1).eq.m) then
                iz=-1
                j_end1=0
                else
                iz=1
                j_end1=linkjmax(l_1)
              endif

              i_eq=i_eq+1

              i_av=i_av+1
              a_y12(i_av)=1.
              rnr_y12(i_av)=i_eq
              snr_y12(i_av)=i_con(l,l_0,j_end)

              i_av=i_av+1
              a_y12(i_av)=-1.
              rnr_y12(i_av)=i_eq
              snr_y12(i_av)=i_con(l,l_1,j_end1)

              delta_y(i_eq)= 0.
            enddo !!(j)                        !!con eq sycle end
            enddo !!(l)                        concentration cycle end
          endif                               !! if nodeytpe.ne.0 end
c         ----------------internal node
c         boundary node----------------
          if(nodetype(m).eq.0) then     !! if nodeytpe.eq.0
            do l=1,lcon                 !! concentration cycle
             if(node_cprizn(m,l).eq.1) then !! first boundary condition
c                         C(t)=f(t)
               i_eq=i_eq+1
               i_av=i_av+1
               l_0=nodelinks(m,1)
               if(linkend(l_0).eq.m) then
                  iz=1
                  j_end=linkjmax(l_0)
                  else
                  iz=-1
                  j_end=0
               endif
               a_y12(i_av)=1.
               rnr_y12(i_av)=i_eq
               snr_y12(i_av)=i_con(l,l_0,j_end)
               delta_y(i_eq)=con_nod(m,l)
             endif                       !! end first boundary condition
             if(node_cprizn(m,l).eq.2) then !! second boundary condition
c                  dc/dx=0
               i_eq=i_eq+1
               l_0=nodelinks(m,1)
               if(linkend(l_0).eq.m) then
                  iz=1
                  j_end=linkjmax(l_0)
                  else
                  iz=-1
                  j_end=0
               endif
               i_av=i_av+1
               a_y12(i_av)=1.
               rnr_y12(i_av)=i_eq
               snr_y12(i_av)=i_con(l,l_0,j_end)
               delta_y(i_eq)=0.

               i_av=i_av+1
               a_y12(i_av)=-1.
               rnr_y12(i_av)=i_eq
               snr_y12(i_av)=i_con(l,l_0,j_end-iz)
               delta_y(i_eq)=0.
             endif                      !! end second boundary condition

             if(node_cprizn(m,l).eq.3) then !! third boundary condition
c                   dc/dt+udc/dx=0
               i_eq=i_eq+1
               l_0=nodelinks(m,1)
               if(linkend(l_0).eq.m) then
                  iz=1
                  j_end=linkjmax(l_0)
                  else
                  iz=-1
                  j_end=0
               endif
               u_sr=(y(iu(l_0,j_end))+y(iu(l_0,j_end-iz)))/2.
               u_sr=u_sr*delta_t/delta_x
               if (iz*y(iu(l_0,j_end)).gt.0.) then
                 i_av=i_av+1
                 a_y12(i_av)=1.+iz*u_sr*sgc
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end)

                 i_av=i_av+1
                 a_y12(i_av)=-iz*u_sr*sgc
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end-iz)

                 delta_y(i_eq)=c(i_con(l,l_0,j_end))-(1.-sgc)*iz*
     *           u_sr*(c(i_con(l,l_0,j_end))-c(i_con(l,l_0,j_end-iz)))
               else
                 i_av=i_av+1
                 a_y12(i_av)=1.
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end)

                 delta_y(i_eq)=0.
               endif

             endif                      !! end third boundary condition
             if(node_cprizn(m,l).eq.4) then !! forth boundary condition
c                   Connected
               i_eq=i_eq+1
               l_0=nodelinks(m,1)
               if(linkend(l_0).eq.m) then
                  iz=1
                  j_end=linkjmax(l_0)
                  else
                  iz=-1
                  j_end=0
               endif
               u_sr=(y(iu(l_0,j_end))+y(iu(l_0,j_end-iz)))/2.
               u_sr=u_sr*delta_t/delta_x
               if (iz*y(iu(l_0,j_end)).gt.0.) then
                 i_av=i_av+1
                 a_y12(i_av)=1.+iz*u_sr*sgc
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end)

                 i_av=i_av+1
                 a_y12(i_av)=-iz*u_sr*sgc
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end-iz)

                 delta_y(i_eq)=c(i_con(l,l_0,j_end))-(1.-sgc)*iz*
     *           u_sr*(c(i_con(l,l_0,j_end))-c(i_con(l,l_0,j_end-iz)))
               else
                 i_av=i_av+1
                 a_y12(i_av)=abs(su(l_0,j_end))
c                 a_y12(i_av)=1.
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end)

                 i_av=i_av+1
                 m_rab=argc1(m,1)
                 l_0=nodelinks(m_rab,1)
                 if(linkend(l_0).eq.m_rab) then
                      j_end=linkjmax(l_0)
                      else
                      j_end=0
                 endif
                 a_y12(i_av)=-abs(su(l_0,j_end))
c                 a_y12(i_av)=-1.
                 rnr_y12(i_av)=i_eq
                 snr_y12(i_av)=i_con(l,l_0,j_end)

                 delta_y(i_eq)=0.
               endif

             endif                      !! end forth boundary condition

            enddo!!(l) concentration cycle end
          endif                         !! if nodeytpe.eq.0  end
c         ----------------boundary node
      enddo!!(m)
c-------------------boundary points
c--y12ma------------------------------------------
       if(i_eq.ne.maxj*lcon) then
!        write(*,*) ' i_eq not equal maxj*lcon '
!        write(*,*) ' i_eq=',i_eq, '   maxj*lcon=',maxj*lcon
!        read(*,*)
        stop
       endif

       n_y12=maxj*lcon
       z_y12=i_av
c----------------------------------n_y12, z_y12---
c--nn_y12-----------------------------------------
       nn_y12=3*z_y12
c----------------------------------------nn_y12---
c--nn1_y12----------------------------------------
       nn1_y12=nn_y12
c---------------------------------------nn1_y12---
c--iha_y12----------------------------------------
       iha_y12=n_y12
c---------------------------------------iha_y12---
c--iflag_y12--------------------------------------
       iflag_y12(1)=0
       iflag_y12(3)=1
       iflag_y12(4)=0
       iflag_y12(5)=1
c-------------------------------------iflag_y12---

       call  y12ma(n_y12,z_y12,a_y12,snr_y12,nn_y12,
     #     rnr_y12,nn1_y12,pivot_y12,ha_y12,iha_y12,
     #     aflag_y12,iflag_y12,delta_y,ifail_y12)
       if (ifail_y12.ne.0) then
!        write(*,*) '       error in y12ma'
!       write(*,*) ' ifail_y12=',ifail_y12
!        write(*,*) '            stop program'
!        read(*,*)
        stop
       endif
c-----------------------------------------y12ma---
       do  j=1,n_y12
        c(j)=delta_y(j)
       enddo
      return
      end
c=====================================================
      subroutine writeconc(name)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12   name
      open(unit=1,file=name,status='unknown')
       write(1,*) 'links'
       write(1,*) nlinks
       write(1,*) 'lcon'
       write(1,*) lcon
       do l=1,lcon
        write(1,*)'#      ','l     ','conc'
       do j=1,nlinks
        write(1,1000) j,l,cinit(l,j)
       enddo
       enddo
       write(1,*) 'Concentration node types'
       do l=1,lcon
         write(1,*)  'Consentration ',l
         write(1,*)  ' # ',' node','     c_top','    c_bot',
     +    '    argc1','    argc2'
        do j=0,mnodes
          write(1,1001) j, node_cprizn(j,l),c_top(j,l),c_bot(j,l),
     +    argc1(j,l),argc2(j,l)
        enddo
       enddo
      close(1,status='keep')
 1000 format(i4,1x,i4,1x,e10.4)
 1001 format(i4,1x,i4,1x,e10.4,1x,e10.4,1x,e10.4,1x,e10.4)
      return
      end
c=====================================================
      subroutine readconc(name)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12   name
      open(unit=1,file=name,status='unknown')
       read(1,*)
       read(1,*) nlinks
       read(1,*)
       read(1,*) lcon
       do l=1,lcon
        read(1,*)
       do j=1,nlinks
         read(1,1000) jj,ll,c_rab
         cinit(l,j)=c_rab
        do k=0,linkjmax(j)
         c(i_con(ll,jj,k))=c_rab
        enddo
       enddo
       enddo
       read(1,*)
       do l=1,lcon
         read(1,*)
         read(1,*)
        do j=0,mnodes
          read(1,1001) jj, node_cprizn(j,l),c_top(j,l),c_bot(j,l),
     +    argc1(j,l),argc2(j,l)
        enddo
       enddo
      close(1,status='keep')
 1000 format(i4,1x,i4,1x,e10.4)
 1001 format(i4,1x,i4,1x,e10.4,1x,e10.4,1x,e10.4,1x,e10.4)
      close(1,status='keep')
      return
      end
c=====================================================
      subroutine writecon_out(name)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12   name
      open(unit=1,file=name,status='unknown')
       write(1,*) 'time'
       write(1,*)  t
       do l=1,lcon
        write(1,*)'Conc. number ',l
        do j=1,nlinks
          write(1,*)'link number=',j
          do i=0,linkjmax(j)
            write(1,1000) i,c(i_con(l,j,i))
          enddo
        enddo
       enddo
      close(1,status='keep')
1000  format(i4,2x,e14.8)
      return
      end
c=====================================================
      subroutine readcon_out(name)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12   name
      open(unit=1,file=name,status='unknown')
       read(1,*)
       read(1,*)  t
       do l=1,lcon
        read(1,*)
        do j=1,nlinks
          read(1,*)
          do i=0,linkjmax(j)
            read(1,1000) ii,c(i_con(l,j,i))
          enddo
        enddo
       enddo
      close(1,status='keep')
1000  format(i4,2x,e14.8)
      return
      end
c=====================================================
