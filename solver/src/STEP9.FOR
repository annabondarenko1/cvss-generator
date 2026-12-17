c       function  s(p,n)
c       function  ds_dp(p,n)
c       function  f_delta_t(time)
c       function  f_delta_x(n)
c       function  f_kd(m)
c       function  a_koef_f(n)
c       function  b_koef_f(n)
c       function  c_koef_f(n)
c       function  d_koef_f(n)
c       function  bet_1(dtau,s1,u1,s2,u2)
c       function  bet_2(dtau,h,s1,ds1,u1,s2,ds2,u2)
c       function  bet_3(dtau,h,s1,ds1,u1,s2,ds2,u2)
c       function  bet_4(dtau,ds1,u1,ds2,u2)
c       subroutine step
c       subroutine stepasw
c       subroutine regul_asw
c       subroutine step_lgd
c       function  f_delta_t_lgd(time)
c       subroutine   fon
c       subroutine   spline_coeff
c       subroutine invariant(j,n,z,i_eq,i_av,rnorma,a_y12,snr_y12,
c     #                      rnr_y12,delta_y,y_k)
c       function qp_node(mnode)
c       function v_sistem()
c       function c_sistem(l)
c       function v_link (itype)
c       function  su(n,j)
c       subroutine control_linkbeg_linkend
c       subroutine transp_coeff_lgd
c       subroutine transp_coeff
c-------------------------------------------------
c       include  'fgraph.fi'
c       include 'flib.fi'
c-------------------------------------------------


       function  s(p,n)
c--s(p)-------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       rb_k=(smax(n)-smin(n))/(pmax(n)-pmin(n))
       if (p.gt.pmax(n)) then
       rb_s=smax(n)
       goto 1
       endif
       if (p.lt.pmin(n)) then
       rb_s=smin(n)
       goto 1
       endif
       rb_s=smin(n)+(p-pmin(n))*rb_k
 1     continue
       s=rb_s
c-------------------------------------------s(p)--
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  ds_dp(p,n)
c--ds_dp(p)---------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       rb_ds=(smax(n)-smin(n))/(pmax(n)-pmin(n))
       if ((p.gt.pmax(n)).or.(p.lt.pmin(n)))  rb_ds=0.

c           if (rb_ds.lt.0.0001)  rb_ds=0.0001
       ds_dp=rb_ds
c---------------------------------------ds_dp(p)--
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  f_delta_t(time)
c--delta_t(t)-------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       f_delta_t=tau

c-----------------------------------delta_t(t)----
       return
       end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       function  f_delta_x(n)
c--delta_x(n)-------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       f_delta_x=alenth(n)/linkjmax(n)

c-----------------------------------delta_x(n)----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  f_kd(m)
c--kd(m)------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       f_kd=   diffus(m)
c---------------------------------------kd(m)-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  a_koef_f(n)
c--a_koef_f------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       a_koef_f=a_koef
c---------------------------------------a_koef_f-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  b_koef_f(n)
c--b_koef_f------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       b_koef_f=b_koef
c---------------------------------------b_koef_f-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  c_koef_f(n)
c--c_koef_f------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       c_koef_f=c_koef
c---------------------------------------c_koef_f-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  d_koef_f(n)
c--d_koef_f------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       d_koef_f=d_koef
c---------------------------------------d_koef_f-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  bet_1(dtau,s1,u1,s2,u2)
c--bet_1------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       bet_1z=alambda1
       rbet_1=dtau*dtau/12.*(s1*u1+s2*u2)
       bet_1=rbet_1*bet_1z
c---------------------------------------bet_1-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  bet_2(dtau,h,s1,ds1,u1,s2,ds2,u2)
c--bet_2------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       bet_2z=alambda2
cc       rbet_2=h*h/6.+dtau*dtau/24.*(u1*u1+s1/(ds1+0.0000001)/ro
cc     #       +u2*u2+s2/(ds2+0.0000001)/ro)
       rbet_2=h*h/6.
       bet_2=rbet_2*bet_2z
c---------------------------------------bet_2-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  bet_3(dtau,h,s1,ds1,u1,s2,ds2,u2)
c--bet_3------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       bet_3z=alambda3
cc       rbet_3=h*h/6.+dtau*dtau/24.*(u1*u1+s1/(ds1+0.0000001)/ro
cc     #       +u2*u2+s2/(ds2+0.0000001)/ro)
       rbet_3=h*h/6.
       bet_3=rbet_3*bet_3z
c---------------------------------------bet_3-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  bet_4(dtau,ds1,u1,ds2,u2)
c--bet_4------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       bet_4z=alambda4
cc       rbet_4=dtau*dtau/12./ro*(u1/(ds1+0.0000001)+u2/(ds2+0.0000001))
cc       bet_4=rbet_4*bet_4z
       bet_4=0.
c---------------------------------------bet_4-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       subroutine control_linkbeg_linkend
c-- control_linkbeg_linkend -----------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
c**************
       mg=mnodes
       do m=0,mg
        k_m=nodedeg(m)
        do i_k=1,k_m
         n_k=nodelinks(m,i_k)
         if (linkbeg(n_k).ge.linkend(n_k)) then
!          write(*,*) 'error in linkbeg(m) or linkend(m),  m=',m
!          pause
!          stop
           iErrorCode=1
           if (iErrorCode.NE.0) Return
         endif
        enddo
       enddo
c**************
c------------------- control_linkbeg_linkend -----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

       subroutine step
c --step------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
       integer*2  dummy
c-------------------------------------------------
       integer*4  z_y12,snr_y12,rnr_y12,ha_y12
       real*8  a_y12,pivot_y12,aflag_y12,delta_y
       dimension  a_y12(420000),snr_y12(420000),rnr_y12(420000),
     #        pivot_y12(320000),ha_y12(30000,11),aflag_y12(8),
     #        iflag_y12(10),delta_y(30000),y_k(30000)

c-------------------------------------------------
c********
       call control_linkbeg_linkend
       if (iErrorCode.NE.0) Return
c********
       ds_dp_nol=0.00000001
       pi_const=3.1415926535897932
c********
       n_a_bernoulli=4
c**************
       k_iter=0
       do  i=1,imax
       y_k(i)=y(i)
       enddo

 100   continue
c--newton_iteration-------------------------------
       k_iter=k_iter+1
       rnorma=0.
       i_eq=0
       i_av=0
c**links******************************************
       ng=nlinks
       do 1 n=1,ng
c=1===============================================
       delta_x=f_delta_x(n)

       gamma1=delta_t/delta_x
       gamma2=1./delta_x
       gamma=gamma1*gamma2

       jmax=linkjmax(n)
       jmaxm1=jmax-1

c-------------------------------------------------
c-- j = 0 -------------------
       i_p0=ip(n,0)
       i_u0=iu(n,0)
       p0=y_k(i_p0)
       s0=s(p0,n)
       ds0=ds_dp(p0,n)
       u0=y_k(i_u0)
       c_0=dsqrt(s0/ro/(ds0+ds_dp_nol))
       u_1=u0+c_0
       u_2=u0-c_0
       if ((u_1.gt.0).and.(u_2.gt.0)) then
          ru_1=y_k(i_u0+2)
!          write(*,*) 'cv.zv. vxod. potok'
!          write(*,*) 'j=0','n=',n,'u=',u0,'c=',c_0,'u1=',ru_1
!      pause
!          stop
       iErrorCode=2
       if (iErrorCode.NE.0) Return
       else
        if ((u_1.lt.0).and.(u_2.lt.0)) then
          ru_1=y_k(i_u0+2)
!          write(*,*) 'cv.zv. vixod. potok'
!          write(*,*) 'j=0','n=',n,'u=',u0,'c=',c_0,'u1=',ru_1
!      pause
!          stop
           iErrorCode=3
           if (iErrorCode.NE.0) Return
        else
c***(-) invariant*************
       z=-1.
       call invariant(0,n,z,i_eq,i_av,rnorma,a_y12,snr_y12,
     #     rnr_y12,delta_y,y_k)
c*******************(-) invariant*****
        endif
       endif
c---------------- j = 0 -----
       do 2 j=1,jmaxm1
c=2===============================================
       jm1=j-1
       jp1=j+1

       i_pj=ip(n,j)
       i_uj=iu(n,j)
       i_pjm1=ip(n,jm1)
       i_ujm1=iu(n,jm1)
       i_pjp1=ip(n,jp1)
       i_ujp1=iu(n,jp1)
c--pj---------------------------------------------
       pj=y_k(i_pj)
       pjm1=y_k(i_pjm1)
       pjp1=y_k(i_pjp1)
       uj=y_k(i_uj)
       ujm1=y_k(i_ujm1)
       ujp1=y_k(i_ujp1)

       dsj=ds_dp(pj,n)
       dsjm1=ds_dp(pjm1,n)
       dsjp1=ds_dp(pjp1,n)
       sj=s(pj,n)
       sjm1=s(pjm1,n)
       sjp1=s(pjp1,n)

c**************
       c_j=dsqrt(sj/ro/(dsj+ds_dp_nol))
       c_jm1=dsqrt(sjm1/ro/(dsjm1+ds_dp_nol))
       c_jp1=dsqrt(sjp1/ro/(dsjp1+ds_dp_nol))
       z_nol=1.D+00
       rnorm_ucm=dabs(ujm1)+z_nol*c_jm1
       rb_rnorm=dabs(uj)+z_nol*c_j
       if(rb_rnorm.gt.rnorm_ucm) rnorm_ucm=rb_rnorm
       rnorm_ucp=dabs(uj)+z_nol*c_j
       rb_rnorm=dabs(ujp1)+z_nol*c_jp1
       if(rb_rnorm.gt.rnorm_ucp) rnorm_ucp=rb_rnorm
c**************
       rmax_a_su=0.5*delta_x*delta_x/(delta_t+1.D-15)
       rajm05=delta_x*(a_koef_f(n)+b_koef_f(n)*rnorm_ucm)
       if (j.eq.1)  rajm05=0.D+00
       rajp05=delta_x*(a_koef_f(n)+b_koef_f(n)*rnorm_ucp)
       if (j.eq.jmaxm1)  rajp05=0.D+00
       if (rajm05.gt.rmax_a_su)  rajm05=rmax_a_su
       if (rajp05.gt.rmax_a_su)  rajp05=rmax_a_su
       rajp05pajm05=rajp05+rajm05

       rb1=gamma1*sigma1
       b1_jm05=bet_1(delta_t,sjm1,ujm1,sj,uj)
       b1_jp05=bet_1(delta_t,sj,uj,sjp1,ujp1)
       b2_jm05=bet_2(delta_t,delta_x,sjm1,dsjm1,ujm1,sj,dsj,uj)
       b2_jp05=bet_2(delta_t,delta_x,sj,dsj,uj,sjp1,dsjp1,ujp1)
       apj_pjm1=-rb1*(0.5*ujm1+gamma2*rajm05)*dsjm1
     #          +gamma2*gamma2*dsjm1*b2_jm05
       apj_ujm1=-0.5*rb1*sjm1
     #          +gamma2*gamma2*b1_jm05
       apj_pj=dsj*(1.+gamma*sigma1*(rajp05pajm05))
     #          -gamma2*gamma2*dsj*(b2_jm05+b2_jp05)
       apj_uj=-gamma2*gamma2*(b1_jm05+b1_jp05)
       apj_pjp1=rb1*(0.5*ujp1-gamma2*rajp05)*dsjp1
     #          +gamma2*gamma2*dsjp1*b2_jp05
       apj_ujp1=0.5*rb1*sjp1
     #          +gamma2*gamma2*b1_jp05
c**************
       pjv_f=y(i_pj)
       pjm1v_f=y(i_pjm1)
       pjp1v_f=y(i_pjp1)
       ujv_f=y(i_uj)
       ujm1v_f=y(i_ujm1)
       ujp1v_f=y(i_ujp1)
       dsjv_f=ds_dp(pjv_f,n)
       dsjm1v_f=ds_dp(pjm1v_f,n)
       dsjp1v_f=ds_dp(pjp1v_f,n)
       sjv_f=s(pjv_f,n)
       sjm1v_f=s(pjm1v_f,n)
       sjp1v_f=s(pjp1v_f,n)
       rb1_f=sj-sjv_f
       rb2_f=sigma1*(sjp1*ujp1-sjm1*ujm1)
       rb3_f=(1.-sigma1)*(sjp1v_f*ujp1v_f-sjm1v_f*ujm1v_f)
       rb4_f=sigma1*(rajp05pajm05*sj-rajp05*sjp1-rajm05*sjm1)
       rb5_f=(1.-sigma1)*(rajp05pajm05*sjv_f-rajp05*sjp1v_f-
     #       rajm05*sjm1v_f)
       b1_jm05v_f=bet_1(delta_t,sjm1v_f,ujm1v_f,sjv_f,ujv_f)
       b1_jp05v_f=bet_1(delta_t,sjv_f,ujv_f,sjp1v_f,ujp1v_f)
       b2_jm05v_f=bet_2(delta_t,delta_x,sjm1v_f,dsjm1v_f,ujm1v_f,
     #            sjv_f,dsjv_f,ujv_f)
       b2_jp05v_f=bet_2(delta_t,delta_x,sjv_f,dsjv_f,ujv_f,sjp1v_f,
     #            dsjp1v_f,ujp1v_f)
       rb6_f=gamma2*gamma2*(-(b2_jm05+b2_jp05)*sj+b2_jp05*sjp1
     #       +b2_jm05*sjm1)
       rb7_f=gamma2*gamma2*((b2_jm05v_f+b2_jp05v_f)*sjv_f
     #       -b2_jp05v_f*sjp1v_f-b2_jm05v_f*sjm1v_f)
       rb8_f=gamma2*gamma2*(-(b1_jm05+b1_jp05)*uj+b1_jp05*ujp1
     #       +b1_jm05*ujm1)
       rb9_f=gamma2*gamma2*((b1_jm05v_f+b1_jp05v_f)*ujv_f
     #       -b1_jp05v_f*ujp1v_f-b1_jm05v_f*ujm1v_f)
       fpj=-(rb1_f+0.5*gamma1*(rb2_f+rb3_f)+gamma*(rb4_f+rb5_f)
     #     +rb6_f+rb7_f+rb8_f+rb9_f)
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=fpj
       rb_n=dabs(fpj)/delta_t
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_pjm1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pjm1
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_ujm1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_ujm1
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_pj
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pj
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_uj
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_uj
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_pjp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pjp1
c**************
       i_av=i_av+1
       a_y12(i_av)=apj_ujp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_ujp1
c--------------------------------------------pj---
c--uj---------------------------------------------
       rcjp05=delta_x*(c_koef_f(n)+d_koef_f(n)*rnorm_ucp)
       if (j.eq.jmaxm1)  rcjp05=0.D+00
       rcjm05=delta_x*(c_koef_f(n)+d_koef_f(n)*rnorm_ucm)
       if (j.eq.1)  rcjm05=0.D+00
       if (rcjm05.gt.rmax_a_su)  rcjm05=rmax_a_su
       if (rcjp05.gt.rmax_a_su)  rcjp05=rmax_a_su
       rcjp05pajm05=rcjp05+rcjm05

       b3_jm05=bet_3(delta_t,delta_x,sjm1,dsjm1,ujm1,sj,dsj,uj)
       b3_jp05=bet_3(delta_t,delta_x,sj,dsj,uj,sjp1,dsjp1,ujp1)
       b4_jm05=bet_4(delta_t,dsjm1,ujm1,dsj,uj)
       b4_jp05=bet_4(delta_t,dsj,uj,dsjp1,ujp1)
       auj_pjm1=-0.5*gamma1/ro*sigma3
     #          +gamma2*gamma2*dsjm1*b4_jm05
       auj_ujm1=-gamma1*(0.5*sigma2*ujm1+gamma2*sigma3*rcjm05)
     #          +gamma2*gamma2*b3_jm05
       auj_pj=delta_t*8.D+00*pi_const*rnu/re*alfa*sigma4*uj*
     #        dabs(ujv_f)**(betta-1.D+00)*sj**(alfa-1.D+00)*dsj
     #        -gamma2*gamma2*dsj*(b4_jm05+b4_jp05)
       auj_uj=1.+gamma*sigma3*rcjp05pajm05+delta_t*sigma4*
     #        8.D+00*pi_const*rnu/re*dabs(ujv_f)**(betta-1.D+00)
     #        *sj**alfa-gamma2*gamma2*(b3_jm05+b3_jp05)
       auj_pjp1=0.5*gamma1/ro*sigma3
     #          +gamma2*gamma2*dsjp1*b4_jp05
       auj_ujp1=gamma1*(0.5*sigma2*ujp1-gamma2*sigma3*rcjp05)
     #          +gamma2*gamma2*b3_jp05
c**************
       rb1_f=uj-ujv_f
       rb2_f=gamma1*sigma2*(0.25*(ujp1-ujm1)*(ujp1+ujm1))
       rb3_f=gamma1*(1.-sigma2)*(0.25*(ujp1v_f-ujm1v_f)*
     # (ujp1v_f+ujm1v_f))
       rb4_f=gamma1*sigma3*(0.5*(pjp1-pjm1)/ro-gamma2*
     #       (rcjp05*(ujp1-uj)-rcjm05*(uj-ujm1)))
       rb5_f=gamma1*(1.-sigma3)*(0.5*(pjp1v_f-pjm1v_f)/ro-gamma2*
     #       (rcjp05*(ujp1v_f-ujv_f)-rcjm05*(ujv_f-ujm1v_f)))
       rb6_f=delta_t*8.D+00*pi_const*sigma4*rnu/re*uj*dabs(ujv_f)**
     #       (betta-1.D+00)*sj**alfa
       rb7_f=delta_t*8.D+00*pi_const*(1.-sigma4)*rnu/re*ujv_f*
     #       dabs(ujv_f)**(betta-1.D+00)*sjv_f**alfa
c--Fg--
       fg_f=delta_t*g*dcos(cosz(n))
c--Fg--
       b3_jm05v_f=bet_3(delta_t,delta_x,sjm1v_f,dsjm1v_f,ujm1v_f,
     #            sjv_f,dsjv_f,ujv_f)
       b3_jp05v_f=bet_3(delta_t,delta_x,sjv_f,dsjv_f,ujv_f,sjp1v_f,
     #            dsjp1v_f,ujp1v_f)
       b4_jm05v_f=bet_4(delta_t,dsjm1v_f,ujm1v_f,
     #            dsjv_f,ujv_f)
       b4_jp05v_f=bet_4(delta_t,dsjv_f,ujv_f,
     #            dsjp1v_f,ujp1v_f)
       rb8_f=gamma2*gamma2*(-(b4_jm05+b4_jp05)*sj+b4_jp05*sjp1
     #       +b4_jm05*sjm1)
       rb9_f=gamma2*gamma2*((b4_jm05v_f+b4_jp05v_f)*sjv_f
     #       -b4_jp05v_f*sjp1v_f-b4_jm05v_f*sjm1v_f)
       rb10_f=gamma2*gamma2*(-(b3_jm05+b3_jp05)*uj+b3_jp05*ujp1
     #       +b3_jm05*ujm1)
       rb11_f=gamma2*gamma2*((b3_jm05v_f+b3_jp05v_f)*ujv_f
     #       -b3_jp05v_f*ujp1v_f-b3_jm05v_f*ujm1v_f)
       fuj=-(rb1_f+rb2_f+rb3_f+rb4_f-fg_f+rb5_f+rb6_f+rb7_f
     #       +rb8_f+rb9_f+rb10_f+rb11_f)
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=fuj
       rb_n=dabs(fuj)/delta_t
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_pjm1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pjm1
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_ujm1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_ujm1
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_pj
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pj
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_uj
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_uj
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_pjp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pjp1
c**************
       i_av=i_av+1
       a_y12(i_av)=auj_ujp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_ujp1
c--------------------------------------------uj---
c==============================================2==
 2     continue
c-- j = jmax -------------------
       i_pjmax=ip(n,jmax)
       i_ujmax=iu(n,jmax)
       pjmax=y_k(i_pjmax)
       sjmax=s(pjmax,n)
       dsjmax=ds_dp(pjmax,n)
       ujmax=y_k(i_ujmax)
       c_jmax=dsqrt(sjmax/ro/(dsjmax+ds_dp_nol))
       u_1=ujmax+c_jmax
       u_2=ujmax-c_jmax
       if ((u_1.lt.0).and.(u_2.lt.0)) then
          ru_1=y_k(i_ujmax-2)
!       write(*,*) 'cv.zv. vxod. potok'
!       write(*,*) 'j=jmax','n=',n,'u=',ujmax,'c=',c_jmax,'u1=',ru_1
!      pause
!          stop
          iErrorCode=4
          if (iErrorCode.NE.0) Return
       else
        if ((u_1.gt.0).and.(u_2.gt.0)) then
          ru_1=y_k(i_ujmax-2)
!       write(*,*) 'cv.zv. vixod. potok'
!       write(*,*) 'j=jmax','n=',n,'u=',ujmax,'c=',c_jmax,'u1=',ru_1
!      pause
!          stop
         iErrorCode=5
         if (iErrorCode.NE.0) Return
        else
c**************
c***(+) invariant*************
       z=1.
       call invariant(jmax,n,z,i_eq,i_av,rnorma,a_y12,snr_y12,
     #     rnr_y12,delta_y,y_k)
c********************(+) invariant*****
        endif
       endif
c---------------- j = jmax -----
c==============================================1==
 1     continue
c******************************************links**
c**nodes******************************************
       mg=mnodes
       do 3 m=0,mg
c=3===============================================
       if (nodetype(m).eq.0) then
c--gr.node----------------------------------------
c**************
       n_1=nodelinks(m,1)
c**************
       m_s=linkbeg(n_1)
       if (m.eq.m_s) then
        j_0=0
        j_1=1
        iz_n1=-1
       else
        j_0=linkjmax(n_1)
        j_1=j_0-1
        iz_n1=1
       endif
c**************
       i_kl=nodeprizn(m)
c**************
       if (i_kl.eq.1) then
c--q(t) /i_kluch=1/-------------------------------
        i_p0=ip(n_1,j_0)
        i_u0=iu(n_1,j_0)
        p0=y_k(i_p0)
        s0=s(p0,n_1)
        ds0=ds_dp(p0,n_1)
        u0=y_k(i_u0)
c**************
        fu0=-qp_node(m)-iz_n1*u0*s0
c**************
        i_eq=i_eq+1
        delta_y(i_eq)=fu0
        rb_n=dabs(fu0)
        if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
        i_av=i_av+1
        a_y12(i_av)=iz_n1*u0*ds0
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p0
c**************
        i_av=i_av+1
        a_y12(i_av)=iz_n1*s0
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_u0
c-------------------------------q(t) /i_kluch=1/--
       endif
       if (i_kl.eq.2) then
c--p(t) /i_kluch=2/-------------------------------
        i_p0=ip(n_1,j_0)
        p0=y_k(i_p0)
c**************
        fp0=qp_node(m)-p0
c**************
        i_eq=i_eq+1
        delta_y(i_eq)=fp0
        rb_n=dabs(fp0)
        if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
        i_av=i_av+1
        a_y12(i_av)=1.
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p0
c-------------------------------p(t) /i_kluch=2/--
       endif
       if (i_kl.eq.3) then
c--dq/dx=0 /i_kluch=3/----------------------------
        i_p0=ip(n_1,j_0)
        i_u0=iu(n_1,j_0)
        i_p1=ip(n_1,j_1)
        i_u1=iu(n_1,j_1)
        p0=y_k(i_p0)
        s0=s(p0,n_1)
        ds0=ds_dp(p0,n_1)
        u0=y_k(i_u0)
        p1=y_k(i_p1)
        s1=s(p1,n_1)
        ds1=ds_dp(p1,n_1)
        u1=y_k(i_u1)
c**************
        fu0=s0*u0-s1*u1
c**************
        i_eq=i_eq+1
        delta_y(i_eq)=fu0
        rb_n=dabs(fu0)
        if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
        i_av=i_av+1
        a_y12(i_av)=-u0*ds0
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p0
c**************
        i_av=i_av+1
        a_y12(i_av)=-s0
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_u0
c**************
        i_av=i_av+1
        a_y12(i_av)=u1*ds1
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p1
c**************
        i_av=i_av+1
        a_y12(i_av)=s1
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_u1
c----------------------------dq/dx=0 /i_kluch=3/--
       endif
       if (i_kl.eq.4) then
c--dp/dx=0 /i_kluch=4/----------------------------
        i_p0=ip(n_1,j_0)
        i_p1=ip(n_1,j_1)
        p0=y_k(i_p0)
        p1=y_k(i_p1)
c**************
        fp0=p0-p1
c**************
        i_eq=i_eq+1
        delta_y(i_eq)=fp0
        rb_n=dabs(fp0)
        if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
        i_av=i_av+1
        a_y12(i_av)=-1.
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p0
c**************
        i_av=i_av+1
        a_y12(i_av)=1.
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p1
c----------------------------dp/dx=0 /i_kluch=4/--
       endif
       if (i_kl.eq.5) then
c----kidney /i_kluch=5/--------------------------
       n_1=nodelinks(m,1)
       n_2=nodelinks(m,2)
c**************
       m_1=linkbeg(n_1)
       if (m_1.eq.m)  m_1=linkend(n_1)
        m_2=linkbeg(n_2)
       if (m_2.eq.m)  m_2=linkend(n_2)
        iz_1=1
        j_1=linkjmax(n_1)
       if (m_1.gt.m)  then
        iz_1=-1
        j_1=0
       endif
       iz_2=1
       j_2=linkjmax(n_2)
       if (m_2.gt.m)  then
        iz_2=-1
        j_2=0
       endif
       i_p1=ip(n_1,j_1)
       i_u1=iu(n_1,j_1)
       i_p2=ip(n_2,j_2)
       i_u2=iu(n_2,j_2)
c---su + su = f----------------------------------------------
       delta_q=qp_node(m)
       u1=y_k(i_u1)
       u2=y_k(i_u2)
       p1=y_k(i_p1)
       p2=y_k(i_p2)
       s1=s(p1,n_1)
       s2=s(p2,n_2)
       a1_p1=iz_1*u1*ds_dp(p1,n_1)
       a1_u1=iz_1*s1
       a1_p2=iz_2*u2*ds_dp(p2,n_2)
       a1_u2=iz_2*s2
       f1=delta_q-iz_2*s2*u2-iz_1*s1*u1
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=f1
       rb_n=dabs(f1)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_u1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u1
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_u2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u2
c-----su = kd(p-p)--------------------------------------------
       rkd=f_kd(m)
       a2_p1=iz_1*u1*ds_dp(p1,n_1)-rkd
       a2_p2=rkd
       a2_u1=iz_1*s1
       f2=rkd*(p1-p2)-iz_1*s1*u1
       f3=rkd*(p2-p1)-iz_2*s2*u2
c**************
      if ((a1_u1*i_u1.gt.0)) then
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=f2
       rb_n=dabs(f2)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************

       i_av=i_av+1
       a_y12(i_av)=a2_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_u1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u1
      else
       i_eq=i_eq+1
       delta_y(i_eq)=f3
       rb_n=dabs(f3)
       if (rb_n.gt.rnorma)  rnorma=rb_n

       i_av=i_av+1
       a_y12(i_av)=-a2_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=-a2_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_u2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u2
      endif
c-------------------------kidney /i_kluch=5/---------
       endif
       if (i_kl.eq.6) then
c--q_heard /i_kluch=6/-------------------------------
        i_p0=ip(n_1,j_0)
        i_u0=iu(n_1,j_0)
        p0=y_k(i_p0)
        s0=s(p0,n_1)
        ds0=ds_dp(p0,n_1)
        u0=y_k(i_u0)
c**************
        if(arg_4(m).gt.0.) then
c         zheludochek
          fu0=-qp_node(m)-iz_n1*u0*s0
c**************
          i_eq=i_eq+1
          delta_y(i_eq)=fu0
          rb_n=dabs(fu0)
          if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
          i_av=i_av+1
          a_y12(i_av)=iz_n1*u0*ds0
          rnr_y12(i_av)=i_eq
          snr_y12(i_av)=i_p0
c**************
          i_av=i_av+1
          a_y12(i_av)=iz_n1*s0
          rnr_y12(i_av)=i_eq
          snr_y12(i_av)=i_u0
        endif
        if(arg_4(m).lt.1.) then
c       predserdie
          if(isys.eq.1) then
c           sistola - Q=0
            fu0=-u0*s0
c**************
            i_eq=i_eq+1
            delta_y(i_eq)=fu0
            rb_n=dabs(fu0)
            if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
            i_av=i_av+1
            a_y12(i_av)=u0*ds0
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_p0
c**************
            i_av=i_av+1
            a_y12(i_av)=s0
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_u0
          endif
          if(isys.eq.0) then
c           diastola - p=p(t)
c            fp0=qp_node(m)-p0
            fp0=p_bot(m)-p0
c            fp0=-p0
c**************
            i_eq=i_eq+1
            delta_y(i_eq)=fp0
            rb_n=dabs(fp0)
            if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
            i_av=i_av+1
            a_y12(i_av)=1.
            rnr_y12(i_av)=i_eq
            snr_y12(i_av)=i_p0
          endif
        endif
c-------------------------------q_heard /i_kluch=6/--
       endif
       if (i_kl.eq.7) then
c--p_heard /i_kluch=7/-------------------------------
        i_p0=ip(n_1,j_0)
        p0=y_k(i_p0)
c**************
        fp0=qp_node(m)-p0
c**************
        i_eq=i_eq+1
        delta_y(i_eq)=fp0
        rb_n=dabs(fp0)
        if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
        i_av=i_av+1
        a_y12(i_av)=1.
        rnr_y12(i_av)=i_eq
        snr_y12(i_av)=i_p0
c-------------------------------p_heard /i_kluch=7/--
       endif
c----------------------------------------gr.node--
       endif
       if (nodetype(m).eq.1) then
c--vetvl.-----------------------------------------
c**************
       k_m=nodedeg(m)
       f_su=0.


       i_av_su=i_av+n_a_bernoulli*(k_m-1)
       i_eq_su=i_eq+k_m

       do i_k=1,k_m
       n_k=nodelinks(m,i_k)
       j_k=0
       iz_k=-1
       if (linkend(n_k).eq.m) then
       j_k=linkjmax(n_k)
       iz_k=1
       endif
       i_pk=ip(n_k,j_k)
       i_uk=iu(n_k,j_k)
c--p1=pk------------------------------------------
       pk=y_k(i_pk)
       uk=y_k(i_uk)
       if (i_k.eq.1) then
       p1=pk
       u1=uk
       i_p1=i_pk
       i_u1=i_uk
       else
c**************
       i_eq=i_eq+1
       rb_f=ip_bernoulli*0.5*ro*(uk*uk-u1*u1)+pk-p1
       delta_y(i_eq)=rb_f
       rb_n=dabs(rb_f)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=1.D+00
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=ip_bernoulli*ro*u1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u1
c**************
       i_av=i_av+1
       a_y12(i_av)=-1.D+00
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pk
c**************
       i_av=i_av+1
       a_y12(i_av)=-ip_bernoulli*ro*uk
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_uk
c------------------------------------------p1=pk--
       endif
c--sum(suk)=0-------------------------------------
       s_k=s(pk,n_k)
       ds_k=ds_dp(pk,n_k)
       f_su=f_su+iz_k*s_k*uk
c**************
       i_av_su=i_av_su+1
       a_y12(i_av_su)=uk*ds_k*iz_k
       rnr_y12(i_av_su)=i_eq_su
       snr_y12(i_av_su)=i_pk
c**************
       i_av_su=i_av_su+1
       a_y12(i_av_su)=s_k*iz_k
       rnr_y12(i_av_su)=i_eq_su
       snr_y12(i_av_su)=i_uk
       enddo
c**************
       delta_q=qp_node(m)
       f_su=f_su-delta_q
c**************
       delta_y(i_eq_su)=-f_su
       rb_n=dabs(f_su)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c------------------------------------sum(suk)=0---
       i_eq=i_eq_su
       i_av=i_av_su
c----------------------------------------vetvl.---
       endif
       if (nodetype(m).eq.2) then
c--tkan.------------------------------------------
       n_1=nodelinks(m,1)
       n_2=nodelinks(m,2)
c**************
       m_1=linkbeg(n_1)
       if (m_1.eq.m)  m_1=linkend(n_1)
        m_2=linkbeg(n_2)
       if (m_2.eq.m)  m_2=linkend(n_2)
       iz_1=1
       j_1=linkjmax(n_1)
       if (m_1.gt.m)  then
       iz_1=-1
       j_1=0
       endif
       iz_2=1
       j_2=linkjmax(n_2)
       if (m_2.gt.m)  then
       iz_2=-1
       j_2=0
       endif
       i_p1=ip(n_1,j_1)
       i_u1=iu(n_1,j_1)
       i_p2=ip(n_2,j_2)
       i_u2=iu(n_2,j_2)
c-------------------------------------------------
       delta_q=qp_node(m)
       u1=y_k(i_u1)
       u2=y_k(i_u2)
       p1=y_k(i_p1)
       p2=y_k(i_p2)
       s1=s(p1,n_1)
       s2=s(p2,n_2)
       a1_p1=iz_1*u1*ds_dp(p1,n_1)
       a1_u1=iz_1*s1
       a1_p2=iz_2*u2*ds_dp(p2,n_2)
       a1_u2=iz_2*s2
       f1=delta_q-iz_2*s2*u2-iz_1*s1*u1
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=f1
       rb_n=dabs(f1)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_u1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u1
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a1_u2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u2
c-------------------------------------------------
       rkd=f_kd(m)
       a2_p1=iz_1*u1*ds_dp(p1,n_1)-rkd
       a2_p2=rkd
       a2_u1=iz_1*s1
       a2_u2=iz_2*s2
       f2=rkd*(p1-p2)-iz_1*s1*u1
       f3=rkd*(p2-p1)-iz_2*s2*u2
c**************
      if(((a1_u1*i_u1.gt.0).and.(delta_q.ne.0))
     # .or.(qp_node(m).eq.0)) then
       i_eq=i_eq+1
       delta_y(i_eq)=f2
       rb_n=dabs(f2)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_u1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u1
       endif
       if((a1_u1*i_u1.le.0)
     #  .and.(delta_q.ne.0)) then
       i_eq=i_eq+1
       delta_y(i_eq)=f3
       rb_n=dabs(f3)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       i_av=i_av+1
       a_y12(i_av)=-a2_p1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p1
c**************
       i_av=i_av+1
       a_y12(i_av)=-a2_p2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_p2
c**************
       i_av=i_av+1
       a_y12(i_av)=a2_u2
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_u2
       endif
c-----------------------------------------tkan.---
       endif
c==============================================3==
 3     continue
c******************************************nodes**
c--delta_y----------------------------------------
c--n_y12, z_y12-----------------------------------
       if (i_eq.ne.imax) then
!       write(*,*) '         i_eq .ne. imax'
!       write(*,*) '          stop program'
!      pause
!       stop
         iErrorCode=6
         if (iErrorCode.NE.0) Return
       endif
       n_y12=imax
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
c--y12ma------------------------------------------
       call  y12ma(n_y12,z_y12,a_y12,snr_y12,nn_y12,
     #     rnr_y12,nn1_y12,pivot_y12,ha_y12,iha_y12,
     #     aflag_y12,iflag_y12,delta_y,ifail_y12)
       if (ifail_y12.ne.0) then
!        write(*,*) '       error in y12ma'
!        write(*,*) ' ifail=',ifail_y12
!        write(*,*) '            stop program'
!        pause
!        stop
         iErrorCode=7
c         iErrorCode=ifail_y12
         if (iErrorCode.NE.0) Return
       endif
c-----------------------------------------y12ma---
c---------------------------------------delta_y---
c-------------------------------
       rnorm_delt=0.D+00
       do  i=1,n_y12
        rdel=dabs(delta_y(i))
        if (rnorm_delt.lt.rdel)  rnorm_delt=rdel
       enddo
c-------------------------------
       if (((rnorma.gt.epsilon_newton).or.(rnorm_delt.gt.
     #       epsilon_newton)).and.(k_iter.lt.max_n_iter)) then
c--y_k+1------------------------------------------
       do 7 i=1,n_y12
        y_k(i)=y_k(i)+delta_y(i)
7     continue
       go to 100
c-----------------------------------------y_k+1---
       endif
c------------------------------newton_iteration---
c--y(t+delta_t)-----------------------------------
       do 8 i=1,n_y12
        y(i)=y_k(i)+delta_y(i)
 8     continue
c----------------------------------y(t+delta_t)---
c -----------------------------------------step---
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

       subroutine stepasw
c --step------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c      parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
       integer*2  dummy
c-------------------------------------------------
       integer*4  z_y12,snr_y12,rnr_y12,ha_y12
       real*8  a_y12,pivot_y12,aflag_y12,y_cur,y_k
       dimension  a_y12(30000),snr_y12(30000),rnr_y12(30000),
     #        pivot_y12(10000),ha_y12(10000,11),aflag_y12(8),
     #        iflag_y12(10),y_cur(10000),y_k(10000)
c-------------------------------------------------
c********
       call control_linkbeg_linkend
       if (iErrorCode.NE.0) Return
c********
       ds_dp_nol=0.00000001
       pi_const=3.1415926535897932
c********
       n_a_bernoulli=4
c**************
       k_iter=0
       do  i=1,imax
         y_cur(i)=y(i)
         y_k(i) = y(i)
       enddo

 100   continue
c--------------------------------

c--------------------------------
         k_iter=k_iter+1
       rnorma=0.
       i_coun=0
       i_eq=0
c**links******************************************
       ng=nlinks
       do 1 n=1,ng
c=1===============================================
       delta_x=f_delta_x(n)

       gamma1=delta_t/delta_x

       jmax=linkjmax(n)
       jmaxm1=jmax-1

       do 2 j=0,jmaxm1
c=2===============================================
         iu1 = iu(n,j)
         ip1 = ip(n,j)
         iu2 = iu(n,j+1)
         ip2 = ip(n,j+1)

c----control sv.zv.------------------------
         p_check = y_k(ip1)
         s_check = s(p_check,n)
         c_check = dsqrt(s_check/ro/(ds_dp(pn,n)+ds_dp_nol))
         u_check = y_k(iu1)
         if  (dabs(u_check).gt.dabs(c_check)) then
!       write(*,*) 'cv.zv. potok link=',  n
!      pause
!          stop
         iErrorCode=8
         if (iErrorCode.NE.0) Return
         endif
c----------------------------control cv.zv.------------------

         y_u = 0.5*(y_k(iu1)+  y_k(iu2))
         y_p = 0.5*(y_k(ip1)+  y_k(ip2))
         y_s = s(y_p,n)
         yu_cur = 0.5*(y_cur(iu1)+  y_cur(iu2))
         yp_cur = 0.5*(y_cur(ip1)+  y_cur(ip2))
         ys_cur = s(yp_cur,n)

        i_eq = i_eq + 1
c-----------Правая часть первого уравнения-----------
          fr =  ds_dp(y_p,n)*(y_cur(ip1) +  y_cur(ip2)) -
     #   2.*(1-sigma1)*gamma1*ys_cur*
     #   (y_cur(iu2)-y_cur(iu1)) -
     #   2.*(1-sigma1)*gamma1*yu_cur*ds_dp(y_p,n)*
     #   (y_cur(ip2)-y_cur(ip1))
          y(i_eq) = fr
C----------------------------------------------------
         i_coun = i_coun+1
       a_y12(i_coun) = ds_dp(y_p,n)*(1. - 2.*sigma1*gamma1*y_u)
       snr_y12(i_coun) = ip1
       rnr_y12(i_coun) = i_eq

         i_coun = i_coun+1
         a_y12(i_coun) = - 2.*sigma1*gamma1*y_s
       snr_y12(i_coun) = iu1
       rnr_y12(i_coun) = i_eq

         i_coun = i_coun+1
         a_y12(i_coun) = ds_dp(y_p,n)*(1. + 2.*sigma1*gamma1*y_u)
       snr_y12(i_coun) = ip2
       rnr_y12(i_coun) = i_eq

         i_coun = i_coun+1
         a_y12(i_coun) =  2.*sigma1*gamma1*y_s
       snr_y12(i_coun) = iu2
       rnr_y12(i_coun) = i_eq
c-----------------Second equation-----------------
        i_eq = i_eq + 1
c-------------Правая часть второго уравнения------
      fr =  y_cur(iu1) +  y_cur(iu2) -
     #   2.*(1-sigma1)*gamma1*yu_cur*
     #   (y_cur(iu2)-y_cur(iu1)) -
     #   2.*(1-sigma1)*gamma1*
     #   (y_cur(ip2)-y_cur(ip1))/ro
     #   -2.*delta_t*rnu*8.*pi_const*(1-sigma1)*(yu_cur)/(ys_cur*re)+
     #   delta_t*g*dcos(cosz(n))
         y(i_eq) = fr

c-----------------------------------------------------
           i_coun = i_coun+1
           a_y12(i_coun) =  - 2.*sigma1*gamma1/ro
       snr_y12(i_coun) = ip1
       rnr_y12(i_coun) = i_eq

           i_coun = i_coun+1
           a_y12(i_coun) =  1.- 2.*sigma1*gamma1*y_u
     # + 8.*sigma1*delta_t*pi_const*rnu/(y_s*re)
       snr_y12(i_coun) = iu1
       rnr_y12(i_coun) = i_eq

         i_coun = i_coun+1
         a_y12(i_coun) =  2.*sigma1*gamma1/ro
       snr_y12(i_coun) = ip2
       rnr_y12(i_coun) = i_eq

       i_coun = i_coun+1
         a_y12(i_coun) =  1. + 2.*sigma1*gamma1*y_u
     # + 8.*sigma1*delta_t*pi_const*rnu/(y_s*re)
       snr_y12(i_coun) = iu2
       rnr_y12(i_coun) =i_eq

c==============================================2==
 2     continue
c==============================================1==
 1     continue
c******************************************links**
c**nodes******************************************

         mg=mnodes
       do 3 m=0,mg
c=3===============================================
       if (nodetype(m).eq.0) then
c--gr.node----------------------------------------
c**************
       n_1=nodelinks(m,1)
c**************
       m_s=linkbeg(n_1)
       if (m.eq.m_s) then
        j_0=0
        j_1=1
      iz_n=-1
       else
        j_0=linkjmax(n_1)
        j_1=linkjmax(n_1)-1
      iz_n=1
       endif
c**************
       i_kl=nodeprizn(m)
c**************
       if (i_kl.eq.1) then
c--q(t) /i_kluch=1/-------------------------------
        i_u0=iu(n_1,j_0)
          i_p0=ip(n_1,j_0)
          p_i = y_k(i_p0)
          si = s(p_i,n_1)
        fu0 = -qp_node(m)
c**************
        i_eq = i_eq + 1
        y(i_eq)=fu0
c**************
          i_coun = i_coun +1
        a_y12(i_coun)=iz_n*si
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_u0
c**************
c-------------------------------q(t) /i_kluch=1/--
      endif
      if (i_kl.eq.2) then
c--p(t) /i_kluch=2/-------------------------------
        i_p0=ip(n_1,j_0)
c**************
        fp0=qp_node(m)
c**************
        i_eq = i_eq +1
          y(i_eq)=fp0
c**************
        i_coun = i_coun +1
          a_y12(i_coun)=1.
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_p0
c-------------------------------p(t) /i_kluch=2/--
       endif
c--dq/dx=0, dp/dx=0-------------------------------
      if ((i_kl.eq.3)) then
!      write(*,*) 'error in qp_node'
!      pause
!      stop
         iErrorCode=9
         if (iErrorCode.NE.0) Return
      endif
c--dp/dp=0 /i_kiuch=4/---------------------------
        if((i_kl.eq.4)) then
        i_p0=ip(n_1,j_0)
        i_p1=ip(n_1,j_1)
        p0=y_k(i_p0)
        p1=y_k(i_p1)
c**************
        fp0=p0-p1
c**************
        i_eq=i_eq+1
        y(i_eq)=fp0
c**************
        i_coun=i_coun+1
        a_y12(i_coun)=-1.
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_p0
c**************
        i_coun=i_coun+1
        a_y12(i_coun)=1.
        rnr_y12(i_coun)=i_eq
        endif
c------------------------------dp/dx=0-----------
c----------------------------------/i_kluch=3,4/--
c--kidney /i_kluch=5/-----------------------------
       if (i_kl.eq.5) then
        n_1=nodelinks(m,1)
        n_2=nodelinks(m,2)
c**************
        m_1=linkend(n_1)
        if (m_1.eq.m)  then
          iz_1=1
          j_1=linkjmax(n_1)
          else
          iz_1 = -1
          j_1 = 0
        endif
        m_1 = linkend(n_2)
        if (m_1.eq.m) then
          iz_2=1
          j_2 = linkjmax(n_2)
          else
          iz_2 = -1
          j_2 = 0
        endif

        i_u1=iu(n_1,j_1)
        i_p1=ip(n_1,j_1)
        i_u2=iu(n_2,j_2)
        i_p2=ip(n_2,j_2)
c-------------------------------------------------
        p1=y_k(i_p1)
        p2=y_k(i_p2)

        s1=s(p1,n_1)
        s2=s(p2,n_2)
        a1_u1=iz_1*s1
        a1_u2=iz_2*s2

c-------kidney artery--------------------------
c        i_node=int(arg_5(m))
c        n_kidney=nodelinks(i_node,1)
c**************
c        m_kidney=linkend(n_kidney)
c        if (m_kidney.eq.i_node)  then
c          i_kidney=ip(n_kidney,linkjmax(n_kidney))
c          else
c          i_kidney=ip(n_kidney,0)
c        endif
c        p_kidney=y_k(i_kidney)
c-----------------------------------------------
        q_norm = q_bot(m)
        p_norm = p_bot(m)
c-------------su = su-----------------------------
        i_eq = i_eq + 1
        y(i_eq) = q_norm*(2.**(pm*(p_kidney-p_norm)))
c**************
        i_coun = i_coun + 1
        a_y12(i_coun)=a1_u1
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_u1
c**************
        i_coun = i_coun + 1
        a_y12(i_coun)=a1_u2
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_u2
c**************
c------------su = Kd(p-p)--------------------------
        i_eq = i_eq + 1
        y(i_eq) = 0

       if  (a1_u1*i_u1.gt.0) then
       i_coun = i_coun + 1
       a_y12(i_coun)=-f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p1
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p2
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u1
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u1
      else
       i_coun = i_coun + 1
       a_y12(i_coun)=f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p1
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=-f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p2
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u2
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u2

      endif
c**************
       endif
c-----------------------------kidney /i_kluch=5/--
       if (i_kl.eq.6) then
c--q_heard /i_kluch=6/-------------------------------
        i_u0=iu(n_1,j_0)
          i_p0=ip(n_1,j_0)
          p_i = y_k(i_p0)
          si = s(p_i,n_1)
c**************
        if(arg_4(m).gt.0.) then
c         zheludochek
          fu0 = -qp_node(m)
c**************
          i_eq = i_eq + 1
          y(i_eq)=fu0
c**************
          i_coun = i_coun +1
          a_y12(i_coun)=iz_n*si
          rnr_y12(i_coun)=i_eq
          snr_y12(i_coun)=i_u0
        endif
        if(arg_4(m).lt.1.) then
c       predserdie
          if(isys.eq.1) then
c         sistola - Q=0
            fu0=0
c**************
          i_eq = i_eq + 1
          y(i_eq)=fu0
c**************
          i_coun = i_coun +1
          a_y12(i_coun)=si
          rnr_y12(i_coun)=i_eq
          snr_y12(i_coun)=i_u0
        endif

          if(isys.eq.0) then
c         diastola - p=p(t)
c         fp0=qp_node(m)-p0
            fp0=p_bot(m)
c         fp0=-p0
c**************
          i_eq = i_eq +1
          y(i_eq)=fp0
c**************
          i_coun = i_coun +1
          a_y12(i_coun)=1.
          rnr_y12(i_coun)=i_eq
          snr_y12(i_coun)=i_p0
          endif
        endif
c-------------------------------q_heard /i_kluch=6/--
      endif
       if (i_kl.eq.7) then
c--p_heard /i_kluch=7/-------------------------------
        i_p0=ip(n_1,j_0)
c**************
        fp0=qp_node(m)
c**************
        i_eq = i_eq +1
          y(i_eq)=fp0
c**************
        i_coun = i_coun +1
          a_y12(i_coun)=1.
        rnr_y12(i_coun)=i_eq
        snr_y12(i_coun)=i_p0
c-------------------------------p_heard /i_kluch=7/--
       endif
c----------------------------------------gr.node--
       endif
       if (nodetype(m).eq.1) then
c--vetvl.-----------------------------------------
c**************
       k_m=nodedeg(m)

       do i_k=1,k_m
       n_k=nodelinks(m,i_k)
       j_k=0
       iz_k=-1
       if (linkend(n_k).eq.m) then
       j_k=linkjmax(n_k)
       iz_k=1
       endif
       i_pk=ip(n_k,j_k)
       i_uk=iu(n_k,j_k)
c--p1=pk------------------------------------------
c********************
         if (i_k.eq.1) then
        do jm = 1,k_m-1
          i_coun = i_coun + 1
           a_y12(i_coun) = 1.
           rnr_y12(i_coun) = i_eq + jm
           snr_y12(i_coun) = i_pk
        enddo
c*****************
         else
       i_coun = i_coun + 1
         a_y12(i_coun)=-1.
       rnr_y12(i_coun)=i_eq + i_k - 1
       snr_y12(i_coun)=i_pk
c***************
c------------------------------------------p1=pk--
       endif
c--sum(suk)=0-------------------------------------
         p_i=y_k(i_pk)
         si = s(p_i,n_k)
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=si*iz_k
       rnr_y12(i_coun)=i_eq + k_m
       snr_y12(i_coun)=i_uk
c**************
         enddo
c**************
       do jm2 = 1,k_m-1
       i_eq = i_eq +1
       y(i_eq)=0.
       enddo
       i_eq = i_eq+1
       y(i_eq)=qp_node(m)
c------------------------------------sum(suk)=0---

c----------------------------------------vetvl.---
       endif
       if (nodetype(m).eq.2) then
c--tkan.------------------------------------------
       n_1=nodelinks(m,1)
       n_2=nodelinks(m,2)
c**************
      m_1=linkend(n_1)
      if (m_1.eq.m)  then
       iz_1=1
       j_1=linkjmax(n_1)
       else
       iz_1 = -1
       j_1 = 0
       endif
       m_1 = linkend(n_2)
       if (m_1.eq.m) then
       iz_2=1
       j_2 = linkjmax(n_2)
       else
       iz_2 = -1
       j_2 = 0
       endif


       i_u1=iu(n_1,j_1)
         i_p1=ip(n_1,j_1)
       i_u2=iu(n_2,j_2)
         i_p2=ip(n_2,j_2)

c-------------------------------------------------
       p1=y_k(i_p1)
       p2=y_k(i_p2)
       s1=s(p1,n_1)
       s2=s(p2,n_2)
       a1_u1=iz_1*s1
       a1_u2=iz_2*s2
c-------------su = su-----------------------------
         i_eq = i_eq +1
       y(i_eq) = qp_node(m)
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u1
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u1
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u2
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u2
c**************
c------------su = Kd(p-p)--------------------------
       i_eq = i_eq + 1
       y(i_eq) = qp_node(m)

      if(((a1_u1*i_u1.gt.0).and.(qp_node(m)
     # .ne.0)).or.(qp_node(m).eq.0)) then
       i_coun = i_coun + 1
       a_y12(i_coun)=-f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p1
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p2
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u1
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u1
       endif
c**************
       if((a1_u1*i_u1.le.0)
     # .and.(qp_node(m).ne.0)) then
        i_coun = i_coun + 1
       a_y12(i_coun)=f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p1
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=-f_kd(m)
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_p2
c**************
       i_coun = i_coun + 1
       a_y12(i_coun)=a1_u2
       rnr_y12(i_coun)=i_eq
       snr_y12(i_coun)=i_u2
       endif
c-----------------------------------------tkan.---
       endif
c==============================================3==
 3     continue
c******************************************nodes**
c--delta_y----------------------------------------
c--n_y12, z_y12-----------------------------------
       if (i_eq.ne.imax) then
!       write(*,*) '         i_eq .ne. imax'
!       write(*,*) '          stop program'
!      pause
!       stop
         iErrorCode=10
         if (iErrorCode.NE.0) Return
       endif
       n_y12=imax
       z_y12=i_coun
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
c--y12ma------------------------------------------
       call  y12ma(n_y12,z_y12,a_y12,snr_y12,nn_y12,
     #     rnr_y12,nn1_y12,pivot_y12,ha_y12,iha_y12,
     #     aflag_y12,iflag_y12,y,ifail_y12)
       if (ifail_y12.ne.0) then
!       write(*,*) '       error in y12ma'
!        write(*,*) '            stop program'
!        pause
!        stop
         iErrorCode=11
         if (iErrorCode.NE.0) Return
       endif
c-----------------------------------------y12ma---
c---------------------------------------delta_y---
c-------------------------------
       rnorm_delt=0.D+00
       do  i=1,n_y12
        rdel=dabs(y(i)-y_k(i))
        if (rnorm_delt.lt.rdel)  rnorm_delt=rdel
       enddo
c-------------------------------
       if (((rnorm_delt.gt.epsilon_newton))
     #         .and.(k_iter.lt.max_n_iter)) then
c--y_k+1------------------------------------------
         do i = 1,imax
         y_k(i) = y(i)
         enddo
           goto 100
c-----------------------------------------y_k+1---
       endif
c------------------------------iteration---
c        call regul_asw
         if (iErrorCode.NE.0) Return
c--y(t+delta_t)-----------------------------------
       do 8 i=1,n_y12
        y_cur(i)=y(i)
8     continue
c----------------------------------y(t+delta_t)---
c -----------------------------------------stepasw---
       return
       end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
c--regularization-------------------------
       subroutine regul_asw
        implicit real*8 (a-h,o-z), integer*4 (i-n)
c      parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
       integer*2  dummy
c-------------------------------------------------
       integer*4  z_y12,snr_y12,rnr_y12,ha_y12
       real*8  a_y12,pivot_y12,aflag_y12,y_cur,y_k,mu_reg
       dimension  a_y12(420000),snr_y12(420000),rnr_y12(420000),
     #        pivot_y12(320000),ha_y12(30000,11),aflag_y12(8),
     #        iflag_y12(10),delta_y(30000),y_k(30000)

           i_eq = 0
         i_coun = 0

         do jnr = 1,nlinks

         delta_x = f_delta_x(jnr)
         gamma2=delta_t/delta_x/delta_x
         mu_reg = 0.*delta_x *delta_x

          jmr_max = linkjmax(jnr)
c--j=0------------------------------
           ip1 = ip(jnr,0)
             iu1 = iu(jnr,0)

           i_eq = i_eq + 1
           y_k(i_eq) = y(ip1)
           i_coun = i_coun + 1
           a_y12(i_coun) = 1.
           snr_y12(i_coun) = ip1
           rnr_y12(i_coun) = i_eq

           i_eq = i_eq + 1
           y_k(i_eq) = y(iu1)
         i_coun = i_coun + 1
         a_y12(i_coun) = 1.
         snr_y12(i_coun) = iu1
         rnr_y12(i_coun) = i_eq
c---------------------------------j=0----
         do jmru = 1,jmr_max-1

                 ip1 = ip(jnr,jmru)
           iu1 = iu(jnr,jmru)

           i_eq = i_eq + 1
           y_k(i_eq) = y(ip1)
           i_coun = i_coun + 1
           a_y12(i_coun) = 1.
           snr_y12(i_coun) = ip1
           rnr_y12(i_coun) = i_eq

           i_eq = i_eq + 1
           y_k(i_eq) = y(iu1)
           i_coun = i_coun + 1
           a_y12(i_coun) = -gamma2*mu_reg
           snr_y12(i_coun) = iu1-2
           rnr_y12(i_coun) = i_eq

          i_coun = i_coun + 1
          a_y12(i_coun) = 1.+2.*gamma2*mu_reg
          snr_y12(i_coun) = iu1
          rnr_y12(i_coun) = i_eq

          i_coun = i_coun + 1
          a_y12(i_coun) = -gamma2*mu_reg
          snr_y12(i_coun) = iu1+2
          rnr_y12(i_coun) = i_eq

           enddo
c-----j=N----------------------
          ip1 = ip(jnr,jmr_max)
                 i_eq = i_eq + 1
           y_k(i_eq) = y(ip1)
           i_coun = i_coun + 1
           a_y12(i_coun) = 1.
           snr_y12(i_coun) = ip1
           rnr_y12(i_coun) = i_eq


                i_eq = i_eq + 1
          iu11 = iu(jnr,jmr_max)
          y_k(i_eq) = y(iu11)

         i_coun = i_coun + 1
         a_y12(i_coun) = 1.
         snr_y12(i_coun) = iu11
         rnr_y12(i_coun) = i_eq
c---------------------j=N----------
          enddo
       n_y12=i_eq
       z_y12=i_coun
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
c--y12ma------------------------------------------
       call  y12ma(n_y12,z_y12,a_y12,snr_y12,nn_y12,
     #     rnr_y12,nn1_y12,pivot_y12,ha_y12,iha_y12,
     #     aflag_y12,iflag_y12,y_k,ifail_y12)
       if (ifail_y12.ne.0) then
!        write(*,*) '       error in y12ma (regularization)'
!        write(*,*) '            stop program'
!        pause
!        stop
         iErrorCode=12
         if (iErrorCode.NE.0) Return
       endif

         do i = 1,imax
         y(i) = y_k(i)
         enddo
        return
        end
c-------------------regularizat_asw------------
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

       subroutine step_lgd
c --step_lgd--------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
       dimension  y_k(10000)
c       integer*2  dummy
c-------------------------------------------------
       call control_linkbeg_linkend
       if (iErrorCode.NE.0) Return
c**************
cs       if (a_koef.lt.-0.5D+00)    then
cs        call  fon
cs       call  transp_coeff_lgd
cs        a_koef=0.D+00
cs       endif
       call   spline_coeff
c**************
       z_t=1.D+00
       if (tau.lt.0.D+00)    z_t=-1.D+00
c**************
       d_t=f_delta_t_lgd(t)
       t=t+d_t
c**************
       n_e=nlinks
       do n=1,n_e
        al_n=alenth(n)
        p_n=p_st(n)
        u_n=u_st(n)
        s_n=s_st(n)
        tet_n=teta_st(n)
        c_n=dsqrt(s_n/ro/tet_n)
        delta_xn=f_delta_x(n)
c**************
        jmax_n=linkjmax(n)
        do j_n=0,jmax_n
         x_jn=delta_xn*j_n
c**************
         do im=1,2
c*******
          if (im.eq.1) then
           m=linkbeg(n)
           z_n=-1.D+00
           a_n=(u_n+z_t*c_n)*d_t
           b_n=al_n
           xgr_n=0.D+00
          else
           m=linkend(n)
           z_n=1.D+00
           a_n=0.D+00
           b_n=al_n+(u_n-z_t*c_n)*d_t
           xgr_n=al_n
          endif
c*******
          z_tn=1.D+00
          if ((z_t*z_n).lt.0.D+00)    z_tn=-1.D+00
          a_rb1=u_n-z_tn*c_n
          a_rb2=d_t+(xgr_n-x_jn)/a_rb1
c*******
          km=nodedeg(m)
          do i_rb=1,km
           n_rb=nodelinks(m,i_rb)
           if (n_rb.eq.n)  then
            i_n=i_rb
            goto 1
           endif
          enddo
!            write(*,*) 'error in nodelinks,   m =',m
!            stop
         iErrorCode=13
         if (iErrorCode.NE.0) Return
  1       continue
c*******
          if ((a_n.le.x_jn).and.(x_jn.le.b_n))  then
c*******
           argum_n=x_jn-a_rb1*d_t
           do jn=1,jmax_n
            xjn=delta_xn*jn
            jnm1=jn-1
            xjnm1=delta_xn*jnm1
            if ((xjnm1.le.argum_n).and.(argum_n.le.xjn))  then
c--spline_interpol--------------------------
             ap_spl=y(ip(n,jn))-p_n
             au_spl=y(iu(n,jn))-u_n
             xmxj=argum_n-xjn
             xmxj2=xmxj*xmxj
             xmxj3=xmxj2*xmxj
             fi_n=ap_spl+bp_spl(n,jn)*xmxj+0.5D+00*cp_spl(n,jn)*xmxj2
     #            +dp_spl(n,jn)*xmxj3/6.D+00
             psi_n=au_spl+bu_spl(n,jn)*xmxj+0.5D+00*cu_spl(n,jn)*xmxj2
     #            +du_spl(n,jn)*xmxj3/6.D+00
c-----------------------spline_interpol-----
c--line_interpol--------------------------
c             p1=y(ip(n,jnm1))-p_n
c             u1=y(iu(n,jnm1))-u_n
c             p2=y(ip(n,jn))-p_n
c             u2=y(iu(n,jn))-u_n
c             x_sr=0.5D+00*(xjnm1+xjn)
c             if (x_sr.lt.argum_n) then
c              fi_n=p2
c              psi_n=u2
c             else
c              fi_n=p1
c              psi_n=u1
c             endif
c---------------------line_interpol-------
             goto 3
            endif
           enddo
!           write(*,*) 'error in argument for p_n, u_n'
!           stop
         iErrorCode=14
         if (iErrorCode.NE.0) Return
  3        continue
           f_rab=-z_tn/ro/c_n*fi_n+psi_n
c*******
          else
c*******
           f_rab=0.D+00
           do i=1,km
            n_i=nodelinks(m,i)
            mbeg_ni=linkbeg(n_i)
            if (mbeg_ni.eq.m)  then
             z_ni=-1.D+00
             xgr_ni=0.D+00
            else
             z_ni=1.D+00
             xgr_ni=alenth(n_i)
            endif
c*******
            z_tni=1.D+00
            if ((z_t*z_ni).lt.0.D+00)    z_tni=-1.D+00
c*******
            rk_ni_n=r_ktransp_u(m,i_n,i)
c*******
            p_ni=p_st(n_i)
            u_ni=u_st(n_i)
            s_ni=s_st(n_i)
            tet_ni=teta_st(n_i)
            c_ni=dsqrt(s_ni/ro/tet_ni)
            argum=xgr_ni-(u_ni+z_tni*c_ni)*a_rb2
c*******
            delta_xi=f_delta_x(n_i)
            jmax_i=linkjmax(n_i)
            do ji=1,jmax_i
             x_ji=delta_xi*ji
             jim1=ji-1
             x_jim1=delta_xi*jim1
             if ((x_jim1.le.argum).and.(argum.le.x_ji))  then
c--spline_interpol--------------------------
             ap_spl=y(ip(n_i,ji))-p_ni
             au_spl=y(iu(n_i,ji))-u_ni
             xmxj=argum-x_ji
             xmxj2=xmxj*xmxj
             xmxj3=xmxj2*xmxj
             fi_ni=ap_spl+bp_spl(n_i,ji)*xmxj+0.5D+00*cp_spl(n_i,ji)
     #              *xmxj2+dp_spl(n_i,ji)*xmxj3/6.D+00
             psi_ni=au_spl+bu_spl(n_i,ji)*xmxj+0.5D+00*cu_spl(n_i,ji)
     #              *xmxj2+du_spl(n_i,ji)*xmxj3/6.D+00
c-----------------------spline_interpol-----
c--line_interpol--------------------------
c              p1=y(ip(n_i,jim1))-p_ni
c              u1=y(iu(n_i,jim1))-u_ni
c              p2=y(ip(n_i,ji))-p_ni
c              u2=y(iu(n_i,ji))-u_ni
c              x_sr=0.5D+00*(x_jim1+x_ji)
c              if (x_sr.lt.argum) then
c               fi_ni=p2
c               psi_ni=u2
c              else
c               fi_ni=p1
c               psi_ni=u1
c              endif
c---------------------line_interpol-------
              goto 2
             endif
            enddo
!            write(*,*) 'error in argument for p_ni, u_ni'
!            stop
         iErrorCode=15
         if (iErrorCode.NE.0) Return
  2         continue
c*******
            f_i=rk_ni_n*(z_tni/ro/c_ni*fi_ni+psi_ni)
            f_rab=f_rab+f_i
           enddo
c*******
          endif
c-----gr.node--------------------------------------------
          if (nodetype(m).eq.0)  then
c*******
           f_gr=0.D+00
c*******
           if ((nodeprizn(m).eq.2).or.(nodeprizn(m).eq.7)) then
            t_gr=t+(xgr_n-x_jn)/a_rb1
            t_old=t
            t=t_gr
            q_rb=qp_node(m)
            t=t_old
            f_gr=-2.D+00*z_tn/ro/c_n*(q_rb-p_n)
           endif
c*******
c*******
           if ((nodeprizn(m).eq.1).or.(nodeprizn(m).eq.6)) then
            t_gr=t+(xgr_n-x_jn)/a_rb1
            t_old=t
            t=t_gr
            q_rb=qp_node(m)
            t=t_old
            z_q=1.D+00
            if (q_rb.lt.0.D+00)    z_q=-1.D+00
            f_gr=2.D+00/s_n/(1.D+00-z_tn*u_n/c_n)*(q_rb-z_q*s_n*u_n)
           endif
c*******
           f_rab=f_rab+f_gr
          endif
c---------------------------------------------gr.node----
          if (z_tn.gt.0.D+00)  then
           f_m=f_rab
          else
           f_p=f_rab
          endif
c*******
         enddo
c**************
         y_k(ip(n,j_n))=0.5D+00*ro*c_n*(f_p-f_m)+p_n
         y_k(iu(n,j_n))=0.5D+00*(f_p+f_m)+u_n
        enddo
c**************
       enddo
c**************
       do i=1,imax
        y(i)=y_k(i)
       enddo
c -------------------------------------step_lgd---
       return
       end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
      subroutine nach_data(i_sosyd)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
c      include 'flib.fd'

      open(15,FILE='temp_p.dat')
      open(16,FILE='temp_u.dat')
      open(17,FILE='temp_d.dat')

      do j=0,linkjmax(i_sosyd)
      i_pj=ip(i_sosyd,j)
      i_uj=iu(i_sosyd,j)
      write(15,*) pm*y(i_pj)
      write(16,*) um*y(i_uj)
      enddo

      p_n=p_st(i_sosyd)
      u_n=u_st(i_sosyd)
      s_n=s_st(i_sosyd)
      tet_n=teta_st(i_sosyd)
      c_n=dsqrt(s_n/ro/tet_n)
      write(17,*) um/tm*f_delta_x(i_sosyd)
      write(17,*) um*um/pm*ro*1330.0
      write(17,*) um*c_n
      write(17,*) pm*p_n
      write(17,*) um*u_n
      close (15)
      close(16)
      close(17)

      i_result=runqq('n_data',' ')

      open(15,FILE='temp_p.dat')
      open(16,FILE='temp_u.dat')

      do j=0,linkjmax(i_sosyd)
      i_pj=ip(i_sosyd,j)
      i_uj=iu(i_sosyd,j)
      read(15,*) y(i_pj)
      y(i_pj)=y(i_pj)/pm
      read(16,*) y(i_uj)
      y(i_uj)=y(i_uj)/um
      enddo

      close(15)
      close(16)

      i_result=delfilesqq('temp_p.dat')
      i_result=delfilesqq('temp_u.dat')
      i_result=delfilesqq('temp_d.dat')

      end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       function  f_delta_t_lgd(time)
c--delta_t_lgd(t)---------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       t_rab=1000000000.D+00
       n_e=nlinks
       do n=1,n_e
        al_n=alenth(n)
        u_n=u_st(n)
        s_n=s_st(n)
        tet_n=teta_st(n)
        c_n=dsqrt(s_n/ro/tet_n)
        t_rab1=al_n/(c_n+u_n)
        if (t_rab1.lt.t_rab)    t_rab=t_rab1
        t_rab2=al_n/(c_n-u_n)
        if (t_rab2.lt.t_rab)    t_rab=t_rab2
       enddo
       f_delta_t_lgd=t_rab*tau

c-------------------------------delta_t_lgd(t)----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       subroutine   fon
c--fon------------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       n_e=nlinks
       do n=1,n_e
        p_n=y(ip(n,0))
        p_st(n)=p_n
        u_st(n)=y(iu(n,0))
        s_st(n)=s(p_n,n)
        teta_st(n)=ds_dp(p_n,n)
       enddo

c---------------------------------------fon-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       subroutine   spline_coeff
c--spline_coeff------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
       dimension  a_prog(200), bp_prog(200), bu_prog(200)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       n_e=nlinks
       do n=1,n_e
        jmax_n=linkjmax(n)
        jmaxm1=jmax_n-1
        h=f_delta_x(n)
c---cp_spl, cu_spl--------------------------------
c---progonka--------------------------------------
        a_prog(1)=0.D+00
        bp_prog(1)=0.D+00
        bu_prog(1)=0.D+00
        do  j=1,jmaxm1
         jp1=j+1
         rb1=4.D+00+a_prog(j)
         a_prog(jp1)=-1.D+00/rb1
         p1=y(ip(n,j-1))
         p2=y(ip(n,j))
         p3=y(ip(n,jp1))
         fj_p=6.D+00/h/h*(p1-2.D+00*p2+p3)
         bp_prog(jp1)=-(bp_prog(j)+fj_p)/rb1
         u1=y(iu(n,j-1))
         u2=y(iu(n,j))
         u3=y(iu(n,jp1))
         fj_u=6.D+00/h/h*(u1-2.D+00*u2+u3)
         bu_prog(jp1)=-(bu_prog(j)+fj_u)/rb1
        enddo
        cp_spl(n,jmax_n)=0.D+00
        cu_spl(n,jmax_n)=0.D+00
        do  j=0,jmaxm1
         j1=jmaxm1-j
         j1p1=j1+1
         cp_spl(n,j1)=a_prog(j1p1)*cp_spl(n,j1p1)+bp_prog(j1p1)
         cu_spl(n,j1)=a_prog(j1p1)*cu_spl(n,j1p1)+bu_prog(j1p1)
        enddo
c-----------------------------------progonka------
c-----------------------------cp_spl, cu_spl------
c----dp_spl, du_spl, bp_spl, bu_spl---------------
        do  j=1,jmax_n
         jm1=j-1
         dp_spl(n,j)=(cp_spl(n,j)-cp_spl(n,jm1))/h
         du_spl(n,j)=(cu_spl(n,j)-cu_spl(n,jm1))/h
         bp_spl(n,j)=0.5D+00*h*cp_spl(n,j)-h*h/6.D+00*dp_spl(n,j)+
     #             (y(ip(n,j))-y(ip(n,jm1)))/h
         bu_spl(n,j)=0.5D+00*h*cu_spl(n,j)-h*h/6.D+00*du_spl(n,j)+
     #             (y(iu(n,j))-y(iu(n,jm1)))/h
        enddo
c--------------dp_spl, du_spl, bp_spl, bu_spl-----
       enddo
c---------------------------------spline_coeff-----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       subroutine invariant(j,n,z,i_eq,i_av,rnorma,a_y12,snr_y12,
     #     rnr_y12,delta_y,y_k)
c--invariant-------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c**************
      real*8 a_y12(420000),delta_y(30000),y_k(30000)
      integer*4 snr_y12(420000),rnr_y12(420000)

c**************
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c**************
       ds_dp_nol=0.00000000000001
       eps_pr=0.000000000000001
c**************
       if (j.eq.0) then
        j_dnp1=1
        j_dn=0
        z1=1.
       else
        j_dnp1=j-1
        j_dn=j
        z1=-1.
       endif
c**************
       i_pdn=ip(n,j_dn)
       i_udn=iu(n,j_dn)
       i_pdnp1=ip(n,j_dnp1)
       i_udnp1=iu(n,j_dnp1)
       i_pnp1=ip(n,j)
       i_unp1=iu(n,j)
c**************
       p_n=y(i_pdn)
       u_n=y(i_udn)
       s_n=s(p_n,n)
c**************
       pd_np1=y_k(i_pdnp1)
       ud_np1=y_k(i_udnp1)
       sd_np1=s(pd_np1,n)
       dsd_np1=ds_dp(pd_np1,n)
c**************
       p_np1=y_k(i_pnp1)
       u_np1=y_k(i_unp1)
       s_np1=s(p_np1,n)
       ds_np1=ds_dp(p_np1,n)
c**************
       c_np1=dsqrt(s_np1/ro/(ds_np1+ds_dp_nol))
       u=u_np1+z*c_np1
       delta_x=f_delta_x(n)
       w=delta_t*u/(delta_t*u-z1*delta_x)
c**************
       p_z=p_n+(pd_np1-p_n)*w
       u_z=u_n+(ud_np1-u_n)*w
       s_z=s_n+(sd_np1-s_n)*w
       ds_z=ds_dp(p_z,n)
c**************
       s_sgn=1.D+00
       s_sgn=dsign(s_sgn,s_np1-s_z)
       sqrt_snp1=dsqrt(s_np1)
       sqrt_sz=dsqrt(s_z)
c**************
       rb1=2.D+00*dsqrt(2.D+00/(ds_np1+ds_z+eps_pr)
     #     /ro)*(sqrt_snp1-sqrt_sz)
cf---
       rb2=z*(u_np1-u_z)
c---Fmp---------------------------
       pi_const=3.1415926535897932
       f_np1=8.D+00*pi_const*rnu/re*u_np1*s_np1**alfa*
     #       dabs(u_n)**(betta-1.D+00)
       f_n=8.D+00*pi_const*rnu/re*u_n*s_n**alfa*
     #       dabs(u_n)**(betta-1.D+00)
       ud_n=y(i_udnp1)
       fd_np1=8.D+00*pi_const*rnu/re*ud_np1*sd_np1**alfa*
     #       dabs(ud_n)**(betta-1.D+00)
       f_z=f_n+(fd_np1-f_n)*w
       f_k=0.5D+00*(f_np1+f_z)
       w_f=w*delta_x/u
       rb3=f_k*w_f
c-------------------------Fmp-----
c---Fg----------------------------
       rb4=-g*dcos(cosz(n))*w_f
       f_h=rb1+rb2+rb3+rb4
c--------------------------Fg-----
c++++++++++++++++++++++
       if (ds_np1.le.0.00000001) then
        if (j.eq.0) then
         f_h=u_np1-u_n+delta_t/ro/delta_x*(-p_np1+pd_np1)
     #       +delta_t*(8.D+00*pi_const*rnu/re*u_np1*s_np1**alfa*
     #       dabs(u_n)**(betta-1.D+00)-g*dcos(cosz(n)))
        else
         f_h=u_np1-u_n+delta_t/ro/delta_x*(p_np1-pd_np1)
     #       +delta_t*(8.D+00*pi_const*rnu/re*u_np1*s_np1**alfa*
     #       dabs(u_n)**(betta-1.D+00)-g*dcos(cosz(n)))
        endif
       endif
c++++++++++++++++++++++
c**************
       i_eq=i_eq+1
       delta_y(i_eq)=-f_h
       rb_n=dabs(f_h)
       if (rb_n.gt.rnorma)  rnorma=rb_n
c**************
       p_sgn=1.D+00
       p_sgn=dsign(p_sgn,p_np1-p_z)
       rb2=dsqrt(2.D+00/(ds_np1+ds_z+eps_pr))
       rb3=dsqrt(ro)
       afh_pnp1=ds_np1*dsqrt(1.D+00/s_np1)*rb2/rb3
       afh_unp1=z
       afh_pdnp1=-w*dsd_np1*dsqrt(1.D+00/s_z)*rb2/rb3
       afh_udnp1=-z*w
c++++++++++++++++++++++
       if (ds_np1.le.0.00000001) then
        if (j.eq.0) then
         afh_pnp1=-delta_t/ro/delta_x
         afh_unp1=1.D+00
         afh_pdnp1=delta_t/ro/delta_x
         afh_udnp1=0.D+00
        else
         afh_pnp1=delta_t/ro/delta_x
         afh_unp1=1.D+00
         afh_pdnp1=-delta_t/ro/delta_x
         afh_udnp1=0.D+00
        endif
       endif
c++++++++++++++++++++++
c**************
       i_av=i_av+1
       a_y12(i_av)=afh_pnp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pnp1
c**************
       i_av=i_av+1
       a_y12(i_av)=afh_unp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_unp1
c**************
       i_av=i_av+1
       a_y12(i_av)=afh_pdnp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_pdnp1
c**************
       i_av=i_av+1
       a_y12(i_av)=afh_udnp1
       rnr_y12(i_av)=i_eq
       snr_y12(i_av)=i_udnp1
c----------------------------------invariant----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function qp_node(mnode)
c-- qp_node -------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       include 'flib.fd'
c       include 'fgraph.fd'
c**************
       n_t=nodetype(mnode)
       i_kluch=nodeprizn(mnode)
c**************
c--gr.node---------------------------------------
       if (n_t.eq.0) then
c-- q(t) -------------------------------------
       if (i_kluch.eq.1) then
        f_q1=q_bot(mnode)
        f_q2=q_top(mnode)
        f_t1=arg_1(mnode)
        f_t2=arg_2(mnode)
        f_tau=dmod(t,f_t2)
c**************
        if ((f_t1.eq.0.).or.(f_t2.eq.0.)) then
         f_r1=1.
        endif
        if (f_t1.gt.f_t2) then
         f_r2=1.
        endif
        if ((f_r1.eq.1.).or.(f_r2.eq.1.)) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
         iErrorCode=16
         if (iErrorCode.NE.0) Return
        endif
c**************
        if (f_tau.le.f_t1) then
         f_su=f_q2-(f_q2-f_q1)/f_t1/f_t1*(f_tau-f_t1)*(f_tau-f_t1)
c         f_su=f_q1-9.*(f_q2-fq1)/f_t1/f_t1*f_tau*f_tau/4.
c     #        +3.*(f_q2-f_q1)/f_t1*f_tau
         isys=1
        else
         f_su=f_q1
         isys=0
        endif
        qp_node=f_su
       endif
c----------------------------------- q(t) ----
c-- p(t) -------------------------------------
       if (i_kluch.eq.2) then
        f_p1=p_bot(mnode)
        f_p2=p_top(mnode)
        f_t1=arg_1(mnode)
        f_t2=arg_2(mnode)
        f_tau=dmod(t,f_t2)
c**************
        if ((f_t1.eq.0.).or.(f_t2.eq.0.)) then
         f_r1=1.
        endif
        if (f_t1.ge.f_t2) then
         f_r2=1.
        endif
        if ((f_r1.eq.1.).or.(f_r2.eq.1.)) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
         iErrorCode=17
         if (iErrorCode.NE.0) Return
        endif
c**************
        if (f_tau.le.f_t1) then
         f_p=f_p2-(f_p2-f_p1)/f_t1/f_t1*(f_tau-f_t1)*(f_tau-f_t1)
         isys=1
        else
         f_p=f_p1+(f_p2-f_p1)/(f_t1-f_t2)/(f_t1-f_t2)*
     #       (f_tau-f_t2)*(f_tau-f_t2)
         isys=0
        endif
        qp_node=f_p
       endif
c----------------------------------- p(t) ----
c-- kidney------------------------------------
       if (i_kluch.eq.5) then
       f_q=q_bot(mnode)
       f_p=p_bot(mnode)
       qp_node=f_q*exp((p_kidney-f_p)*pm)
       endif
c-----------------------------------kidney----
c-- q_heart -------------------------------------
       if (i_kluch.eq.6) then
c**************
        if (isys.eq.1) then
          f_su=v_yy*(4.*t_cur-3.*t_cur*t_cur/t_sis)/(t_sis*t_sis)
        else
         f_su=0.
        endif
        qp_node=f_su
       endif
c----------------------------------- q_heart ----
c-- p_heart -------------------------------------
       if (i_kluch.eq.7) then
        f_p1=p_bot(mnode)
        f_p2=p_top(mnode)
        f_t1=arg_1(mnode)
        f_t2=arg_2(mnode)
        f_tau=dmod(t,f_t2)
c**************
        if ((f_t1.eq.0.).or.(f_t2.eq.0.)) then
         f_r1=1.
        endif
        if (f_t1.ge.f_t2) then
         f_r2=1.
        endif
        if ((f_r1.eq.1.).or.(f_r2.eq.1.)) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
         iErrorCode=18
         if (iErrorCode.NE.0) Return
        endif
c**************
        if (f_tau.le.f_t1) then
         f_p=f_p2-(f_p2-f_p1)/f_t1/f_t1*(f_tau-f_t1)*(f_tau-f_t1)
         isys=1
        else
         f_p=f_p1+(f_p2-f_p1)/(f_t1-f_t2)/(f_t1-f_t2)*
     #       (f_tau-f_t2)*(f_tau-f_t2)
         isys=0
        endif
        qp_node=f_p
       endif
c----------------------------------- p_heart ----
c---------------------------------------
       if ((i_kluch.eq.3).or.(i_kluch.eq.4)) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
         iErrorCode=19
         if (iErrorCode.NE.0) Return
        endif
c---------------------------------------
       endif
c----------------------------------gr.node----
c---vetvl.-----------------------------------
       if (n_t.eq.1) then
c-- q(t) -------------------------------------
       if ((i_kluch.eq.1).or.(i_kluch.eq.0)) then
       qp_node=-q_bot(mnode)
       endif
c----------------------------------- q(t) ----
      k_m=nodedeg(mnode)
      if ((k_m.gt.2).and.(q_bot(mnode).ne.0)) then
!         write(*,*) 'error in qp_node'
!        write(*,*) 'node=',mnode
!         pause
!         stop
         iErrorCode=20
         if (iErrorCode.NE.0) Return
      endif
c**************
C 23/01/2012 because of swith            if (i_kluch.gt.1) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
c         iErrorCode=21
c         if (iErrorCode.NE.0) Return
c       endif
c**************
       endif
c----------------------------------vetvl.----
c---tkan.-----------------------------------
       if (n_t.eq.2) then
c-- q(t) -------------------------------------
        if ((i_kluch.eq.1).or.(i_kluch.eq.0)) then
         qp_node=-q_bot(mnode)
        endif
c----------------------------------- q(t) ----
c-- q(p) -------------------------------------
        if (i_kluch.eq.5) then
         qp_node=0.
        endif
c----------------------------------- q(p) ----
c**************
C 23/01/2012 because of swith        if ((i_kluch.gt.1).and.(i_kluch.ne.5)) then
!         write(*,*) 'error in qp_node'
!         write(*,*) 'node=',mnode
!         pause
!         stop
c         iErrorCode=22
c         if (iErrorCode.NE.0) Return
c        endif
c**************
       endif
c----------------------------------tkan.----
c---------------------------------- qp_node ----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       function v_sistem()
c-- v_sistem -------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       v_sis=0.D+00
       ng=nlinks
       do n=1,ng
        delta_x=f_delta_x(n)
        jmax=linkjmax(n)
        do j=1,jmax
         i_pj=ip(n,j)
         i_pjm1=ip(n,j-1)
         pj=y(i_pj)
         pjm1=y(i_pjm1)
         sj=s(pj,n)
         sjm1=s(pjm1,n)
         v_sis=v_sis+0.5D+00*(sj+sjm1)*delta_x
        enddo
       enddo
       v_sgc=v_sis*sm*xm
       v_sistem=v_sgc
c---------------------------------- v_sistem ----
       return
       end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       function c_sistem(l)
c-- c_sistem -------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       c_sis=0.D+00
       ng=nlinks
       do n=1,ng
        delta_x=f_delta_x(n)
        jmax=linkjmax(n)
        do j=1,jmax
         i_pj=ip(n,j)
         i_pjm1=ip(n,j-1)
         pj=y(i_pj)
         pjm1=y(i_pjm1)
         sj=s(pj,n)
         sjm1=s(pjm1,n)
         c_sis=c_sis+0.5D+00*c(i_con(l,n,j))*(sj+sjm1)*delta_x
        enddo
       enddo
       c_sgc=c_sis*sm
       c_sistem=c_sgc
c---------------------------------- v_sistem ----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function v_link (itype)
c-- v_link -------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'

       v_sis=0.D+00
       ng=nlinks
       do n=1,ng
        if(itype.eq.linktype(n)) then
         delta_x=f_delta_x(n)
         jmax=linkjmax(n)
         do j=1,jmax
          i_pj=ip(n,j)
          i_pjm1=ip(n,j-1)
          pj=y(i_pj)
          pjm1=y(i_pjm1)
          sj=s(pj,n)
          sjm1=s(pjm1,n)
          v_sis=v_sis+0.5D+00*(sj+sjm1)*delta_x
         enddo
        endif
       enddo
       v_link=v_sis*sm*xm
c---------------------------------- v_link ----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       function  su(n,j)
c--su(x,t)------------------------------------------
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
          i_pj=ip(n,j)
          pj=y(i_pj)
          i_uj=iu(n,j)
          uj=y(i_uj)
          sj=s(pj,n)
         su=sj*uj*sm*um
c---------------------------------- su(x,t)--------
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       subroutine transp_coeff_lgd
c--transp_coeff_lgd---------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c**************
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c**************
       open(unit=1,file='k_refl_l.dat',status='unknown')
       open(unit=2,file='k_tran_l.dat',status='unknown')
c--------------
       iz_t=1
       if (tau.lt.0.D+00)   iz_t=-1
c--------------
       ng=nlinks
       do 1 n=1,ng
c=1===============================================
        write(2,'(5x,8hN link =,i3)')  n
c--------------
          p_m=p_st(n)
          u_m=u_st(n)
          s_m=s_st(n)
          ds_m=teta_st(n)
          c_m=dsqrt(s_m/ro/(ds_m+0.000000000001))
c--------------
        m_b=linkbeg(n)
        m_e=linkend(n)
        do 2 i_m=1,2
c=2=============================================
c--------------
         if (i_m.eq.1) then
          m=m_b
         else
          m=m_e
         endif
c--------------
         if (nodetype(m).eq.0) then
c--gr.node---------------------------
          n_l=nodelinks(m,1)
c--------------
          if (i_m.eq.1) then
           i_z=-1
          else
           i_z=1
          endif
c--------------
          i_kl=nodeprizn(m)
c--------------
          if ((i_kl.eq.1).or.(i_kl.eq.6)) then
           r_kapa=(iz_t*i_z*u_m+c_m)/(c_m-iz_t*i_z*u_m)
          endif
c--------------
          if ((i_kl.eq.2).or.(i_kl.eq.7)) then
           r_kapa=-1.D+00
          endif
c--------------
          if (i_kl.eq.3) then
           r_kapa=-1.D+00
          endif
c--------------
          if (i_kl.eq.4) then
           r_kapa=(c_m-iz_t*i_z*u_m)/(iz_t*i_z*u_m+c_m)
          endif
c--------------
          if (i_kl.eq.5) then
!           write(*,*) 'error in qp_node'
!           write(*,*) 'node=',m
!           pause
!           stop
         iErrorCode=23
         if (iErrorCode.NE.0) Return
          endif
c--------------
          r_ktransp_p(m,1,1)=r_kapa
          r_ktransp_u(m,1,1)=-r_kapa
          write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n_l,r_ktransp_u(m,1,1),r_ktransp_p(m,1,1)
c-------------------------gr.node----
         else
c--inter.node------------------------
c--kd(m)=0------------
          if ((nodetype(m).eq.2).and.(f_kd(m).lt.1.D-10))  then
           do i_l=1,2
            n_l=nodelinks(m,i_l)
            if (n_l.eq.n) then
             r_kapa=-1.D+00
             r_ktransp_u(m,i_n,i_l)=r_kapa
             r_ktransp_p(m,i_n,i_l)=-iz_t*r_kapa
            else
             r_ktransp_u(m,i_n,i_l)=0.D+00
             r_ktransp_p(m,i_n,i_l)=0.D+00
            endif
            write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n,r_ktransp_u(m,i_n,i_l),r_ktransp_p(m,i_n,i_l)
           enddo
           goto 3
          endif
c-----------kd(m)=0---
          k_m=nodedeg(m)
          znam=0.D+00
          do i_l=1,k_m
           n_l=nodelinks(m,i_l)
c--------------
           mb_nl=linkbeg(n_l)
           if (mb_nl.eq.m) then
            iz_l=-1
           else
            iz_l=1
           endif
c--------------
           iz_tl=1
           if ((iz_t*iz_l).lt.0)    iz_tl=-1
c--------------
           p_l=p_st(n_l)
           u_l=u_st(n_l)
           s_l=s_st(n_l)
           ds_l=teta_st(n_l)
           c_l=dsqrt(s_l/ro/(ds_l+0.000000000001))
           rm_l=u_l/c_l
c--------------
           if (nodetype(m).eq.1) then
            a_l=1.D+00
            b_l=ip_bernoulli*ro*u_l
           endif
c--------------
           if (nodetype(m).eq.2) then
            if (n_l.eq.n) then
             a_l=iz_l*u_l*ds_l-f_kd(m)
             b_l=iz_l*s_l
            else
             a_l=-f_kd(m)
             b_l=0.D+00
            endif
           endif
c--------------
           znam=znam+s_l*(iz_tl-rm_l)/(iz_tl*a_l*c_l*ro-b_l)
           if (n_l.eq.n) then
            rab1=iz_tl*a_l*c_l*ro-b_l
            rb1=(iz_tl*a_l*c_l*ro+b_l)/rab1
            rab2=a_l*c_l*ro-b_l*rm_l
            rb2=2.D+00*s_l*rab2/rab1/rab1
            iz_n=iz_l
            c_n=c_l
            i_n=i_l
           endif
          enddo
c--------------
          r_kapa=rb1-rb2/znam
c--------------
          do i_l=1,k_m
           n_l=nodelinks(m,i_l)
c--------------
           mb_nl=linkbeg(n_l)
           if (mb_nl.eq.m) then
            iz_l=-1
           else
            iz_l=1
           endif
c--------------
           iz_tl=1
           if ((iz_t*iz_l).lt.0)    iz_tl=-1
c--------------
           p_l=p_st(n_l)
           u_l=u_st(n_l)
           s_l=s_st(n_l)
           ds_l=teta_st(n_l)
           c_l=dsqrt(s_l/ro/(ds_l+0.000000000001))
           rm_l=u_l/c_l
c--------------
           if (nodetype(m).eq.1) then
            a_l=1.D+00
            b_l=ip_bernoulli*ro*u_l
           endif
c--------------
           if (nodetype(m).eq.2) then
            a_l=-f_kd(m)
            b_l=0.D+00
           endif
c--------------
           if (n_l.ne.n) then
            rb3=2.D+00*s_l*(a_l*c_l*ro-rm_l*b_l)/
     #          (iz_tl*a_l*c_l*ro-b_l)
            rb4=-rb3/znam/rab1
            r_ktransp_u(m,i_n,i_l)=rb4
            r_ktransp_p(m,i_n,i_l)=-rb4*iz_n*c_n/iz_l/c_l
           else
            r_ktransp_u(m,i_n,i_l)=r_kapa
            r_ktransp_p(m,i_n,i_l)=-r_kapa
           endif
            write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n,r_ktransp_u(m,i_n,i_l),r_ktransp_p(m,i_n,i_l)
          enddo
c--------------
 3       continue
c----------------------inter.node----
         endif
c--------------
         if (i_m.eq.1) then
          rez_kapa_b=r_kapa
         else
          rez_kapa_e=r_kapa
         endif
c==========================================2====
 2      continue
c--------------
        rez_kapa=rez_kapa_b*rez_kapa_e
c--------------
        r_kintensif(n)=rez_kapa
        write(1,'(1x,8hN link =,i3,3x,3hk =,e12.6)')
     #        n,r_kintensif(n)
c============================================1====
 1     continue
c--------------
       close(unit=2)
       close(unit=1)
c------------------------------transp_coeff_lgd----
       return
       end


c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


       subroutine transp_coeff
c--transp_coeff-------------------------------------
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c**************
c       parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c**************
       open(unit=1,file='k_refl.dat',status='unknown')
       open(unit=2,file='k_tran.dat',status='unknown')
c--------------
       ng=nlinks
       do 1 n=1,ng
c=1===============================================
        write(2,'(5x,8hN link =,i3)')  n
c--------------
        m_b=linkbeg(n)
        m_e=linkend(n)
        do 2 i_m=1,2
c=2=============================================
c--------------
         if (i_m.eq.1) then
          m=m_b
          i_p=ip(n,0)
          i_u=iu(n,0)
         else
          m=m_e
          i_p=ip(n,linkjmax(n))
          i_u=iu(n,linkjmax(n))
         endif
c--------------
          p_m=y(i_p)
          u_m=y(i_u)
          s_m=s(p_m,n)
          ds_m=ds_dp(p_m,n)
          c_m=dsqrt(s_m/ro/(ds_m+0.000000000001))
c--------------
         if (nodetype(m).eq.0) then
c--gr.node---------------------------
          n_l=nodelinks(m,1)
c--------------
          if (i_m.eq.1) then
           i_z=-1
          else
           i_z=1
          endif
c--------------
          i_kl=nodeprizn(m)
c--------------
          if ((i_kl.eq.1).or.(i_kl.eq.6)) then
           r_kapa=(i_z*u_m+c_m)/(c_m-i_z*u_m)
          endif
c--------------
          if ((i_kl.eq.2).or.(i_kl.eq.7)) then
           r_kapa=-1.D+00
          endif
c--------------
          if (i_kl.eq.3) then
           r_kapa=-1.D+00
          endif
c--------------
          if (i_kl.eq.4) then
           r_kapa=(c_m-i_z*u_m)/(i_z*u_m+c_m)
          endif
c--------------
          if (i_kl.eq.5) then
!           write(*,*) 'error in qp_node'
!           write(*,*) 'node=',m
!           pause
!           stop
         iErrorCode=24
         if (iErrorCode.NE.0) Return
          endif
c--------------
          r_ktransp_p(m,1,1)=r_kapa
          r_ktransp_u(m,1,1)=-r_kapa
          write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n_l,r_ktransp_u(m,1,1),r_ktransp_p(m,1,1)
c-------------------------gr.node----
         else
c--inter.node------------------------
c--kd(m)=0------------
          if ((nodetype(m).eq.2).and.(f_kd(m).lt.1.D-10))  then
           do i_l=1,2
            n_l=nodelinks(m,i_l)
            if (n_l.eq.n) then
             r_kapa=-1.D+00
             r_ktransp_u(m,i_n,i_l)=r_kapa
             r_ktransp_p(m,i_n,i_l)=-r_kapa
            else
             r_ktransp_u(m,i_n,i_l)=0.D+00
             r_ktransp_p(m,i_n,i_l)=0.D+00
            endif
            write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n,r_ktransp_u(m,i_n,i_l),r_ktransp_p(m,i_n,i_l)
           enddo
           goto 3
          endif
c-----------kd(m)=0---
          k_m=nodedeg(m)
          znam=0.D+00
          do i_l=1,k_m
           n_l=nodelinks(m,i_l)
c--------------
           mb_nl=linkbeg(n_l)
           if (mb_nl.eq.m) then
            j_l=0
            iz_l=-1
           else
            j_l=linkjmax(n_l)
            iz_l=1
           endif
c--------------
           i_p=ip(n_l,j_l)
           i_u=iu(n_l,j_l)
           p_l=y(i_p)
           u_l=y(i_u)
           s_l=s(p_l,n_l)
           ds_l=ds_dp(p_l,n_l)
           c_l=dsqrt(s_l/ro/(ds_l+0.000000000001))
           rm_l=u_l/c_l
c--------------
           if (nodetype(m).eq.1) then
            a_l=1.D+00
            b_l=ip_bernoulli*ro*u_l
           endif
c--------------
           if (nodetype(m).eq.2) then
            if (n_l.eq.n) then
             a_l=iz_l*u_l*ds_l-f_kd(m)
             b_l=iz_l*s_l
            else
             a_l=-f_kd(m)
             b_l=0.D+00
            endif
           endif
c--------------
           znam=znam+s_l*(iz_l-rm_l)/(iz_l*a_l*c_l*ro-b_l)
           if (n_l.eq.n) then
            rab1=iz_l*a_l*c_l*ro-b_l
            rb1=(iz_l*a_l*c_l*ro+b_l)/rab1
            rab2=a_l*c_l*ro-b_l*rm_l
            rb2=2.D+00*s_l*rab2/rab1/rab1
            iz_n=iz_l
            c_n=c_l
            i_n=i_l
           endif
          enddo
c--------------
          r_kapa=rb1-rb2/znam
c--------------
          do i_l=1,k_m
           n_l=nodelinks(m,i_l)
c--------------
           mb_nl=linkbeg(n_l)
           if (mb_nl.eq.m) then
            j_l=0
            iz_l=-1
           else
            j_l=linkjmax(n_l)
            iz_l=1
           endif
c--------------
           i_p=ip(n_l,j_l)
           i_u=iu(n_l,j_l)
           p_l=y(i_p)
           u_l=y(i_u)
           s_l=s(p_l,n_l)
           ds_l=ds_dp(p_l,n_l)
           c_l=dsqrt(s_l/ro/(ds_l+0.000000000001))
           rm_l=u_l/c_l
c--------------
           if (nodetype(m).eq.1) then
            a_l=1.D+00
            b_l=ip_bernoulli*ro*u_l
           endif
c--------------
           if (nodetype(m).eq.2) then
            a_l=-f_kd(m)
            b_l=0.D+00
           endif
c--------------
           if (n_l.ne.n) then
            rb3=2.D+00*s_l*(a_l*c_l*ro-rm_l*b_l)/
     #          (iz_l*a_l*c_l*ro-b_l)
            rb4=-rb3/znam/rab1
            r_ktransp_u(m,i_n,i_l)=rb4
            r_ktransp_p(m,i_n,i_l)=-rb4*iz_n*c_n/iz_l/c_l
           else
            r_ktransp_u(m,i_n,i_l)=r_kapa
            r_ktransp_p(m,i_n,i_l)=-r_kapa
           endif
            write(2,'(1x,2hk(,i3,3h-->,i3,3h) =,e12.6,5x,e12.6)')
     #        n_l,n,r_ktransp_u(m,i_n,i_l),r_ktransp_p(m,i_n,i_l)
          enddo
 3       continue
c----------------------inter.node----
         endif
c--------------
         if (i_m.eq.1) then
          rez_kapa_b=r_kapa
         else
          rez_kapa_e=r_kapa
         endif
c==========================================2====
 2      continue
c--------------
        rez_kapa=rez_kapa_b*rez_kapa_e
c--------------
        r_kintensif(n)=rez_kapa
        write(1,'(1x,8hN link =,i3,3x,3hk =,e12.6)')
     #        n,r_kintensif(n)
c============================================1====
 1     continue
c--------------
       close(unit=2)
       close(unit=1)
c----------------------------------transp_coeff----
       return
       end
c&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
