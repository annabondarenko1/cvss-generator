c=============================================================
c      subroutine graff(fm,nj,ib,ibc,ig,xl,yl,xr,yr,fmn,fmx,wgrid,
c     * ch15 )
c      subroutine limf(fm,nj,fmn,fmx)
c      subroutine limf0(fm,nj,fmn,fmx)
c      subroutine helpmenu(txt,ntxt,xwb,yhb,ltxt )
c=============================================================
      subroutine graphcur11(namefile,nsloev)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
c 17/05 11
c      character*10 filename,filenamein,filenameout,filenameg,namefile


c     logical     lrun
c      integer*2   i_hr1,i_hr2,i_min1,i_min2,i_sec1,i_sec2,
c     #            i_dsec1,i_dsec2

!! 13/05       lrun=.true.        !! пауза или счет

555    continue  !! return from LGD nach_data(i_sosyd)



c------------- BEGIN OF TIME SYCLE----------------
c   17/05 11        do isloev= 1, nsloev   !!
        delta_t=f_delta_t(t)
!! 13/05      if(lrun) then
        call change_type_node  !! 23.01.2012 - change of node tipe

         t=t+delta_t
C         write(*,*) t
         isys1=isys2
c--kidney------------------------------------------------
          if(ik_exists.gt.0) then
          if((isys.eq.1).and.(isys_pr.eq.0))  nperiod1=nperiod1-1
          if((isys.eq.1).and.(isys_pr.eq.0).and.(nperiod1.eq.0)) then
            p_kidney=sum_p/icounter
            icounter=0
            sum_p=0.
            nperiod1=nperiod
          endif
          sum_p=sum_p+y(ip_kid1)
          icounter=icounter+1
          isys_pr=isys
         endif
c-----------------------------------------------kidney---

c----------------- call step - CDS
         if(i_method.eq.1) then
!         write(*,*) t
           call step
           if(i_constat.eq.1) call step_cons
         endif
c----------------- call step - ASW
         if(i_method.eq.2) then
           call stepasw
           if(i_constat.eq.1) call step_cons
         endif
c----------------- call step - LGD
         if(i_method.eq.3) then
c***************
           call gettim(i_hr1,i_min1,i_sec1,i_dsec1)
           i_t1=i_dsec1+100*(i_sec1+60*i_min1+3600*i_hr1)
           call step_lgd
           if(i_constat.eq.1) call step_cons
cs         call sleepqq(100)
 100       call gettim(i_hr2,i_min2,i_sec2,i_dsec2)
           i_t2=i_dsec2+100*(i_sec2+60*i_min2+3600*i_hr2)
           i_t2mt1=i_t2-i_t1
           if (i_t2mt1.lt.10)  goto 100
c***************
         endif
c---------if heart exists--------------------------------
         if(ih_exists.eq.1) then
           u_aort=y(iu(l_zhel,j_zhel))
           s_aort=s(y(ip(l_zhel,j_zhel)),l_zhel)
           su_aort=u_aort*s_aort*iz_aorta

           u_venus=y(iu(l_pred,j_pred))
           s_venus=s(y(ip(l_pred,j_pred)),l_pred)
           su_venus=u_venus*s_venus*iz_venus

           t_cur=t_cur+delta_t
           v_heart=v_heart-(su_aort-su_venus)*delta_t
!           if(i_volwrite) then
!             write(10,123) t,v_heart*sm*xm,t_sis_t*tm,t_dias_t*tm,
!     +       y(ip(1,3))*pm,vvsys
!123          format(e12.6,2x,5(2x,e14.8))
!           endif
           if(v_heart.le.v_min) t_sis_t=t_cur
           if(v_heart.ge.v_max) t_dias_t=t_cur
           if(t_cur.ge.t_dias_t) then						!! 11/05/2026 исправлено с gt.t_dias (ошибка при была при V_heart>Vmax)
              t_cur=t_cur-t_dias_t							!! 11/05/2026 исправлено с t_dias
              t_sis_t=t_sis
              t_dias_t=t_dias
           endif
           if(t_cur.lt.t_sis) isys=1.
           if((t_cur.ge.t_sis_t).and.(t_cur.lt.t_dias_t)) isys=0.

         endif
c-----------------------------------------if heart exists

         isys2=isys

  !! 13/15     endif                             ! end lrun !

  !! 17/05 11    enddo   !! end lsloev
      return
      end
c-------------------------------------------------------------------
c 23.01.2012
       subroutine change_type_node
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c      parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
c       node j with nodeprizn=12 is a switch
c       in sistola it is node type 2 with DIFF=from nodes
c       in diastola  is is node type 1
       do j=0,mnodes
          if ((nodetype(j).eq.1).or.(nodetype(j).eq.2)) then
              if (nodeprizn(j).eq.12) then

                  if(nodedeg(j).gt.2) iErrorCode=121
                  if (iErrorCode.NE.0) Return

                  if (isys.eq.1) then
                     nodetype(j)=2
                     diffus(j)=0.
                     else
                     nodetype(j)=1
                  endif
              endif

          endif
       enddo
       return
       end

