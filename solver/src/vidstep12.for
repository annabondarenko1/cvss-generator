
      subroutine vidstep
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
c      character*10 filename,filenamein,filenameout,filenameg,namefile
c      logical     lrun
c      integer*2   i_hr1,i_hr2,i_min1,i_min2,i_sec1,i_sec2,
c     #            i_dsec1,i_dsec2

       lrun=.true.        !! пауза или счет

555   continue  !! return from LGD nach_data(i_sosyd)



c---- Podgotovka dly LGD --------------------------------------
      if(i_method.eq.3) then
          call fon
          call transp_coeff_lgd
          endif
c------------------------------------------  Podgotovka dly LGD
c----Podgotovka dly Heart--------------------------------------
c     if heart exists ?
      i_rab=0
      ih_exists=0
      do m=0,mnodes
          if ((nodetype(m).eq.0).and.(nodeprizn(m).eq.6) ) then
              if(arg_4(m).gt.0.) then
                 ih_exists=1
                 mzhel=m
                 i_rab=i_rab+1
              endif
              if(arg_4(m).lt.1.) then
                 ih_exists=1
                 mpred=m
                 i_rab=i_rab+1
              endif
          endif
      enddo
      if ((i_rab.ne.2).and.(ih_exists.eq.1)) then
!              write(*,*)'Error in number of heart nodes'
!              read(*,*)
              return
      endif
c                                     end  if heart exists ?
                v_min=q_bot(mzhel)
                v_max=q_top(mzhel)
                t_sis=p_bot(mzhel)
                t_dias=p_top(mzhel)
                if(i_continue.eq.0) then
                   v_init=arg_1(mzhel)
                   t_cur=0.
                endif
                v_yy=arg_2(mzhel)
                v_koef=arg_3(mzhel)

                t_sis_t=t_sis
                t_dias_t=t_dias

                v_heart=v_init

                l_zhel=nodelinks(mzhel,1)
                if(linkend(l_zhel).eq.mzhel) then
                  iz_aorta=-1
                  j_zhel=linkjmax(l_zhel)
                  else
                  iz_aorta=1
                  j_zhel=0
                endif

                l_pred=nodelinks(mpred,1)
                if(linkend(l_pred).eq.mpred) then
                  iz_venus=1
                  j_pred=linkjmax(l_pred)
                  else
                  iz_venus=-1
                  j_pred=0
                endif


c------------------------------------------Podgotovka dly Heart
c--Podgotovka dly Kidney-------------------------
!11      sum_p=0.
!      icounter=0
!      isys_pr = isys
!      do m=0,mnodes
!       n_type=nodetype(m)
!       i_priz=nodeprizn(m)
!       if((n_type.eq.0).and.(i_priz.eq.5)) then
!      p_kidney = p_bot(m)
!      n_kid=arg_5(m)
!      n_1=nodelinks(n_kid,1)
!      m_s=linkbeg(n_1)
!       if (n_kid.eq.m_s) then
!          ip_kid1=ip(n_1,0)
!       else
!          ip_kid1=ip(n_1,linkjmax(n_1))
!       endif
!       endif
!11      enddo
       sum_p=0.
      icounter=0
C???????????????????????????????????????????????????????????????????
C    isys=?
C???????????????????????????????????????????????????????????????????
      isys_pr = isys
      ik_exists=0
c*************
      do m=0,mnodes
       n_type=nodetype(m)
       i_priz=nodeprizn(m)
       if((n_type.eq.0).and.(i_priz.eq.5)) then
        ik_exists=1
        nperiod = arg_4(m)
        nperiod1 = nperiod +1
          if(i_continue.eq.0) then
          p_kidney = p_bot(m)
          endif
c**************
        m_kidney = m
        n_kidney1 = nodelinks(m_kidney,1)
        n_kidney2 = nodelinks(m_kidney,2)
        m_s1=linkbeg(n_kidney1)
        m_s2=linkbeg(n_kidney2)
        if(m_s1.eq.m_kidney) then
        iz_kidney1 = -1
        j_kidney1 = 0
        else
        iz_kidney1 = 1
        j_kidney1 = linkjmax(n_kidney1)
        endif
        if(m_s2.eq.m_kidney) then
        iz_kidney2 = -1
        j_kidney2 = 0
        else
        iz_kidney2 = 1
        j_kidney2 = linkjmax(n_kidney2)
        endif
        ip_kidney1=ip(n_kidney1,j_kidney1)
        iu_kidney1=iu(n_kidney1,j_kidney1)
        ip_kidney2=ip(n_kidney2,j_kidney2)
        iu_kidney2=iu(n_kidney2,j_kidney2)
c************
        n_kid=arg_5(m)
        n_1=nodelinks(n_kid,1)
        m_s=linkbeg(n_1)
         if (n_kid.eq.m_s) then
            ip_kid1=ip(n_1,0)
         else
            ip_kid1=ip(n_1,linkjmax(n_1))
         endif
       endif
      enddo
c------------------------------------------Podgotovka dly Kidney

      isys2=1

      return
      end
