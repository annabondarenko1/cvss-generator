C     cvss_run: расчёт одной модели CVSS без графической оболочки.
C
C     Использование:
C       cvss_run.exe model.dat sites.txt signals.csv heart.csv
C                    numsteps dt mode every skip
C
C     model.dat   - текстовая модель (готовит python -m cvssgen)
C     sites.txt   - точки записи: первая строка N, затем N строк
C                   "номер_сосуда номер_точки"
C     signals.csv - time,link,dot,p,u,s,q для каждой точки записи
C     heart.csv   - фазы и объём сердца на каждом шаге
C     numsteps    - число шагов
C     dt          - шаг по времени (TauRazm), например 0.02
C     mode        - 1: продолжить сохранённое состояние, 0: с нуля
C     every       - писать каждый every-й шаг
C     skip        - не писать первые skip шагов
C
C     Ядро CVSS (CVSSMain.for и др.) не меняется, программа только
C     вызывает его процедуры так же, как оболочка CVSSCtrl.
      program cvssrun
      implicit real*8(a-h,o-z),integer*4(i-n)
      include 'common1.f'
      parameter(maxsit=4000)
      real*8 p0(nmax),u0(nmax)
      integer sites(maxsit),idots(maxsit)
      character*512 infile,sitfile,output,diag,buf
      call getarg(1,infile)
      call getarg(2,sitfile)
      call getarg(3,output)
      call getarg(4,diag)
      call getarg(5,buf)
      read(buf,*) numsteps
      call getarg(6,buf)
      read(buf,*) TauRazm
      call getarg(7,buf)
      read(buf,*) mode
      call getarg(8,buf)
      read(buf,*) mevery
      call getarg(9,buf)
      read(buf,*) mskip
      if(mevery.lt.1) mevery=1
      open(12,file=sitfile,status='old')
      read(12,*) nsit
      if(nsit.gt.maxsit) then
       print *,'ERROR too many sites',nsit
       stop 2
      endif
      do il=1,nsit
       read(12,*) sites(il),idots(il)
      enddo
      close(12)
      call initrazmer
      open(11,file=infile,status='old')
      read(11,*) mnodes,nlinks
      nodetype(0)=-1
      do j=1,mnodes
       read(11,*) nodetype(j),diffus(j),nodeprizn(j),
     + q_top(j),q_bot(j),p_top(j),p_bot(j),
     + arg_1(j),arg_2(j),arg_3(j),arg_4(j),arg_5(j),
     + arg_6(j),arg_7(j),arg_8(j),arg_9(j)
      enddo
      do j=1,nlinks
       read(11,*) linkbeg(j),linkend(j),linktype(j),linktypeav(j),
     + linkjmax(j),p0(j),u0(j),qinit(j),sinit(j),alenth(j),
     + cosz(j),smin(j),smax(j),pmin(j),pmax(j),akap_min(j),
     + akap_max(j),linkid(j)
      enddo
      do il=1,nsit
       if(sites(il).lt.1.or.sites(il).gt.nlinks) then
        print *,'ERROR bad vessel',sites(il)
        stop 2
       endif
       if(idots(il).lt.0.or.idots(il).gt.linkjmax(sites(il))) then
        print *,'ERROR bad point',sites(il),idots(il)
        stop 2
       endif
      enddo
      call afterinit
      call exerazmer
      read(11,*) t0,v0,phase0,pk0
      do j=1,nlinks
       do k=0,linkjmax(j)
        read(11,*) uu,pp
        call setlinkdotpu(j,k,pp,uu)
       enddo
      enddo
      close(11)
      t=t0
      v_init=v0
      t_cur=phase0
      p_kidney=pk0
      call preparesteps(1)
      if(mode.ne.1) then
       do j=1,nlinks
        call initlinkpu(j,p0(j),u0(j))
       enddo
       t=0.d0
       v_init=0.d0
       t_cur=0.d0
       p_kidney=0.d0
       call preparesteps(0)
      endif
      imetricson=0
      open(81,file=output,status='replace')
      open(82,file=diag,status='replace')
      write(81,'(A)')'time,link,dot,p,u,s,q'
      write(82,'(A)')'time,sys_before,sys_after,phase_before,'
     + //'phase_after,V_before,V_after,outflow,inflow,'
     + //'systole_end,cycle_end,error'
      do j=1,numsteps
       vbefore=v_heart
       tbefore=t_cur
       ibefore=isys
       call makestep
       if(j.gt.mskip.and.mod(j-mskip,mevery).eq.0) then
        qa=y(iu(l_zhel,j_zhel))*s(y(ip(l_zhel,j_zhel)),l_zhel)
     +     *iz_aorta*um*sm
        qv=y(iu(l_pred,j_pred))*s(y(ip(l_pred,j_pred)),l_pred)
     +     *iz_venus*um*sm
        do il=1,nsit
         iv=sites(il)
         mid=idots(il)
         pc=y(ip(iv,mid))*pm
         uc=y(iu(iv,mid))*um
         sc=s(y(ip(iv,mid)),iv)*sm
         write(81,900) t*tm,iv,mid,pc,uc,sc,uc*sc
        enddo
        write(82,901) t*tm,ibefore,isys,tbefore*tm,t_cur*tm,
     +   vbefore*sm*xm,v_heart*sm*xm,qa,qv,t_sis_t*tm,
     +   t_dias_t*tm,iErrorCode
       endif
       if(iErrorCode.ne.0) then
        print *,'ERROR',iErrorCode,t*tm
        close(81)
        close(82)
        stop 1
       endif
      enddo
      close(81)
      close(82)
      print *,'OK',numsteps
  900 format(ES16.8E3,',',I8,',',I8,',',ES16.8E3,',',ES16.8E3,
     + ',',ES16.8E3,',',ES16.8E3)
  901 format(ES23.13E3,',',I3,',',I3,8(',',ES23.13E3),',',I6)
      end
