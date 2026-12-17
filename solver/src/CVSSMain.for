C*********************************
C** Версия для CVSSCtrl 2._._._ **
C** от 14.11.2022               **
C*********************************  

C*********************************************************************
C Перечень объектов интерфейсного модуля CVSSMain
C*********************************************************************
C Block Data Defaults
C Function ilinksPtr()
C Function inodesPtr()
C Function igridPtr()
C Function idata1Ptr()
C Function iyyPtr()
C Function iparamPtr()
C Function idispPtr()
C Function ifilenamePtr()
C Function itoolsPtr()
C Function itr_coeffPtr()
C Function ilgdPtr()
C Function isplinePtr()
C Function iconc_comPtr()
C Function iheartPtr()
C Function ikidneyPtr()
C Function iErrorsPtr()
C Function iInit2RazmPtr()
C Function GetU(iLink,iDot)
C Function GetP(iLink,iDot)
C Function GetS(iLink,iDot)
C Function GetQ(iLink,iDot)
C ---> Добавление: Function GetCon(iLink,iDot,iCon)
C Function GetTime()
C Subroutine AfterInit()
C Subroutine InitLinkPU(iLink,PInit,UInit)
C ---> Добавление: Subroutine InitLinkCon(iLink,iCon,ConInit)
C Subroutine SetLinkDotPU(iLink,iDot,PVal,UVal)
C ---> Добавление: Subroutine SetLinkDotCon(iLink,iDot,iCon,ConVal)
C Subroutine InitRazmer()
C Subroutine ExeRazmerInit2()
C Subroutine ExeRazmer()
C Subroutine InitStatFlux()
C Subroutine MakeStep()
C---------------------------------------------------------------------
C Не экспортируются
C---------------------------------------------------------------------
C function nomdot(n,j)
C function ip(n,j)
C function iu(n,j)
C---------------------------------------------------------------------
C Оставлены для отладки
C---------------------------------------------------------------------
C subroutine output (name)
C subroutine writeinit2
C subroutine writedat (nmfile)
C subroutine readyk(name)
C subroutine writegraph(nmfile)
C subroutine writelinks(nmfile)
C subroutine writenodes(nmfile)
C*********************************************************************


C*********************************************************************
C Важные коментарии 
C*********************************************************************
C Пример экспорта функции
C  Function GetU(iLink,iDot)
C  !DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::getu
C означает:
C  STDCALL стандартное соглашение о передаче параметров
C  REFERENCE все параметры передаются по ссылке
C  DLLEXPORT::getu функция экспортируется в DLL под именем getu 
C  !DEC$... размещается с начала строки 
C---------------------------------------------------------------------
C В Delphi соответственно:
C  function GetU(var Link,Dot:TCVSSInteger):TCVSSReal;
C  stdcall; external 'CVSSMain.dll' name 'getu';
C Экспортируемые процедуры и функции объявляются с именами
C в нижнем регистре (см.'getu') !!!
C---------------------------------------------------------------------
C Для символьных параметров необходимо дополнительное описание:
C  Subroutine Output (Name)
C  !DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::output
C  Character*12 Name
C  !DEC$ ATTRIBUTES REFERENCE::Name
C Тогда в Delphi корректно описание
C  procedure Output(FileName:PChar);
C  stdcall; external 'CVSSMain.dll' name 'output';
C*********************************************************************


C*********************************************************************
      Block Data Defaults
       implicit real*8 (a-h,o-z), integer*4 (i-n)
       include'common1.f'
C---------------------------------------------------------------------
C Значения по умолчанию для данных из бывших
C файлов Init2, heart, razmer.
C Параметры  *Razm считаются размерными и подлежат
C последующему обезразмериванию наряду с прочими данными графа
C---------------------------------------------------------------------
       Data tm,um,pm /1.0,10.0,100.0/
       Data TauRazm /1.0E-2/
       Data RnuRazm /4.0E-2/
       Data re /1.0/
       Data betta,alfa /1.0,-1.0/
       Data RoRazm /1.0/
       Data t /0.0/
       Data sigma1,sigma2,sigma3,sigma4 /1.0,1.0,1.0,1.0/
       Data epsilon_newton /1E-4/
       Data ip_bernoulli /0/
       Data a_koef,b_koef,c_koef /0.0,0.0,0.0/
       Data teta_S /2.0/
       Data alambda1,alambda2,alambda3,alambda4 /0.0,0.0,0.0,0.0/
       Data GRazm /0.0/
       Data max_n_iter /100/
       Data d_koef /0.0/
       Data sgc /1.0/
       Data a_muln,a_lambln /1.0E-2,0.0/
       Data iv_type /2/
       Data i_method,i_continue /1,0/
       Data i_constat /0/
       Data i_stat /3/
       Data t_cur /0.0/
       Data lcon /1/
       Data iMetricsOn /1/
       Data iMetricsLink /1/
       Data iMetricsDot /-1/
       Data iMetricsUnit /77/
       Data iMetricsOpened /0/
       Data iMetricsRun /0/
      End

C********************************************************************
C********************************************************************
      Function ilinksPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ilinksptr
      Common /links/ FirstVar
C---------------------------------------------------------------------
C Эта и полседующие функции экспортируются в DLL
C и используются для получения адресов начала соответствующих 
C Common блоков после загрузки DLL в память 
C---------------------------------------------------------------------
      ilinksPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function inodesPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::inodesptr
      Common /nodes/ FirstVar
      inodesPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function igridPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::igridptr
      Common /grid/ FirstVar
      igridPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function idata1Ptr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::idata1ptr
      Common /data1/ FirstVar
      idata1Ptr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iyyPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::iyyptr
      Common /yy/ FirstVar
      iyyPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iparamPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::iparamptr
      Common /param/ FirstVar
      iparamPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function idispPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::idispptr
      Common /disp/ FirstVar
      idispPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function ifilenamePtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ifilenameptr
      Common /filename/ FirstVar
      ifilenamePtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function itoolsPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::itoolsptr
      Common /tools/ FirstVar
      itoolsPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function itr_coeffPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::itr_coeffptr
      Common /tr_coeff/ FirstVar
      itr_coeffPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function ilgdPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ilgdptr
      Common /lgd/ FirstVar
      ilgdPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function isplinePtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::isplineptr
      Common /spline/ FirstVar
      isplinePtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iconc_comPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::iconc_comptr
      Common /conc_com/ FirstVar
      iconc_comPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iheartPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::iheartptr
      Common /heart/ FirstVar
      iheartPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function ikidneyPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ikidneyptr
      Common /kidney/ FirstVar
      ikidneyPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function ipodgotforstepPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ipodgotforstepptr
      Common /podgotforstep/ FirstVar
      ipodgotforstepPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function ilgdforstepPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ilgdforstepptr
      Common /lgdforstep/ FirstVar
      ilgdforstepPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iErrorsPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::ierrorsptr
      Common /Errors/ FirstVar
      iErrorsPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function iInit2RazmPtr
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::iinit2razmptr
      Common /Init2Razm/ FirstVar
      iInit2RazmPtr=Loc(FirstVar)
      Return
      End
C********************************************************************


C********************************************************************
      Function GetU(iLink,iDot)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::getu
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает размерное U в узле iDot сосуда iLink
C---------------------------------------------------------------------
      GetU=Y(LinkSeg(iLink)+2*iDot+2)*um
      Return
      End
C********************************************************************


C********************************************************************
      Function GetP(iLink,iDot)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::getp
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает размерное P в узле iDot сосуда iLink
C---------------------------------------------------------------------
      GetP=Y(LinkSeg(iLink)+2*iDot+1)*pm
      Return
      End
C********************************************************************


C********************************************************************
      Function GetS(iLink,iDot)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::gets
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает размерное S в узле iDot сосуда iLink
C---------------------------------------------------------------------
      GetS=S(Y(LinkSeg(iLink)+2*iDot+1),iLink)*sm
      Return
      End
C********************************************************************


C********************************************************************
      Function GetQ(iLink,iDot)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::getq
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает размерное Q в узле iDot сосуда iLink
C---------------------------------------------------------------------
      Utmp=Y(LinkSeg(iLink)+2*iDot+2)*um
      Stmp=S(Y(LinkSeg(iLink)+2*iDot+1),iLink)*sm
      GetQ=Utmp*Stmp
      Return
      End
C********************************************************************


C********************************************************************
      Function GetCon(iLink,iDot,iCon)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::getcon
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает концентрацию с номером iCon в узле iDot сосуда iLink
C---------------------------------------------------------------------
      GetCon=c(i_con(iCon,iLink,iDot))
      Return
      End
C********************************************************************


C********************************************************************
      Function GetTime()
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::gettime
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Возвращает размерное время
C---------------------------------------------------------------------
      GetTime=t*tm
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine AfterInit
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::afterinit
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Подготовка вспомогательных данных после инициализации
C первичных данных графа (не связано с обезразмериванием)
C---------------------------------------------------------------------
C Установка индексов сегментов данных сосудов в массиве y(k)
C---------------------------------------------------------------------
      do j=1,nlinks
       if(j.eq.1) then
        linkseg(1)=0
        idotseg(1)=0
       else
        idotseg(j)=idotseg(j-1)+linkjmax(j-1)+1
        linkseg(j)=linkseg(j-1)+2*linkjmax(j-1)+2
       endif
      enddo
      imax=linkseg(nlinks)+2*linkjmax(nlinks)+2
      maxj=0
      do j=1,nlinks
       maxj=maxj+linkjmax(j)+1
      enddo
C---------------------------------------------------------------------
C Установка массивов кратностей узлов и номеров исходящих ребер
C---------------------------------------------------------------------
      do k=0,mnodes
      nodedeg(k)=0
       do j=1,nlinks
        if( linkbeg(j).eq.k) then
         nodedeg(k)=nodedeg(k)+1
         nodelinks(k, nodedeg(k))=j
        endif
        if(linkend(j).eq.k) then
         nodedeg(k)=nodedeg(k)+1
         nodelinks(k, nodedeg(k))=j
        endif
       enddo
      enddo
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine InitLinkPU(iLink,PInit,UInit)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::initlinkpu
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Инициализация P и U ребра iLink постоянными размерными значениями
C PInit,UInit с их обезразмериванием 
C---------------------------------------------------------------------
      do i=0,linkjmax(iLink)
       y(ip(iLink,i))= PInit/pm
       y(iu(iLink,i))= UInit/um
      enddo
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine InitLinkCon(iLink,iCon,ConInit)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::initlinkcon
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Инициализация концентрации с номером iCon ребра iLink постоянным
C значением ConInit
C---------------------------------------------------------------------
      do i=0,linkjmax(iLink)
       c(i_con(iCon,iLink,i))= ConInit
      enddo
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine SetLinkDotPU(iLink,iDot,PVal,UVal)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::setlinkdotpu
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Установка P и U ребра iLink в узле iDot c обезразмериванием 
C---------------------------------------------------------------------
      y(ip(iLink,iDot))= PVal/pm
      y(iu(iLink,iDot))= UVal/um
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine SetLinkDotCon(iLink,iDot,iCon,ConVal)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::setlinkdotcon
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Установка значения ConVal концентрации с номером iCon в узле iDot 
C сосуда iLink
C---------------------------------------------------------------------
      c(i_con(iCon,iLink,iDot))= ConVal
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine InitRazmer()
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::initrazmer
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Инициализация размерных множителей.
C Вызывается однократно.
C---------------------------------------------------------------------
      xm=um*tm
      sm=xm*xm
      qm=sm*xm
      am=xm*xm/tm
      rom=1330.*pm/(um*um)
      bm=xm*xm/(tm*sm)
      cm=xm*xm/tm
      rnum=sm**(-alfa)/(tm*um**(betta-1))
      gm=um/tm
      dm=sm*um/pm
      disbm=1.
      resm=1.
      rnum=(um**(1.d+00-betta))/(tm*sm**alfa)
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine ExeRazmerInit2()
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::exerazmerinit2
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C При изменении размерных параметров бывшего Init 2
C без изменения данных графа необходимо произвести их
C обезразмеривание без повторного вызова ExeRazmer.
C---------------------------------------------------------------------
      rnu=RnuRazm/rnum
      ro=RoRazm/rom
      tau=TauRazm/tm
      g=GRazm/gm
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine ExeRazmer
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::exerazmer
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Обезразмеривание данных.
C---------------------------------------------------------------------
C Бывшие параметры Init2, подлежащие обезразмериванию
C обезразмерятся, даже если забыли вызвать ExeRazmerInit2
C---------------------------------------------------------------------
      rnu=RnuRazm/rnum
      ro=RoRazm/rom
      tau=TauRazm/tm
      g=GRazm/gm
C---------------------------------------------------------------------
      do j=0,mnodes
       diffus(j)=diffus(j)/dm
       if(nodetype(j).eq.0) then
        if(nodeprizn(j).ne.6) then
         q_top(j)=q_top(j)/qm
         q_bot(j)=q_bot(j)/qm
         p_top(j)=p_top(j)/pm
         p_bot(j)=p_bot(j)/pm
         arg_1(j)=arg_1(j)/tm
         arg_2(j)=arg_2(j)/tm
         arg_3(j)=arg_3(j)/tm
        endif
        if(nodeprizn(j).eq.6) then
         if(arg_4(j).gt.0.) then
          q_top(j)=q_top(j)/(sm*xm)
          q_bot(j)=q_bot(j)/(sm*xm)
          p_top(j)=p_top(j)/tm
          p_bot(j)=p_bot(j)/tm
          arg_1(j)=arg_1(j)/(sm*xm)
          arg_2(j)=arg_2(j)/(sm*xm)
         endif
         if(arg_4(j).lt.1.) then
          p_bot(j)=p_bot(j)/pm
         endif
        endif
       endif
       if(nodetype(j).ne.0) then
        q_bot(j)=q_bot(j)/qm
        q_top(j)=q_top(j)/qm
        p_bot(j)=p_bot(j)/pm
        p_top(j)=p_top(j)/pm
       endif
      enddo
      do j=1,nlinks
       alenth(j)=alenth(j)/xm
C---------------------------------------------------------------------
C Если массив y(k) заполняется до вызова данной процедуры,
C то данные должны быть размерными, в противном случае
C необходимо позаботится об обезразмеривании.
C---------------------------------------------------------------------
       y(ip(j,1))=y(ip(j,1))/pm
       y(iu(j,1))=y(iu(j,1))/um
C---------------------------------------------------------------------
       qinit(j)=qinit(j)/(sm*um)
       sinit(j)=sinit(j)/sm
       smin(j)=smin(j)/sm
       smax(j)=smax(j)/sm
       pmin(j)=pmin(j)/pm
       pmax(j)=pmax(j)/pm
      enddo
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine PrepareSteps(iContinue)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::preparesteps
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Prepare calculation.
C For a NEW calculation close the previous metrics file, but do not
C create a new CSV until the first real MakeStep is executed.
C This prevents empty metrics_XXX.csv files from consuming numbers.
C---------------------------------------------------------------------
      i_continue=iContinue
      if (i_continue.ne.0) i_continue=1

      if (iMetricsOn.ne.0) then
         if (iMetricsLink.lt.1 .or. iMetricsLink.gt.nlinks) then
            iMetricsLink=1
         endif

         if (iMetricsDot.lt.0 .or.
     +       iMetricsDot.gt.linkjmax(iMetricsLink)) then
            iMetricsDot=linkjmax(iMetricsLink)/2
         endif

         if (iContinue.eq.0) then
            if (iMetricsOpened.ne.0) then
               close(iMetricsUnit)
               iMetricsOpened=0
            endif
         endif
      endif

      call vidstep
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine InitStatFlux()
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::initstatflux
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      iErrorCode=0
C---------------------------------------------------------------------
C Запуск расчета стационара
C---------------------------------------------------------------------
      Call StatFlux()
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine MakeStep
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::makestep
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*32 metricsFile
C---------------------------------------------------------------------
C One time step + metrics logging.
C A numbered CSV is created only on the first REAL step of a new run.
C---------------------------------------------------------------------
      iErrorCode=0
      call graphcur11(0,1)

      if (iMetricsOn.ne.0) then
         if (iMetricsOpened.eq.0) then
            iMetricsRun=iMetricsRun+1
            write(metricsFile,901) iMetricsRun
            open(unit=iMetricsUnit,file=metricsFile,
     +           status='replace')
            write(iMetricsUnit,'(A)') 'time,link,dot,p,u,s,q'
            iMetricsOpened=1
         endif

         pCur=Y(LinkSeg(iMetricsLink)+2*iMetricsDot+1)*pm
         uCur=Y(LinkSeg(iMetricsLink)+2*iMetricsDot+2)*um
         sCur=S(Y(LinkSeg(iMetricsLink)+2*iMetricsDot+1),
     +        iMetricsLink)*sm
         qCur=uCur*sCur

         write(iMetricsUnit,900) t*tm,iMetricsLink,iMetricsDot,
     +        pCur,uCur,sCur,qCur
         flush(iMetricsUnit)
      endif

  900 format(ES16.8,',',I8,',',I8,',',ES16.8,',',ES16.8,
     + ',',ES16.8,',',ES16.8)
  901 format('metrics_',I3.3,'.csv')
      Return
      End
C********************************************************************


C********************************************************************
      Subroutine MakeStepDirect
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::makestepdirect
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
C---------------------------------------------------------------------
C Запуск одного шагa по времени напрямую
C---------------------------------------------------------------------
      iErrorCode=0
      delta_t=f_delta_t(t)
      t=t+delta_t
      call step()
      Return
      End
C********************************************************************


C********************************************************************
      function nomdot(n,j)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      nomdot=idotseg(n)+j+1
      return
      end
C********************************************************************


C********************************************************************
       function ip(n,j)
       implicit real*8 (a-h,o-z), integer*4 (i-n)
       include'common1.f'
       ip= linkseg(n) + 2*j + 1
       return
       end
C********************************************************************


C********************************************************************
       function iu(n,j)
       implicit real*8 (a-h,o-z), integer*4 (i-n)
       include'common1.f'
       iu= linkseg(n)+ 2*j + 2
       return
       end
C********************************************************************


C********************************************************************
      subroutine output (name)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::output
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12 name
!DEC$ ATTRIBUTES REFERENCE::name
      open(unit=2,file=name,status='unknown')
      write(2,1000)  t
      write(2,*) 'Давление p'
      do j=1,nlinks
       write(2,*) 'В сосуде ', j
       do i=0,linkjmax(j)
       write(2,1001) i, y(ip(j,i))
       enddo
      enddo
      write(2,*) 'Скорость u'
      do j=1,nlinks
       write(2,*) 'В сосуде ', j
       do i=0,linkjmax(j)
       write(2,1003) i, y(iu(j,i))
       enddo
      enddo
      write(2,*) 'Сечение s'
      do j=1,nlinks
       write(2,*) 'В сосуде ', j
       do i=0,linkjmax(j)
       write(2,1004) i, s ( y(ip(j,i)), j )
       enddo
      enddo
c     heart
      write(2,*) 'heart value'
      write(2,1005) v_heart
      write(2,*) 'time in systola'
      write(2,1005) t_cur
	write(2,*) 'p_kidney'
      write(2,1005) p_kidney

      close(unit=2)
 1000  format('Время расчета ', d14.8)
 1001  format(' p (',i4,' )= ',d14.8)
 1002  format(' w (',i4,' )= ',d14.8)
 1003  format(' u (',i4,' )= ',d14.8)
 1004  format(' s (',i4,' )= ',d14.8)
 1005  format(d14.8)
      return
      end
C********************************************************************


C********************************************************************
      subroutine writeinit2
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::writeinit2
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c     parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
      include'common1.f'
      character*12 nmfl
      nmfl='init2.dat'
      open(unit=1,file=nmfl,status='unknown')
      write(1,*) 'Tau'
      write(1,*) tau
      write(1,*) 'RNU'
      write(1,*) rnu
      write(1,*) 'Re'
      write(1,*) re
      write(1,*) 'Betta'
      write(1,*) betta
      write(1,*) 'Alfa'
      write(1,*) alfa
      write(1,*) 'RO'
      write(1,*) ro
      write(1,*) 'T'
      write(1,*) t
      write(1,*) 'Sigma1'
      write(1,*) sigma1
      write(1,*) 'Sigma2'
      write(1,*) sigma2
      write(1,*) 'Sigma3'
      write(1,*) sigma3
      write(1,*) 'Sigma4'
      write(1,*) sigma4
      write(1,*) 'EPSILON_NEWTON'
      write(1,*) epsilon_newton
      write(1,*) 'IP_BERNOULLI'
      write(1,*) ip_bernoulli
      write(1,*) 'A_koef'
      write(1,*) a_koef
      write(1,*) 'B_koef'
      write(1,*) b_koef
      write(1,*) 'C_koef'
      write(1,*) c_koef
      write(1,*) 'teta_s'
      write(1,*) teta_s
      write(1,*) 'Betta1 - coefficient'
      write(1,*) alambda1
      write(1,*) 'Betta2 - coefficient'
      write(1,*) alambda2
      write(1,*) 'Betta3 - coefficient'
      write(1,*) alambda3
      write(1,*) 'Betta4 - coefficient'
      write(1,*) alambda4
      write(1,*) 'Accelaration G'
      write(1,*) g
      write(1,*) 'Max number of iteration   max_n_iter'
      write(1,*) max_n_iter
      write(1,*) 'D_koef'
      write(1,*) d_koef
      write(1,*) 'sgc   '
      write(1,*) sgc
      write(1,*) 'a_miln'
      write(1,*) a_muln
      write(1,*) 'a_lambln'
      write(1,*) a_lambln
      close (unit=1)
      return
      end
C********************************************************************


C********************************************************************
      subroutine writedat (nmfile)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::writedat
      implicit real*8 (a-h,o-z), integer*4 (i-n)
      include'common1.f'
      character*12  nmfile
!DEC$ ATTRIBUTES REFERENCE::nmfile
      nmfgr='grp'//nmfile(4:6)//'.dat'
      nmfln='lnk'//nmfile(4:6)//'.dat'
      nmfnd='nod'//nmfile(4:6)//'.dat'

      call writegraph (nmfgr)
      call writelinks (nmfln)
      call writenodes (nmfnd)

      return
      end
C********************************************************************
      subroutine readyk(name)
!DEC$ ATTRIBUTES STDCALL,REFERENCE,DLLEXPORT::readyk
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c     parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
      include'common1.f'
      character*12 name
!DEC$ ATTRIBUTES REFERENCE::name
      character*4 ch4,ch41
      open(unit=2,file=name,status='unknown')
      read(2,1001) ch14,t
      read(2,*)
      do j=1,nlinks
       read(2,*)
       do i=0,linkjmax(j)
       read(2,1000) ch4,ii,ch41, y(ip(j,i))
       enddo
      enddo
      read(2,*)
      do j=1,nlinks
       read(2,*)
       do i=0,linkjmax(j)
       read(2,1000) ch4,ii,ch4, y(iu(j,i))
       enddo
      enddo
      read(2,*)
      do j=1,nlinks
       read(2,*)
       do i=0,linkjmax(j)
       read(2,*)
       enddo
      enddo
c     heart
      read(2,*)
      read(2,1005) v_init
      read(2,*)
      read(2,1005) t_cur
	read(2,*)
      read(2,1005) p_kidney
      close(unit=2)
      return
 1001  format(a14,d14.8)
 1000  format(a4,i4,a4,d14.8)
 1003  format(a20)
 1005  format(d14.8)
      end
C********************************************************************


C********************************************************************
       subroutine writegraph(nmfile)
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c      parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       character*12  nmfile
       open(unit=1,file=nmfile,status='unknown')
c     number of nodes = 0 : mnodes
      write(1,*) 'm - nodes quantity'
      write(1,*) mnodes
c     number of links = 1 : nlinks
      write(1,*) 'n - links quantity'
      write(1,*) nlinks
      maxdegr = 4
c     write nodetype, xnod, ynod
      write(1,*) 'nodes information'
      write(1,*) '    #  #type    #xnod      #ynod'
      do j=0,mnodes
      write(1,100) j,nodetype(j),xnod(j),ynod(j)
      enddo
c     write link information : linkbeg,linkend,linktype,xlink,ylink
      write(1,*) 'links information'
      write(1,*) '    #  #beg  #end   #type    #xlink      #ylink'
      do j=1,nlinks
       write(1,101) j,linkbeg(j),linkend(j),linktype(j),
     * xlink(j),ylink(j)
       enddo

      close(unit=1)
      return
100   format(i6,i5,2x,2(' ',e10.4))
101   format(3(i6),i4,2x,2(' ',e10.4))

      end
C********************************************************************


C********************************************************************
       subroutine writelinks(nmfile)
       implicit real*8 (a-h,o-z), integer*4 (i-n)
c      parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
       include'common1.f'
       character*12  nmfile
       open(unit=1,file=nmfile,status='unknown')

       write(1,'(a12)') nmfgr

      write(1,200)
      do j=1,nlinks
      write(1,100) j,linkjmax(j)
      enddo

      write(1,201)
      do j=1,nlinks
      write(1,101) j,y(ip(j,1)),y(iu(j,1)),qinit(j),sinit(j)
      enddo

      write(1,202)
      do j=1,nlinks
      write(1,102) j,alenth(j),cosz(j)
      enddo

      write(1,203)
      do j=1,nlinks
       write(1,103) j,smin(j),smax(j),pmin(j),pmax(j),
     * akap_min(j),akap_max(j)
      enddo


      close(unit=1)
      return
100   format(i6,1x,i5)
101   format(i6,4(1x,e10.4))
102   format(i6,6(1x,e10.4))
103   format(i6,6(1x,e10.4))
200   format(2x,'#',3x,1x,'grid')
201   format(2x,'#',3x,1x,'pinit',5x,1x,'uinit',5x,1x,'qinit',
     * 5x,1x,'sinit')
202   format(2x,'#',3x,1x,'lenth',5x,1x,'cosz',6x,1x,'viscosity',
     * 1x,1x,'resistance')
203   format(2x,'#',3x,1x,'smin ',5x,1x,'smax ',5x,
     *1x,'pmin ',5x,1x,'pmax ',5x,1x,'kapamin',3x,1x,'kapamax')
      end
C********************************************************************


C********************************************************************
      subroutine writenodes(nmfile)
      implicit real*8 (a-h,o-z), integer*4 (i-n)
c     parameter(nmax=100, mmax=100, maxdeg=5,mmaxj=1000,mmaxvar=10000)
      include'common1.f'
      character*12  nmfile

      open(unit=1,file=nmfile,status='unknown')

      write(1,'(a12)') nmfgr

      write(1,200)
      do j=0,mnodes
       write(1,100) j,nodetype(j),diffus(j)
      enddo

      write(1,201)
      do j=0,mnodes
       write(1,101) j,nodetype(j),nodeprizn(j),
     * q_top(j),q_bot(j),p_top(j),p_bot(j),
     * arg_1(j),arg_2(j),arg_3(j),arg_4(j),arg_5(j)
      enddo

      close(unit=1)
      return
100   format(i6,1x,i5,1x,e10.4)
101   format(i6,1x,i5,1x,i5,9(1x,e10.4))
200   format(2x,'#',3x,1x,'type',2x,1x,'diffusion')
201   format(2x,'#',3x,1x,'type',1x,1x,'prizn',
     *1x,'q_top',5x,1x,'q_bot',5x,
     *1x,'p_top',5x,1x,'p_bot',5x,
     *1x,'arg_1',5x,1x,'arg_2',5x,1x,'arg_3',5x,1x,'arg_4',5x,
     *1x,'arg_5')
      end
