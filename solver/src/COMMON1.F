C*********************************
C** Версия для CVSSCtrl 2._._._ **
C** от 14.11.2022               **
C*********************************  



C ---> Изменения: maxcon=5,jmaxcon=800000

      parameter(nmax=8000,mmax=8000,maxdeg=8,mmaxj=80000)
      parameter(mmaxvar=400000)
      parameter(maxcon=5,jmaxcon=800000)


C ---> Добавления: linkid(nmax),linktypeav(nmax)

      common /links/ nlinks,linkbeg(nmax),linkend(nmax),linkseg(nmax),
     + xlink(nmax),ylink(nmax),zlink(nmax),linktype(nmax),linkid(nmax),
     + linktypeav(nmax)


      common /nodes/ mnodes, nodedeg(0:mmax),nodelinks(0:mmax,maxdeg),
     + nodetype(0:mmax),xnod(0:mmax),ynod(0:mmax)


      common /grid/ maxj,linkjmax(nmax),idotseg(nmax),
     + delta_x, sigma1,sigma2,sigma3,sigma4,
     + epsilon_newton,a_koef,b_koef,c_koef,d_koef,teta_s,g,
     + max_n_iter,omega


      common /data1/ pmin(nmax),pmax(nmax),smin(nmax),smax(nmax),
     + qinit(nmax),sinit(nmax),akap_max(nmax),akap_min(nmax),
     + delta_t,rnu, re,betta,alfa,tau,t,ro,ip_bernoulli,
     + rkc_v,rkc_a,p00,u00,isys,
     + um,tm,pm,xm,sm,qm,am,rom,bm,cm,rnum,gm,dm,disbm,resm,ftrm,ftm


      common /yy/ imax, y(mmaxvar)


C ---> Добавления: arg_6(0:mmax),arg_7(0:mmax),arg_8(0:mmax),arg_9(0:mmax)

      common /param/  cosz(mmaxj ),alenth(nmax),diffus(0:mmax),
     + q_top(0:mmax),q_bot(0:mmax),p_top(0:mmax),p_bot(0:mmax),
     + arg_1(0:mmax),arg_2(0:mmax),arg_3(0:mmax),arg_4(0:mmax),
     + arg_5(0:mmax),nodeprizn(0:mmax),arg_6(0:mmax),arg_7(0:mmax),
     + arg_8(0:mmax),arg_9(0:mmax)

      common /disp/ alambda1,alambda2,alambda3,alambda4

      common /filename/ nmocn,nmheart,nminit,nmout,nmfgr,nmfln,nmfnd,
     + i_stat

      character*12 nmocn,nmheart,nminit,nmout,nmfgr,nmfln,nmfnd

      common /adapter/ xw,yh,pal(0:15)
      
      integer*2 xw,yh
       
      integer*4 pal

      common /tools/ i_method,i_continue

      common/tr_coeff/ r_ktransp_u(0:mmax,maxdeg,maxdeg),r_ktransp_p
     + (0:mmax,maxdeg,maxdeg),r_kintensif(nmax)

      common/lgd/  p_st(nmax),u_st(nmax),s_st(nmax),teta_st(nmax)

      common/spline/  bp_spl(nmax,200),bu_spl(nmax,200),
     + dp_spl(nmax,200),du_spl(nmax,200),cp_spl(nmax,0:200),
     + cu_spl(nmax,0:200)

C     concentration

      common/conc_com/ lcon,sgc,c(jmaxcon),cinit(maxcon,nmax),i_constat,
     + node_cprizn(0:mmax,maxcon),a_muln,a_lambln,
     + c_top(0:mmax,maxcon),c_bot(0:mmax,maxcon),
     + argc1(0:mmax,maxcon),argc2(0:mmax,maxcon)

C     heart

      common /heart/ v_heart,iv_type,t_cur,ih_exists,v_min,v_max,
     + t_sis,t_dias,v_init,v_yy,v_koef

C     kidney

      common /kidney/ p_kidney

C added for podgotovka dlya step 17/05 11

      common /lgdforstep/  i_hr1,i_hr2,i_min1,i_min2,i_sec1,i_sec2,
     + i_dsec1,i_dsec2

      integer*2   i_hr1,i_hr2,i_min1,i_min2,i_sec1,i_sec2,
     + i_dsec1,i_dsec2

      common /podgotforstep/  mzhel, mpred, l_zhel, iz_aorta,j_zhel,
     + l_pred,iz_venus,j_pred,isys2,icounter, sum_p,isys_pr,ik_exists,
     + ip_kid1, nperiod,nperiod1, t_sis_t,t_dias_t

C добавлен для обработки ошибок

      common /Errors/ iErrorCode

      common /metrics/ iMetricsOn,iMetricsLink,iMetricsDot,
     + iMetricsUnit,iMetricsOpened,iMetricsRun

C добавлен для единообразного обезразмеривания

      common /Init2Razm/ RnuRazm,RoRazm,TauRazm,GRazm
