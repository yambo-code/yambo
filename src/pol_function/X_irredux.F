!
! License-Identifier: GPL
!
! Copyright (C) 2013 The Yambo Team
!
! Authors (see AUTHORS file for details): AM DS AF FA
!
!> @callgraph
!> @callergraph
subroutine X_irredux(iq,what,X_par,Xen,Xk,Xw,X,Dip)
 !
 ! Non interacting Xo
 !
 ! OPENMP parallelism  (AF & FA)
 !   The current implementation is based on mutexes (locks).
 !   At the price of some replicated memory (Xo_res) it provides a much
 !   better omp scaling.
 !
 !   _NESTING introduces the nesting of scatterbamp parallel regions inside the
 !   outer region opened here (not working yet)
 !
 ! X terminator (BG kind) implemented (IM,AF)
 ! 
 use iso_c_binding, ONLY:c_f_pointer,c_loc
 use drivers,       ONLY:l_life
 use IO_m,          ONLY:io_RESPONSE,io_DIP
 use ALLOC,         ONLY:DIPOLE_ALLOC_global
 use pars,          ONLY:SP,cZERO,cONE,schlen,pi
 use wrapper,       ONLY:V_plus_alpha_V,vv_caxpy
 use LIVE_t,        ONLY:live_timing
 use com,           ONLY:msg
 use matrix,        ONLY:PAR_matrix
 use stderr,        ONLY:intc
 use wave_func,     ONLY:WF
 use parallel_m,    ONLY:PAR_COM_X_WORLD,PAR_COM_RL_INDEX,myid,PAR_COM_X_WORLD_RL_resolved,master_cpu
 use parallel_int,  ONLY:PP_redux_wait
 use openmp,        ONLY:OPENMP_update,n_threads_X,master_thread,OPENMP_set_threads,n_threads_X,&
&                        n_out_threads,n_inn_threads,OPENMP_locks_reset,n_threads_FFT
#if defined _OPENMP
 use openmp,        ONLY:OPENMP_compute_mutex,omp_locks
#endif
 use frequency,     ONLY:w_samp,bare_grid_N,coarse_grid_N,coarse_grid_Pt
 use interfaces,    ONLY:WF_load
 use electrons,     ONLY:levels
 use R_lattice,     ONLY:qindx_X,bz_samp,G_m_G,q_norm,idir,l_Dirac,Dirac_v_f
 use D_lattice,     ONLY:i_space_inv,alat
 use collision_el,  ONLY:elemental_collision,elemental_collision_free,elemental_collision_alloc
 use DIPOLES,       ONLY:DIPOLE_t
 use X_m,           ONLY:X_t,X_poles,X_Ein_poles,current_iq,X_poles_tab,X_nbuffx,&
&                        self_detect_E_range,X_FILL_UP_matrix_only,use_X_DbGd,&
&                        l_X_terminator,X_terminator_E,X_term_E,drude_n_states
#if defined _SC 
 use drivers,       ONLY:l_sc_run,l_eval_collisions
 use SC,            ONLY:it_now
#endif
 use gpu_m,         ONLY:have_gpu,have_openacc,have_ompgpu
 use devxlib,       ONLY:devxlib_memcpy_d2h,devxlib_memcpy_h2d,devxlib_xGEMM_gpu,devxlib_memset_d
 use timing_m,      ONLY:timing
#if defined _CUDAF
 use cudafor,       ONLY:c_devloc
#endif
 !
#include<dev_defs.h>
#include<y_memory.h>
 !
 type(PAR_matrix), target :: X_par
 type(levels)         :: Xen
 type(bz_samp)        :: Xk
 type(X_t)            :: X
 type(DIPOLE_t)       :: Dip
 type(w_samp)         :: Xw
 integer              :: iq
 character(*)         :: what
 !
 ! Work Space
 !
 character(schlen)    :: live_t_string
 integer              :: ig1,ig2,iw,n_poles,i_cg,i_bg,mutexid,ngrho,&
&                        X_rows1,X_rows2,X_cols1,X_cols2,X_nrows,io_err
 logical              :: force_bare_X_G,Drude_pole,skip_WF_load
 real(SP)             :: minmax_ehe(2,PAR_COM_X_WORLD%n_CPU),cutoff,lcut,Dirac_v_f_au
 complex(SP)          :: ctmp(1,1),X_Dirac

 complex(SP),allocatable, target DEV_ATTR :: Xo_res(:,:)
 complex(SP),allocatable DEV_ATTR :: work(:)
 complex(SP),pointer     DEV_ATTR :: X_par_p(:,:,:), Xo_p(:,:)
 integer              :: lwork,ntx
 !
 complex(SP), allocatable          :: GreenF(:)
 complex(SP), allocatable DEV_ATTR :: GreenF_d(:)
 complex(SP), allocatable          :: drude_GreenF(:)
 complex(SP)                       :: GreenF_iw
 !
 ! Xo_gemm buffers and blocks
 !
 complex(SP),allocatable DEV_ATTR :: rhotw_R(:,:),rhotw_C(:,:),G_buff(:,:),C_scal(:,:)
 integer, allocatable :: cg_off(:),blk_s(:),blk_e(:),blk_n(:)
 integer              :: nbuff,nbuff_C,n_tot,n_blk,i_blk,k_blk,n_chunk,i_chunk,chunk_size,&
&                        c1,c2,nc,ioff,nt,iv,X_ncols
 logical              :: l_RL,l_res
 integer, external    :: X_eh_setup
 !
 type(elemental_collision), target :: Xo_scatt

 !
 ! Defaults & Setups
 !===================
 YAMBO_ALLOC( GreenF, (Xw%n_freqs))
 YAMBO_ALLOC( drude_GreenF, (Xw%n_freqs))
#if defined _GPU
 YAMBO_ALLOC_GPU( DEV_VAR(GreenF), (Xw%n_freqs))
#endif
 GreenF = cZERO
 drude_GreenF = cZERO
 !
 X_rows1=X_par%rows(1)
 X_rows2=X_par%rows(2)
 X_nrows=X_par%rows(2)-X_par%rows(1)+1
 X_cols1=X_par%cols(1)
 X_cols2=X_par%cols(2)
 !
 !
 ! Logicals to use bare or Double Grid GF (no poles accumulation)
 !=======================================================
 force_bare_X_G=use_X_DbGd.or.allocated(Xen%W).or.allocated(Xen%GreenF)
 !
 skip_WF_load= (iq==1.and.X%ng==1)
 !
 ! Drude term  !DALV: this should be move to point ### for avoiding a shift of the frequency grid in FF real-axis GW calculations 
 !============
 !if (iq==1) call X_Drude(iq,Xen,Xk,Xw,X%Wd,drude_GreenF)
 !
 ! Dipoles
 !=========
 if (iq==1) then
   call DIPOLE_dimensions(Xen,Dip,X%ib,X%q0)
   call DIPOLE_IO(Xk,Xen,Dip,'read ',io_err,'X')
 endif
 !
 ! WF load
 !=========
 ngrho=X%ng
 if (l_X_terminator) ngrho=maxval(G_m_G)
 !
 if(.not.skip_WF_load) call WF_load(WF,ngrho,maxval(qindx_X(:,:,2)),X%ib,(/1,Xk%nibz/),title='-X')
 !
 call timing(what//' (procedure)',OPR='start')
 !
 ! Poles tabulation
 !==================
 if(l_X_terminator) then
   cutoff=minval(Xen%E(X%ib(2),:,:))
   X_term_E=cutoff+X_terminator_E
 endif
 !
 if (iq/=current_iq) then
   !
   n_poles=X_eh_setup(-iq,X,Xen,Xk,minmax_ehe(:,PAR_COM_X_WORLD%CPU_id+1))
   !
   if (n_poles==0) call warning(' [CPU '//trim(intc(myid))//'] has no poles')
   !
   YAMBO_ALLOC(X_poles_tab,(n_poles,4))
   !
   if (.not.force_bare_X_G) call FREQUENCIES_coarse_grid('X',X_poles,n_poles,X%cg_percentual,X_Ein_poles,l_X_terminator)
   if (     force_bare_X_G) call FREQUENCIES_coarse_grid('X',X_poles,n_poles,0._SP,(/0.0_SP/),.FALSE.)
   !
   minmax_ehe=0._SP
   !
   n_poles=X_eh_setup(iq,X,Xen,Xk,minmax_ehe(:,PAR_COM_X_WORLD%CPU_id+1))
   !
   YAMBO_FREE(X_poles)
   YAMBO_FREE(X_Ein_poles)
   !
   if (self_detect_E_range) then
     call PP_redux_wait(minmax_ehe,COMM=PAR_COM_X_WORLD%COMM)
     Xw%er(1)=minval(minmax_ehe(1,:))
     Xw%er(2)=maxval(minmax_ehe(2,:))
   endif
   !
   ! This call is needed as Xw%p is deallocated inside
   ! the q-loop of X_em1. But only when the EM1D is written or when it is not but we are not doing
   ! lifetimes calculations
   !
   if (io_RESPONSE.or.(.not.io_RESPONSE.and..not.l_life)) call FREQUENCIES_setup(Xw)
   !
 endif
 !
 !DALV: ### the call to X_drude should be moved here, after redefining the frequency grid
 if (iq==1) call X_Drude(iq,Xen,Xk,Xw,X%Wd,drude_GreenF)
 !
#if defined _ELPH
 !
 ! Green Functions must be all mapped to the Xw range so to be easily convoluted
 !
 if (allocated(Xen%GreenF).and.current_iq==0) call X_GreenF_remap(X%ib,Xen,Xw)
 !
#endif
 
 !
 ! AF: Despite one could exploit
 !
 ! Time-Rev is Spatial Inv to evaluate only half X
 ! if (X_FILL_UP_matrix_only.and.current_iq==0) write(*,*) '[X] Upper matrix triangle filled'
 !
 ! in the present version, the whole matrix is evaluated

 !
 ! omp settings and workspace
 !=================================
 !
 if (have_gpu) then
   n_threads_FFT=1
   n_threads_X=1
   call OPENMP_set_threads(n_threads_in=n_threads_X, use_nested=.false.)
 else
#if defined _OPENMP
   call OPENMP_set_threads(n_threads_in=n_threads_X, use_nested=.false.)
   n_threads_FFT=1
   if(n_threads_X>1) call OPENMP_locks_reset(INIT=.true.,nlocks=16)
#endif
 endif
 !
 ! Timing
 !========
 live_t_string=what//'@q['//trim(intc(iq))//'] '
 !
#if defined _SC 
 if (l_sc_run.and..not.l_eval_collisions) live_t_string=what//'@it['//trim(intc(it_now))//'] '
#endif
 !
 if (coarse_grid_N>=n_out_threads) call live_timing(trim(live_t_string),coarse_grid_N/n_out_threads)
 !
 X_par_p => DEV_VAR(X_par%blc)
 !
 ! Xo_gemm setup
 !===============
 ! X(:,:,iw) = sum_poles R(:,p) G_p(iw) conjg(C(:,p))
 !
 ! The amplitudes of the poles (R and, with a RL distribution of X, C) are
 ! stored in buffers of nbuff columns. The coarse groups are split in blocks
 ! of consecutive groups that fit in the buffers; the column of a pole in the
 ! buffer is fixed by cg_off (it does not depend on the thread that computes it).
 ! For each block:
 ! 1) the groups are distributed over the threads, that fill the buffers;
 ! 2) the columns of X are split in chunks over the threads, each thread
 !    scales its slice of C by conjg(G(iw)) and does one GEMM per frequency.
 ! On GPU there is one thread and one chunk.
 !
 l_RL   =PAR_COM_RL_INDEX%n_CPU>1
 X_ncols=X_cols2-X_cols1+1
 !
 ntx=1
 if (coarse_grid_N>0) ntx=max(1,maxval(bare_grid_N(1:coarse_grid_N)))
 !
 YAMBO_ALLOC(cg_off,(max(coarse_grid_N,1)))
 YAMBO_ALLOC(blk_s,(max(coarse_grid_N,1)))
 YAMBO_ALLOC(blk_e,(max(coarse_grid_N,1)))
 YAMBO_ALLOC(blk_n,(max(coarse_grid_N,1)))
 cg_off=0
 !
 n_tot=0
 do i_cg = 1,coarse_grid_N
   Drude_pole= (iq==1) .and. abs(coarse_grid_Pt(i_cg))<1.E-5
   if (.not.Drude_pole) n_tot=n_tot+bare_grid_N(i_cg)
 enddo
 !
 nbuff=X_nbuffx
 if (nbuff<=0) then
   nbuff=2000
   if (have_gpu) nbuff=50000
 endif
 nbuff=max(min(nbuff,n_tot),ntx)
 !
 ! blocks of consecutive coarse groups (Drude groups are skipped
 ! in the main loop and take no columns)
 !
 n_blk=1
 blk_s(1)=1
 blk_e(1)=max(coarse_grid_N,1)
 blk_n(1)=0
 do i_cg = 1,coarse_grid_N
   Drude_pole= (iq==1) .and. abs(coarse_grid_Pt(i_cg))<1.E-5
   if (Drude_pole) cycle
   if (blk_n(n_blk)+bare_grid_N(i_cg)>nbuff) then
     blk_e(n_blk)=i_cg-1
     n_blk=n_blk+1
     blk_s(n_blk)=i_cg
     blk_e(n_blk)=coarse_grid_N
     blk_n(n_blk)=0
   endif
   cg_off(i_cg)=blk_n(n_blk)
   blk_n(n_blk)=blk_n(n_blk)+bare_grid_N(i_cg)
 enddo
 if (coarse_grid_N==0) blk_e(1)=0
 !
 ! rhotw_C is used only with a RL distribution of X; otherwise C=R and
 ! rhotw_C is just the workspace of X_irredux_residuals_std (ntx columns)
 !
 nbuff_C=ntx
 if (l_RL) nbuff_C=nbuff
 !
 YAMBO_ALLOC_GPU( rhotw_R,(X_rows1:X_rows2,nbuff) )
 YAMBO_ALLOC_GPU( rhotw_C,(X_cols1:X_cols2,nbuff_C) )
 YAMBO_ALLOC_GPU( G_buff,(nbuff,Xw%n_freqs) )
 !
 n_chunk=max(1,min(n_out_threads,X_ncols))
 if (have_gpu) n_chunk=1
 chunk_size=(X_ncols+n_chunk-1)/n_chunk
 !
 ! OpenMP setup
 !==============
 ! AF: note that DEV_OMP is switched off by the precompiler when _GPU is defined
 !
 !DEV_OMP parallel num_threads(n_out_threads) default(shared), &
 !DEV_OMP &        private(i_cg,Drude_pole,GreenF,GreenF_iw,i_bg,Xo_res,Xo_scatt,&
 !DEV_OMP &        ig1,ig2,iw,mutexid,work,lwork,C_scal,i_blk,k_blk,i_chunk,&
 !DEV_OMP &        c1,c2,nc,ioff,nt,iv,l_res,Xo_p,ctmp)
 !
 call OPENMP_update(master_thread)
 !
 ! memory estimate and local alloc
 !=================================
 !
 ! Xo_res: corrections not included in the buffers (terminator, head of
 ! metallic poles) and residual of the Drude group
 !
 YAMBO_ALLOC_GPU(Xo_res,(X_par%rows(1):X_par%rows(2),X_par%cols(1):X_par%cols(2)))
 !
 ! workspace used in X_irredux_residuals
 ! (rhotw_save and rhotw_save2, the latter just used only with X_term)
 !
 lwork=ngrho
 if (l_X_terminator) lwork=2*ngrho
 YAMBO_ALLOC_GPU( work,(lwork))
 !
 ! slice of C scaled by the Green function (one per thread)
 !
 YAMBO_ALLOC_GPU( C_scal,(chunk_size,nbuff) )
 !
 call elemental_collision_free(Xo_scatt)
 call elemental_collision_alloc(Xo_scatt,NG=ngrho,TITLE="Xo") 

 !
 ! Drude term
 !
 if (iq==1.and.master_thread.and.drude_n_states>0) then
   !
   do i_cg = 1,coarse_grid_N
     Drude_pole= (iq==1) .and. abs(coarse_grid_Pt(i_cg))<1.E-5
     if(.not.Drude_pole) cycle
     if(.not.(X_par%rows(1)==1.and.X_par%cols(1)==1)) cycle
     !
     ! rhotw_R and rhotw_C are used here as workspace
     !
     call X_irredux_residuals_std(Xen,Xk,X,Dip,i_cg,iq,Xo_res,Xo_scatt,&
&                                 work,lwork,rhotw_R,rhotw_C,ntx)
     !
     ! AF:
     ! ctmp is allocated as ctmp(1,1) to be compliant with devxlib interfaces
     !
     call devxlib_memcpy_d2h(ctmp,Xo_res,range1=[1,1],range2=[1,1])
     !
     ! DALV: we must guarantee that ctmp is always 1 and that we enter the loop just
     !       once to avoid an inconsistency with the Drude frequency given by input
     !
     X_par%blc(1,1,:)=X_par%blc(1,1,:)+ctmp(1,1)*drude_GreenF(:)
     !
     if (have_gpu) then
       do iw=1,Xw%n_freqs
         call devxlib_memcpy_h2d(DEV_VAR(X_par%blc)(1:1,1,iw),X_par%blc(1:1,1,iw))
       enddo
     endif
     !
     exit
   enddo
 endif
 !
 !Graphene intraband term
 !
 if (iq==1.and.master_thread.and.(l_Dirac)) then
   !
   if(X_par%rows(1)==1.and.X_par%cols(1)==1) then
     !call msg('r', 'Graphene analytical model of intraband transitions')
     call warning('Dirac cone contribution is applied only to head static irr. polarizability')
     !
     ! Head correction
     !=================
     !
     lcut = alat(idir(1))
     !
     call msg('r', 'Fermi velocity (10^6 m/s)', Dirac_v_f)
     Dirac_v_f_au = Dirac_v_f/2.187691_SP
     call msg('r', 'Fermi velocity (a.u.)', Dirac_v_f_au)
     !
     !Analytical model graphene:
     !X^0_00_Dirac(w=0) = -1/(4*v_fermi)*q/L
     !
     X_Dirac = -q_norm(1)/(4._SP*Dirac_v_f_au*lcut)
     !
     if(master_cpu) then
       !
       X_par%blc(1,1,1)=X_par%blc(1,1,1)+X_Dirac
       !
       if (have_gpu) call devxlib_memcpy_h2d(DEV_VAR(X_par%blc)(1:1,1,1),X_par%blc(1:1,1,1))
       !
     endif
     !
   endif
 endif
 !
 ! The buffers and X(1,1,:) are shared: wait for the Drude and Dirac terms
 !
 !DEV_OMP barrier
 !
 ! MAIN LOOP
 !===========
 !
 block_loop: do i_blk = 1,n_blk
   !
   ! 1) Fill the buffers
   !=====================
   !
   !DEV_OMP do schedule(dynamic)
   do i_cg = blk_s(i_blk),blk_e(i_blk)
     !
     i_bg=sum(bare_grid_N(1:i_cg-1))+1
     !
     ! Drude term already accounted for
     !
     Drude_pole= (iq==1) .and. abs(coarse_grid_Pt(i_cg))<1.E-5
     if(Drude_pole) then
       if (master_thread) call live_timing(steps=1)
       cycle
     endif
     !
     ioff=cg_off(i_cg)
     nt  =bare_grid_N(i_cg)
     !
     ! Residuals (amplitudes in the buffers, corrections in Xo_res)
     !--------------------------------------------------------------
     call X_irredux_residuals(Xen,Xk,X,Dip,i_cg,iq,Xo_res,l_res,Xo_scatt,&
&                             work,lwork,rhotw_R,rhotw_C,nbuff,nbuff_C,ioff)
     !
     ! Frequency dependent term
     !--------------------------
#if defined _ELPH
     if(     allocated(Xen%GreenF)) call X_GreenF_convoluted(iq,X_poles_tab(i_bg,:),Xw,Xen,Xk,GreenF,X%ordering)
     if(.not.allocated(Xen%GreenF)) &
&         call X_GreenF_analytical(iq,X_poles_tab(i_bg,:),Xw,Xen,Xk,GreenF,X%ordering,'G',.FALSE.,l_X_terminator)
#else
     !
     call X_GreenF_analytical(iq,X_poles_tab(i_bg,:),Xw,Xen,Xk,GreenF,X%ordering,'G',.FALSE.,l_X_terminator)
     !
#endif
     !
#ifdef _GPU
     call devxlib_memcpy_h2d(DEV_VAR(GreenF),GreenF)
#endif
     !
     !DEV_ACC parallel loop collapse(2)
     !DEV_CUF kernel do(2) <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:G_buff,GreenF)
     !DEV_OMPGPU teams loop collapse(2)
     do iw=1,Xw%n_freqs
       do iv=1,nt
         G_buff(ioff+iv,iw) = DEV_VAR(GreenF)(iw)
       enddo
     enddo
     !DEV_OMPGPU end target
     !
     ! Corrections: X(:,:,iw) += GreenF(iw) * Xo_res
     !-----------------------------------------------
     if (l_res) then
       !
       do iw=1,Xw%n_freqs
         !
#ifdef _GPU
         GreenF_iw=GreenF(iw)
         !
         !DEV_ACC parallel loop collapse(2)
         !DEV_CUF kernel do(2) <<<*,*>>>
         !DEV_OMPGPU target map(DEV_PALLOC_M:X_par_p,Xo_res)
         !DEV_OMPGPU teams loop collapse(2)
         do ig2=X_cols1,X_cols2
           do ig1=X_rows1,X_rows2
             X_par_p(ig1,ig2,iw)=X_par_p(ig1,ig2,iw)+GreenF_iw*Xo_res(ig1,ig2)
           enddo
         enddo
         !DEV_OMPGPU end target
#else
         do ig2=X_cols1,X_cols2
           !
#  if defined _OPENMP
           if(n_threads_X>1) then
             call OPENMP_compute_mutex(ig2,mutexid)
             call omp_set_lock(omp_locks(mutexid))
           endif
#  endif
           !
           call V_plus_alpha_V(X_nrows,GreenF(iw),Xo_res(X_rows1:X_rows2,ig2),X_par%blc(X_rows1:X_rows2,ig2,iw))
           !
#  if defined _OPENMP
           if(n_threads_X>1) call omp_unset_lock(omp_locks(mutexid))
#  endif
         enddo
#endif
         !
       enddo
       !
     endif
     !
     if (master_thread) call live_timing(steps=1)
     !
   enddo
   !DEV_OMP end do
   !
   ! 2) X(:,c1:c2,iw) += R * (C(c1:c2,:) * conjg(G(:,iw)))^H
   !=========================================================
   !
   k_blk=blk_n(i_blk)
   if (k_blk==0) cycle block_loop
   !
   !DEV_OMP do schedule(static)
   do i_chunk = 1,n_chunk
     !
     c1=X_cols1+(i_chunk-1)*chunk_size
     c2=min(c1+chunk_size-1,X_cols2)
     nc=c2-c1+1
     if (nc<=0) cycle
     !
     freq_loop: do iw=1,Xw%n_freqs
       !
       if (l_RL) then
         !DEV_ACC parallel loop collapse(2)
         !DEV_CUF kernel do(2) <<<*,*>>>
         !DEV_OMPGPU target map(DEV_PALLOC_M:C_scal,rhotw_C,G_buff)
         !DEV_OMPGPU teams loop collapse(2)
         do iv=1,k_blk
           do ig2=c1,c2
             C_scal(ig2-c1+1,iv) = rhotw_C(ig2,iv)*conjg(G_buff(iv,iw))
           enddo
         enddo
         !DEV_OMPGPU end target
       else
         !DEV_ACC parallel loop collapse(2)
         !DEV_CUF kernel do(2) <<<*,*>>>
         !DEV_OMPGPU target map(DEV_PALLOC_M:C_scal,rhotw_R,G_buff)
         !DEV_OMPGPU teams loop collapse(2)
         do iv=1,k_blk
           do ig2=c1,c2
             C_scal(ig2-c1+1,iv) = rhotw_R(ig2,iv)*conjg(G_buff(iv,iw))
           enddo
         enddo
         !DEV_OMPGPU end target
       endif
       !
#ifdef _CUDAF
       call c_f_pointer(c_devloc(X_par_p(X_rows1,c1,iw)), Xo_p, (/X_nrows,nc/) )
#else
       call c_f_pointer(c_loc(X_par_p(X_rows1,c1,iw)), Xo_p, (/X_nrows,nc/) )
#endif
       !
       call devxlib_xGEMM_gpu('N','C',X_nrows,nc,k_blk,cONE, &
&                             rhotw_R,X_nrows,C_scal,chunk_size, &
&                             cONE,Xo_p,X_nrows)
       !
     enddo freq_loop
     !
   enddo
   !DEV_OMP end do
   !
 enddo block_loop
 !
 ! CLEAN
 !=======
 YAMBO_FREE_GPU(Xo_res)
 YAMBO_FREE(Xo_res)
 YAMBO_FREE_GPU(work)
 YAMBO_FREE(work)
 YAMBO_FREE_GPU(C_scal)
 YAMBO_FREE(C_scal)
 !
 call elemental_collision_free(Xo_scatt)
 !
 !DEV_OMP end parallel
 !
 YAMBO_FREE_GPU(rhotw_R)
 YAMBO_FREE(rhotw_R)
 YAMBO_FREE_GPU(rhotw_C)
 YAMBO_FREE(rhotw_C)
 YAMBO_FREE_GPU(G_buff)
 YAMBO_FREE(G_buff)
 YAMBO_FREE(cg_off)
 YAMBO_FREE(blk_s)
 YAMBO_FREE(blk_e)
 YAMBO_FREE(blk_n)
 !
 YAMBO_FREE_GPU(DEV_VAR(GreenF))
 YAMBO_FREE(GreenF)
 !
 !
 if (iq==1.and.io_DIP) call DIPOLE_ALLOC_global()
 !
 if (coarse_grid_N>=n_out_threads) call live_timing( )
 !
 call OPENMP_update(master_thread) 
 call OPENMP_locks_reset()
 !
 current_iq=iq
 n_threads_FFT=0
 !
 call timing(what//' (procedure)',OPR='stop')
 call timing(what//' (REDUX)',OPR='start')
 !
 if (have_gpu) then
   call devxlib_memcpy_d2h(X_par%blc,DEV_VAR(X_par%blc))
   YAMBO_FREE_GPU(DEV_VAR(X_par%blc))
 endif
 !
 do iw=1,Xw%n_freqs
   call PP_redux_wait(X_par%blc(:,:,iw),COMM=PAR_COM_X_WORLD_RL_resolved%COMM)
 enddo
 !
 call timing(what//' (REDUX)',OPR='stop')
 !
end subroutine

