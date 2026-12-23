!
! License-Identifier: GPL
!
! Copyright (C) 2015 The Yambo Team
!
! Authors (see AUTHORS file for details): DS AM AF IM
!
#include<dev_defs.h>
!
!> @callgraph
!> @callergraph
subroutine X_irredux_residuals(Xen,Xk,X,Dip,i_cg,iq,Xo_res,l_res,Xo_scatt,&
&                              work,lwork,rhotw_R,rhotw_C,nbuff,nbuff_C,ioff)
 !
 ! This subroutine must be kept thread-safe, since it is used
 ! inside an external omp loop.
 ! This means mostly that variables from modules should be used as
 ! intent(IN) and not modified.
 !
 ! Xo_gemm algorithm (CPU and GPU):
 ! the scattering amplitudes of the poles of the coarse group i_cg, weighted by
 ! sqrt(Z_eh_occ), are stored in the columns ioff+1:ioff+nt of the buffers
 ! rhotw_R (rows of X) and rhotw_C (columns of X, only with a RL distribution
 ! of X, otherwise rhotw_C is not used). X_irredux builds X from the buffers
 ! with one GEMM per frequency.
 ! Xo_res holds only the corrections that are not in the buffers (terminator
 ! vv correction, normalization of the head for metallic poles); l_res tells
 ! whether Xo_res is non-zero for this group.
 !
 use pars,          ONLY:SP,cZERO,cONE
 use DIPOLES,       ONLY:DIPOLE_t
 use X_m,           ONLY:X_t,X_poles_tab,l_X_terminator,X_cols,X_rows,drude_n_states
 use electrons,     ONLY:levels,spin_occ
 use frequency,     ONLY:bare_grid_N,coarse_grid_Pt
 use collision_el,  ONLY:elemental_collision
 use D_lattice,     ONLY:nsym,DL_vol,i_time_rev,sop_inv
 use R_lattice,     ONLY:DEV_VAR(g_rot),DEV_VAR(G_m_G)
 use R_lattice,     ONLY:qindx_X,bz_samp,q0_def_norm
 use vec_operate,   ONLY:v_norm
 use collision_el,  ONLY:elemental_collision
 use parallel_m,    ONLY:PAR_COM_RL_INDEX
 use devxlib,       ONLY:devxlib_memcpy_d2d,devxlib_conjg_d,devxlib_memset_d,&
&                        devxlib_xGEMM_gpu
 !
 implicit none
 !
 type(elemental_collision), target :: Xo_scatt
 type(levels), intent(in) :: Xen
 type(bz_samp),intent(in) :: Xk
 type(X_t),    intent(in) :: X
 type(DIPOLE_t),intent(in):: Dip
 integer,      intent(in) :: i_cg,iq
 integer,      intent(in) :: lwork,nbuff,nbuff_C,ioff
 complex(SP),  intent(inout) DEV_ATTR :: Xo_res(X_rows(1):X_rows(2),X_cols(1):X_cols(2))
 logical,      intent(out):: l_res
 complex(SP),       target DEV_ATTR :: work(lwork)
 complex(SP)               DEV_ATTR :: rhotw_R(X_rows(1):X_rows(2),nbuff)
 complex(SP)               DEV_ATTR :: rhotw_C(X_cols(1):X_cols(2),nbuff_C)
 !
 ! Work sapce
 !
 ! AF: rhotw_save, rhotw_save2 are on GPU mem if _GPU is active
 !     pointing to work, allocated in the parent routine for performance
 !
 complex(SP), pointer DEV_ATTR :: Xo_scatt_rhotw_p(:)
 complex(SP), pointer DEV_ATTR :: rhotw_save(:), rhotw_save2(:)
 integer      :: sop_inv_l,X_ng,nt
 complex(SP)  :: ctmp,ctmp_res,Z_
 real(SP)     :: Z_eh_occ
 logical      :: l_X_term_vv
 integer      :: ngrho
 integer      :: X_rows1,X_rows2,X_cols1,X_cols2
 integer      :: ig1,ig2,ik,is,ikp,ikbz,ikpbz,i_spin,&
&                isp,iv,ic,isave(4),n_poles,i_bg,ig_start,i_col
 logical      :: l_RL
 real(SP)     :: head_r,head_i,head_fac
 !
 ! DIPOLES
 !
 complex(SP)  :: DIP_projected,field_dir(3),DIP_bare(3)
 !
 field_dir=Dip%q0/v_norm(Dip%q0)*q0_def_norm
 !
 isave     = 0
 n_poles   = sum(bare_grid_N(1:i_cg-1))
 Z_        = cONE
 l_res     = .false.
 l_RL      = PAR_COM_RL_INDEX%n_CPU>1
 !
 ngrho     = Xo_scatt%ngrho
 !
 rhotw_save => work(1:ngrho)
 if (l_X_terminator) rhotw_save2 => work(ngrho+1:2*ngrho)
 !
 ! AF: These scalar definitions are needed in the GPU kernels
 !     (at least when using OpenACC)
 X_rows1=X_rows(1)
 X_rows2=X_rows(2)
 X_cols1=X_cols(1)
 X_cols2=X_cols(2)
 !
 ! Main loop
 !
 loop_bare_grid: do i_bg = 1,bare_grid_N(i_cg)
   !
   n_poles=n_poles+1
   !
   ! Scattering geometry
   !---------------------
   !
   ikbz   = X_poles_tab(n_poles,1)
   iv     = X_poles_tab(n_poles,2)
   ic     = X_poles_tab(n_poles,3)
   i_spin = X_poles_tab(n_poles,4)
   !
   ikpbz  = qindx_X(iq,ikbz,1)
   !
   ik = Xk%sstar(ikbz,1)
   is = Xk%sstar(ikbz,2)
   !
   ikp= Xk%sstar(ikpbz,1)
   isp= Xk%sstar(ikpbz,2)
   !
   l_X_term_vv = (l_X_terminator.and.ic>=X%ib(1).and.ic<=Xen%nbm(i_spin))
   !
   ! take into account the cancellation of terms
   ! occurring when dealing with the wings
   ig_start=X_rows(1)
   if (iq==1) ig_start= max(2,ig_start)
   !
   ! Note the renormalization of the Z_eh_occ=f(1-f)*Z factor
   !
   if (allocated(Xen%Z))      Z_=Xen%Z(ic,ik,i_spin)*Xen%Z(iv,ikp,i_spin)
   !
   if (allocated(Xen%GreenF)) Z_=cONE
   !
   Z_eh_occ = Xen%f(iv,ikp,i_spin)*(spin_occ-Xen%f(ic,ik,i_spin))/spin_occ/real(Xk%nbz,SP)/DL_vol*real(Z_)
   !
   if (iq==1.and.abs(coarse_grid_Pt(i_cg))<Dip%Energy_treshold) Z_eh_occ=1._SP
   !
   if (l_X_term_vv) Z_eh_occ = Xen%f(iv,ikp,i_spin)*Xen%f(ic,ik,i_spin)/spin_occ/real(Xk%nbz,SP)/DL_vol*real(Z_)
   !
   ! Scattering CALL
   !-----------------
   !
   X_ng=X%ng
   Xo_scatt_rhotw_p => DEV_VAR(Xo_scatt%rhotw)
   !
   if (iq==1) then
     !
     ! iq=1: Symmetries are applyed later and
     !       iG=1 case is computed separately 
     !
     Xo_scatt%is = (/ic,ik,1,i_spin/)
     Xo_scatt%os = (/iv,ik,1,i_spin/)
     Xo_scatt%qs = (/1,1,1/)
     if (.not. X%ng==1) then
       if ( any((/isave(1)/=iv,isave(2)/=ic,isave(3)/=ik,isave(4)/=i_spin/)) ) then
         !
         call scatter_Bamp_gpu(Xo_scatt)
         !
         ! dev2dev, rhotw_save=Xo_scatt%rhotw
         call devxlib_memcpy_d2d(rhotw_save,Xo_scatt_rhotw_p)
         !
         isave=(/iv,ic,ik,i_spin/)
         !
       endif
       !
       sop_inv_l=sop_inv(is)
       !
       !DEV_ACC_DEBUG data present(g_rot,rhotw_save,Xo_scatt_rhotw_p)
       !DEV_ACC parallel loop private(ig1,ig2) async
       !DEV_CUF kernel do(1) <<<*,*>>>
       !DEV_OMPGPU target map(DEV_PALLOC_M:g_rot,rhotw_save,Xo_scatt_rhotw_p)
       !DEV_OMPGPU teams loop private(ig2)
       !DEV_OMP parallel do default(shared), private(ig1,ig2)
       !
       do ig1=2,X_ng
         ig2=DEV_VAR(g_rot)(ig1,sop_inv_l)
         Xo_scatt_rhotw_p(ig1)=rhotw_save(ig2)
       enddo
       !DEV_OMPGPU end target
       !DEV_ACC_DEBUG end data
       !
       if (is>nsym/(i_time_rev+1)) then
         call devxlib_conjg_d( Xo_scatt_rhotw_p )
       endif
       !
     endif
     !
     ! iG=1 case
     call DIPOLE_rotate(ic,iv,ikbz,i_spin,"DIP_iR",Xk,DIP_bare)
     DIP_projected=dot_product(field_dir,DIP_bare)
     !
     ! 2022/05/11 DS & AF
     ! Note: lim (q->0) <psi_nk+q | e-^{-i*q*r} | psi_nk > = <psi_nk   | 1 | psi_nk > = 1._SP
     !       in the code the value cONE is needed for the Drude term;
     !       to be checked what to do with the terminator
     !       at present with the terminator we use 0.0_SP
     !
     ! If I take the expansion e-^{-i*q*r}= 1 + O(q) for the leading term this gives instead
     !       lim (q->0) <psi_nk+q | 1 | psi_nk > = 0._SP 
     !       Only using also <psi_nk+q | = <psi_nk | (1 + O(q) ) we recover the correct result.
     !
     !
     !DEV_ACC_DEBUG data present(Xo_scatt_rhotw_p)
     !DEV_ACC serial async
     !DEV_OMPGPU target map(DEV_PALLOC_M:Xo_scatt_rhotw_p)
     !
     if(iv/=ic) Xo_scatt_rhotw_p(1)=    -conjg(DIP_projected)
     if(iv==ic) Xo_scatt_rhotw_p(1)=cONE-conjg(DIP_projected)
     !
     if (l_X_term_vv.and.iv==ic) Xo_scatt_rhotw_p(1)=0.0_SP
     !
     !DEV_OMPGPU end target
     !DEV_ACC end serial
     !DEV_ACC_DEBUG end data
     !
   else
     !
     ! iq>1: direct computation
     !
     Xo_scatt%is=(/ic,ik,is,i_spin/)
     Xo_scatt%os=(/iv,ikp,isp,i_spin/)
     Xo_scatt%qs=(/qindx_X(iq,ikbz,2),iq,1/)
     !
     call scatter_Bamp_gpu(Xo_scatt)
     !
   endif
   !
   !-------------^^^^^---------------------------------------
   !   
   ! The amplitudes are stored in the buffers (column i_col);
   ! X is built in X_irredux, using xGEMM
   !
   i_col=ioff+i_bg
   !
   !DEV_ACC_DEBUG data present(rhotw_R,Xo_scatt_rhotw_p)
   !DEV_ACC parallel loop async
   !DEV_CUF kernel do <<<*,*>>>
   !DEV_OMPGPU target map(DEV_PALLOC_M:rhotw_R,Xo_scatt_rhotw_p)
   !DEV_OMPGPU teams loop
   do ig1=X_rows1,X_rows2
     rhotw_R(ig1,i_col) = sqrt(Z_eh_occ) * conjg(Xo_scatt_rhotw_p(ig1))
   enddo
   !DEV_OMPGPU end target
   !DEV_ACC_DEBUG end data
   !
   if (l_RL) then
     !
     !DEV_ACC_DEBUG data present(rhotw_C,Xo_scatt_rhotw_p)
     !DEV_ACC parallel loop async
     !DEV_CUF kernel do <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:rhotw_C,Xo_scatt_rhotw_p)
     !DEV_OMPGPU teams loop
     do ig1=X_cols1,X_cols2
       rhotw_C(ig1,i_col) = sqrt(Z_eh_occ) * conjg(Xo_scatt_rhotw_p(ig1))
     enddo
     !DEV_OMPGPU end target
     !DEV_ACC_DEBUG end data
     !
   endif

   !
   ! add terminator specific corrections
   ! (ic is running in valence)
   !
   if (l_X_term_vv.and.iv==ic) then 
     !
     if (.not.l_res) then
       call devxlib_memset_d(Xo_res,cZERO)
       l_res=.true.
     endif
     !
     Xo_scatt%is = (/iv,ik,1,i_spin/)
     Xo_scatt%os = (/iv,ik,1,i_spin/)
     Xo_scatt%qs = (/1,1,1/)
     !
     ! dev2dev
     call devxlib_memcpy_d2d(rhotw_save2,Xo_scatt_rhotw_p)
     !
     if (X%ng==1) then
       !DEV_ACC_DEBUG data present(Xo_scatt_rhotw_p)
       !DEV_ACC serial async
       !DEV_OMPGPU target map(DEV_PALLOC_M:Xo_scatt_rhotw_p)
       Xo_scatt_rhotw_p(1)=cONE 
       !DEV_OMPGPU end target
       !DEV_ACC end serial
       !DEV_ACC_DEBUG end data
     else
       call scatter_Bamp_gpu(Xo_scatt)
     endif
     !
     ! symm
     ! dev2dev, rhotw_save=Xo_scatt%rhotw
     call devxlib_memcpy_d2d(rhotw_save,Xo_scatt_rhotw_p)
     !
     sop_inv_l=sop_inv(is)
     !
     !DEV_ACC_DEBUG data present(g_rot,rhotw_save,Xo_scatt_rhotw_p)
     !DEV_ACC parallel loop private(ig1,ig2) async
     !DEV_CUF kernel do(1) <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:g_rot,rhotw_save,Xo_scatt_rhotw_p)
     !DEV_OMPGPU teams loop private(ig1,ig2)
     !DEV_OMP parallel do default(shared), private(ig1,ig2)
     do ig1=1,X_ng
       ig2=DEV_VAR(g_rot)(ig1,sop_inv_l)
       Xo_scatt_rhotw_p(ig1)=rhotw_save(ig2)
     enddo
     !DEV_OMPGPU end target
     !DEV_ACC_DEBUG end data
     !
     if (is>nsym/(i_time_rev+1)) then
       call devxlib_conjg_d(Xo_scatt_rhotw_p)
     endif
     !
     !DEV_ACC_DEBUG data present(Xo_res,Xo_scatt_rhotw_p,G_m_G)
     !DEV_ACC parallel loop collapse(2) async
     !DEV_CUF kernel do(2) <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:Xo_res,Xo_scatt_rhotw_p,G_m_G)
     !DEV_OMPGPU teams loop collapse(2)
     !DEV_OMP parallel do default(shared), private(ig1,ig2)
     do ig2=X_cols1,X_cols2
     do ig1=ig_start,X_rows2
        Xo_res(ig1,ig2)=Xo_res(ig1,ig2)-Z_eh_occ*Xo_scatt_rhotw_p(DEV_VAR(G_m_G)(ig2,ig1))
     enddo
     enddo
     !DEV_OMPGPU end target
     !DEV_ACC_DEBUG end data
     !
     ! dev2dev
     call devxlib_memcpy_d2d(Xo_scatt_rhotw_p,rhotw_save2)
     !
   endif
   !
 enddo loop_bare_grid
 !
 ! finalize: metallic poles (iq=1, |Pt|<Energy_treshold)
 !
 ! The head of the residual is divided by drude_n_states. The GEMM in X_irredux
 ! adds the whole head = sum_i rhotw_R(1,i) conjg(rhotw_C(1,i)), so here
 ! (1/drude_n_states-1) times the same sum is added to Xo_res(1,1).
 ! Wings and body are not renormalized.
 !
 nt = bare_grid_N(i_cg)
 !
 if (iq==1.and.abs(coarse_grid_Pt(i_cg))<Dip%Energy_treshold.and.drude_n_states>0.and.&
&    X_rows1==1.and.X_cols1==1) then
   !
   head_r=0._SP
   head_i=0._SP
   !
   if (l_RL) then
     !DEV_ACC_DEBUG data present(rhotw_R,rhotw_C)
     !DEV_ACC parallel loop reduction(+:head_r,head_i)
     !DEV_CUF kernel do <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:rhotw_R,rhotw_C) map(tofrom:head_r,head_i)
     !DEV_OMPGPU teams loop reduction(+:head_r,head_i)
     do i_bg = ioff+1, ioff+nt
       head_r=head_r+real(rhotw_R(1,i_bg)*conjg(rhotw_C(1,i_bg)),SP)
       head_i=head_i+aimag(rhotw_R(1,i_bg)*conjg(rhotw_C(1,i_bg)))
     enddo
     !DEV_OMPGPU end target
     !DEV_ACC_DEBUG end data
   else
     !DEV_ACC_DEBUG data present(rhotw_R)
     !DEV_ACC parallel loop reduction(+:head_r)
     !DEV_CUF kernel do <<<*,*>>>
     !DEV_OMPGPU target map(DEV_PALLOC_M:rhotw_R) map(tofrom:head_r)
     !DEV_OMPGPU teams loop reduction(+:head_r)
     do i_bg = ioff+1, ioff+nt
       head_r=head_r+real(rhotw_R(1,i_bg)*conjg(rhotw_R(1,i_bg)),SP)
     enddo
     !DEV_OMPGPU end target
     !DEV_ACC_DEBUG end data
   endif
   !
   if (.not.l_res) then
     call devxlib_memset_d(Xo_res,cZERO)
     l_res=.true.
   endif
   !
   head_fac=1._SP/real(drude_n_states,SP)-1._SP
   ctmp=head_fac*cmplx(head_r,head_i,SP)
   !
   !DEV_ACC_DEBUG data present(Xo_res)
   !DEV_ACC serial
   !DEV_OMPGPU target map(DEV_PALLOC_M:Xo_res)
   ctmp_res=Xo_res(1,1)
   Xo_res(1,1)=ctmp_res+ctmp
   !DEV_OMPGPU end target
   !DEV_ACC end serial
   !DEV_ACC_DEBUG end data
   !
 endif
 !
end subroutine X_irredux_residuals
