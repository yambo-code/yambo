!
! License-Identifier: GPL
!
! Copyright (C) 2015 The Yambo Team
!
! Authors (see AUTHORS file for details): AM DS
!
#include<dev_defs.h>
!
function TDDFT_ALDA_eh_space_R_kernel(is,os,isp,osp,tddft_wf,mode) result(H_x)
 !
 ! Calculates the F_xc scattering 
 !
 ! mode 1 
 !
 !  (ic(1),ik(1),is(1)) --<--:...:--<-- (ic(2),ik(2),is(2))
 !                              :Fxc:
 !  (iv(1),ik(3),is(3)) -->--:...:-->-- (iv(2),ik(4),is(4))
 !
 ! mode 2
 !
 !  (ic(1),ik(1),is(1)) --<--:...:--<-- (iv(2),ik(2),is(2))
 !                              :Fxc:
 !  (iv(1),ik(3),is(3)) -->--:...:-->-- (ic(2),ik(4),is(4))
 !
 use pars,           ONLY:SP,pi,cZERO
 use FFT_m,          ONLY:fft_size
 use xc_functionals, ONLY:DEV_VAR(F_xc_mat)
 use BS,             ONLY:l_BS_magnons
#if defined _GPU
 use wrapper,        ONLY:V_dot_V_gpu
#else
 use wrapper_omp,    ONLY:V_dot_V_omp
#endif
 use electrons,      ONLY:n_spinor,n_sp_pol,n_spin
 use timing_m,       ONLY:timing
 use interfaces,     ONLY:WF_apply_symm_gpu
 use TDDFT,          ONLY:tddft_wf_t
 use devxlib,        ONLY:devxlib_memset_d
 !
 implicit none
 !
 complex(SP) :: H_x
 !
 integer,          intent(in)  :: is(4),os(4),isp(4),osp(4)
 character(3),     intent(in)  :: mode
 type(tddft_wf_t), target, intent(inout) :: tddft_wf 
 ! 
 ! Work Space
 !
 integer     :: i_spinor,j_spinor,ip_spinor,jp_spinor,ifft,irhotw,&
 &              is_yambo,os_yambo,i_spinor_y,j_spinor_y,isp_loc(4),osp_loc(4),&
&              isp_yambo,osp_yambo,n_spinor_loc,fft_size_loc
 !
 complex(SP) :: rhotwr_tmp
 complex(SP), pointer DEV_ATTR :: rhotwr1_p(:)
 complex(SP), pointer DEV_ATTR :: rhotwr2_p(:)
 complex(SP), pointer DEV_ATTR :: WF_symm1_p(:,:)
 complex(SP), pointer DEV_ATTR :: WF_symm2_p(:,:)
 !
 call timing('T_space ALDA scatt.',OPR='start')
 !
 if ((is(4)/=os(4).or.isp(4)/=osp(4)).and.((.not.l_BS_magnons).or. n_sp_pol==1)) call error(" TDDFT_ALDA_R_space: wrong spin index")
 if ((is(4)==os(4).or.isp(4)==osp(4)).and.((     l_BS_magnons).and.n_sp_pol==2)) call error(" TDDFT_ALDA_R_space: wrong spin index")
 if (mode/="RES" .and. mode/="CPL" ) call error(" TDDFT_ALDA_R_space: unkown mode")
 !
 H_x=cZERO
 !
 WF_symm1_p => DEV_VAR(tddft_wf%WF_symm1)
 WF_symm2_p => DEV_VAR(tddft_wf%WF_symm2)
 rhotwr1_p  => DEV_VAR(tddft_wf%rhotwr1)
 rhotwr2_p  => DEV_VAR(tddft_wf%rhotwr2)
 !
 call devxlib_memset_d(WF_symm1_p,cZERO)
 call devxlib_memset_d(WF_symm2_p,cZERO)
 call devxlib_memset_d(rhotwr1_p,cZERO)
 call devxlib_memset_d(rhotwr2_p,cZERO)
 !
 ! Use pointers both for CUDA and to avoid continuous allocation and de-allocation
 !
 fft_size_loc=fft_size
 n_spinor_loc=n_spinor
 !
 call WF_apply_symm_gpu(is,WF_symm1_p)
 call WF_apply_symm_gpu(os,WF_symm2_p)
 !
 if(n_spinor==1) then
   !DEV_ACC_DEBUG data present(rhotwr1_p,WF_symm1_p,WF_symm2_p)
   !DEV_ACC parallel loop
   !DEV_CUF kernel do(1) <<<*,*>>>
   !DEV_OMPGPU target map(present,alloc:rhotwr1_p,WF_symm1_p,WF_symm2_p)
   !DEV_OMPGPU teams loop
   do ifft=1,fft_size
     rhotwr1_p(ifft)=conjg(WF_symm1_p(ifft,1))*WF_symm2_p(ifft,1)
   enddo
   !DEV_OMPGPU end target
   !DEV_ACC_DEBUG end data
 endif
 !
 if(n_spinor==2) then
   do i_spinor=1,n_spinor
     do j_spinor=1,n_spinor
       !DEV_ACC_DEBUG data present(rhotwr1_p,WF_symm1_p,WF_symm2_p)
       !DEV_ACC parallel loop private(irhotw)
       !DEV_CUF kernel do(1) <<<*,*>>>
       !DEV_OMPGPU target map(present,alloc:rhotwr1_p,WF_symm1_p,WF_symm2_p)
       !DEV_OMPGPU teams loop private(irhotw)
       do ifft=1,fft_size
         irhotw=ifft+(i_spinor-1)*fft_size_loc+(j_spinor-1)*n_spinor_loc*fft_size_loc
         rhotwr1_p(irhotw)=conjg(WF_symm1_p(ifft,i_spinor))*WF_symm2_p(ifft,j_spinor)
       enddo
       !DEV_OMPGPU end target
       !DEV_ACC_DEBUG end data
     enddo
   enddo
 endif
 !
 if (mode=="RES") then
   isp_loc=isp
   osp_loc=osp
 else if (mode=="CPL") then
   ! Same momenta, inverted band and spin indexes
   isp_loc=(/osp(1),isp(2),isp(3),osp(4)/)
   osp_loc=(/isp(1),osp(2),osp(3),isp(4)/)
 endif
 !
 call WF_apply_symm_gpu(isp_loc,WF_symm1_p)
 call WF_apply_symm_gpu(osp_loc,WF_symm2_p)
 !
 if( n_spin==1 ) then
   !DEV_ACC_DEBUG data present(rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
   !DEV_ACC parallel loop
   !DEV_CUF kernel do(1) <<<*,*>>>
   !DEV_OMPGPU target map(present,alloc:rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
   !DEV_OMPGPU teams loop
   do ifft=1,fft_size
     rhotwr2_p(ifft)=DEV_VAR(F_xc_mat)(ifft,1,1,1,1)*WF_symm1_p(ifft,1)*conjg(WF_symm2_p(ifft,1))
   enddo
   !DEV_OMPGPU end target
   !DEV_ACC_DEBUG end data
 endif
 !
 if(n_sp_pol==2) then
   ! This takes into account the different conventions between the definition of the spin indexes
   ! between yambo and the derivation of fxc in spin space for magnons
   ! This happens because in the yambo convention the left indexes "v sigma_v, c sigma_c, k" are inverted
   ! with respect to the standard convention, i.e. "c sigma_c, v sigma_v, k"
   ! As a result f_\up\dn,\dn\up is in yambo f_\dn\up,\dn\up and so on
   is_yambo=os(4)
   os_yambo=is(4)
   isp_yambo=isp(4)
   osp_yambo=osp(4)
   ! To check/fix the spinorial version 
   !DEV_ACC_DEBUG data present(rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
   !DEV_ACC parallel loop
   !DEV_CUF kernel do(1) <<<*,*>>>
   !DEV_OMPGPU target map(present,alloc:rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
   !DEV_OMPGPU teams loop
   do ifft=1,fft_size
     rhotwr2_p(ifft)=DEV_VAR(F_xc_mat)(ifft,is_yambo,os_yambo,isp_yambo,osp_yambo)* &
     &               WF_symm1_p(ifft,1)*conjg(WF_symm2_p(ifft,1))
   enddo
   !DEV_OMPGPU end target
   !DEV_ACC_DEBUG end data
 endif
 !
 if(n_spinor==2) then
   do i_spinor=1,n_spinor
     do j_spinor=1,n_spinor
       i_spinor_y=j_spinor
       j_spinor_y=i_spinor
       !DEV_ACC_DEBUG data present(rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
       !DEV_ACC parallel loop private(irhotw,rhotwr_tmp)
       !DEV_CUF kernel do(1) <<<*,*>>>
       !DEV_OMPGPU target map(present,alloc:rhotwr2_p,WF_symm1_p,WF_symm2_p,F_xc_mat)
       !DEV_OMPGPU teams loop private(irhotw,rhotwr_tmp,ip_spinor,jp_spinor)
       do ifft=1,fft_size
         irhotw=ifft+(i_spinor-1)*fft_size_loc+(j_spinor-1)*n_spinor_loc*fft_size_loc
         rhotwr_tmp=cZERO
         do ip_spinor=1,n_spinor_loc
           do jp_spinor=1,n_spinor_loc
             rhotwr_tmp=rhotwr_tmp+                                      &
             & DEV_VAR(F_xc_mat)(ifft,i_spinor_y,j_spinor_y,ip_spinor,jp_spinor)* &
             & WF_symm1_p(ifft,ip_spinor)*conjg(WF_symm2_p(ifft,jp_spinor))
           enddo
         enddo
         rhotwr2_p(irhotw)=rhotwr_tmp
       enddo
       !DEV_OMPGPU end target
       !DEV_ACC_DEBUG end data
     enddo
   enddo
 endif
 !
 ! SUM
 !=====
#if defined _GPU
 H_x=V_dot_V_gpu(fft_size*n_spinor*n_spinor,rhotwr1_p,rhotwr2_p)
#else
 H_x=V_dot_V_omp(fft_size*n_spinor*n_spinor,rhotwr1_p,rhotwr2_p)
#endif
 !
 ! tddft_alda_r_space should be mutiplied by X, it is mutiplied by Co in K
 ! X  = fft_size*spin_occ/DL_vol/Nq 
 ! Co =     4*pi*spin_occ/DL_vol/Nq
 ! --> X/Co = fft_size/4/pi
 !
 H_x=H_x*real(fft_size,SP)/4._SP/pi
 !
 nullify(WF_symm1_p)
 nullify(WF_symm2_p)
 nullify(rhotwr1_p)
 nullify(rhotwr2_p)
 !
 call timing('T_space ALDA scatt.',OPR='stop')
 !
end function
