!
! License-Identifier: GPL
!
! Copyright (C) 2006 The Yambo Team
!
! Authors (see AUTHORS file for details): AM AF
!
subroutine SERIAL_HERMITIAN_diago(n,M,E)
 !
 ! Eigenvalues/eigenvectors of the hermitian matrix M (upper triangle used).
 ! On exit M holds the eigenvectors, E the eigenvalues in ascending order.
 !
 ! LAPACK: ?HEEV
 ! MAGMA:  magma_?heevd_m (if compiled with -D_MAGMA)
 !
 use pars,           ONLY:SP
 use drivers,        ONLY:l_nl_optics,l_real_time
 use linear_algebra, ONLY:LINEAR_ALGEBRA_error,LINEAR_ALGEBRA_WS_reset,LALGEBRA_WS,&
&                         magma_init_done,magma_setup,la_xheev
#if defined _MAGMA
 use magma,          ONLY:magmaf_cheevd_m,magmaf_zheevd_m,magmaf_num_gpus,&
&                         magmaf_getdevice,magmaf_setdevice
 use com,            ONLY:msg
#endif
#if defined _MAGMA && defined _OPENMP
 use omp_lib,        ONLY:omp_get_max_threads,omp_set_num_threads
#endif
 use timing_m,       ONLY:timing
#include<y_memory.h>
 !
 integer     :: n
 complex(SP) :: M(n,n)
 real(SP)    :: E(n)
 !
 character(64)     :: subname="SERIAL_HERMITIAN_diago"
 integer           :: lwork,lrwork,liwork
 type(LALGEBRA_WS) :: WS
#if defined _MAGMA
 integer           :: ngpu,dev
#  if defined _OPENMP
 integer           :: nthreads_save
#  endif
#endif
 !
#if defined _DOUBLE
#  define magmaf_xheevd_m magmaf_zheevd_m
#else
#  define magmaf_xheevd_m magmaf_cheevd_m
#endif
 !
 if(.not.(l_nl_optics.or.l_real_time)) call timing('SER_HERM_diago',OPR='start')
 !
 ! Workspace query
 !
 lwork=-1
 lrwork=-1
 liwork=-1
 allocate(WS%v_cmplx(1))
 !
#if defined _MAGMA
 !
 if (.not.magma_init_done) then
   call msg('sr','[LA] Initializing MAGMA library')
   call magma_setup()
 endif
 ngpu=max(1,magmaf_num_gpus())
 !
 ! the multi-GPU (_m) routines switch device internally: restore ours afterwards
 call magmaf_getdevice(dev)
 !
 ! thread safety
#  if defined _OPENMP
 nthreads_save=omp_get_max_threads()
 call omp_set_num_threads(1)
#  endif
 !
 allocate(WS%v_real(1))
 allocate(WS%v_int(1))
 call magmaf_xheevd_m(ngpu,'V','U',n,M,size(M,1),E,WS%v_cmplx,lwork,WS%v_real,&
&                     lrwork,WS%v_int,liwork,WS%i_fail)
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error(subname,'MAGMA ?HEEVD workspace query failed')
 lrwork=max(1,nint(WS%v_real(1)))
 liwork=max(1,WS%v_int(1))
 deallocate(WS%v_real,WS%v_int)
 !
#else
 !
 lrwork=max(1,3*n-2)
 liwork=0
 allocate(WS%v_real(1))
 call la_xheev('V','U',n,M,size(M,1),E,WS%v_cmplx,lwork,WS%v_real,WS%i_fail)
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error(subname,'?HEEV workspace query failed')
 deallocate(WS%v_real)
 !
#endif
 !
 lwork=max(1,nint(real(WS%v_cmplx(1))))
 deallocate(WS%v_cmplx)
 !
 if(.not.(l_nl_optics.or.l_real_time)) then
   YAMBO_ALLOC(WS%v_cmplx,(lwork))
   YAMBO_ALLOC(WS%v_real,(lrwork))
   if (liwork>0) then
     YAMBO_ALLOC(WS%v_int,(liwork))
   endif
 else
   allocate(WS%v_cmplx(lwork))
   allocate(WS%v_real(lrwork))
   if (liwork>0) allocate(WS%v_int(liwork))
 endif
 !
 ! Diagonalization
 !
#if defined _MAGMA
 !
 call magmaf_xheevd_m(ngpu,'V','U',n,M,size(M,1),E,WS%v_cmplx,lwork,WS%v_real,&
&                     lrwork,WS%v_int,liwork,WS%i_fail)
 call magmaf_setdevice(dev)
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error(subname,'performing MAGMA ?HEEVD')
 !
#  if defined _OPENMP
 call omp_set_num_threads(nthreads_save)
#  endif
 !
#else
 !
 call la_xheev('V','U',n,M,size(M,1),E,WS%v_cmplx,lwork,WS%v_real,WS%i_fail)
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error(subname,'performing ?HEEV')
 !
#endif
 !
 call LINEAR_ALGEBRA_WS_reset(WS)
 !
 if(.not.(l_nl_optics.or.l_real_time)) call timing('SER_HERM_diago',OPR='stop')
 !
end subroutine
