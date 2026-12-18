!
! License-Identifier: GPL
!
! Copyright (C) 2016 The Yambo Team
!
! Authors (see AUTHORS file for details): AM AF
!
subroutine SERIAL_diago(n,M,E,V_left,V_right)
 !
 !  The right eigenvector V_right(j) of M satisfies
 !                   M * V_right(j) = E(j) * V_right(j)
 !  where E(j) is its eigenvalue.
 !
 !  The left eigenvector V_left(j) of M satisfies
 !                V_left(j)**H * M = E(j) * V_left(j)**H
 !  where V_left(j)**H denotes the conjugate transpose of V_left(j).
 !
 !  LAPACK: ?GEEV
 !  MAGMA:  magma_?geev_m (if compiled with -D_MAGMA)
 !
 use pars,          ONLY:SP
 use linear_algebra,ONLY:LINEAR_ALGEBRA_error,LINEAR_ALGEBRA_WS_reset,LALGEBRA_WS,&
&                        magma_init_done,magma_setup,la_xgeev
#if defined _MAGMA
 use magma,         ONLY:magmaf_cgeev_m,magmaf_zgeev_m,magmaf_getdevice,magmaf_setdevice
 use com,           ONLY:msg
#endif
#if defined _MAGMA && defined _OPENMP
 use omp_lib,       ONLY:omp_get_max_threads,omp_set_num_threads
#endif
 use timing_m,      ONLY:timing
#include<y_memory.h>
 !
 integer           :: n
 complex(SP)       :: M(n,n),E(n),V_left(n,n),V_right(n,n)
 type(LALGEBRA_WS) :: WS
#if defined _MAGMA
 integer           :: dev
#endif
#if defined _MAGMA && defined _OPENMP
 integer           :: nthreads_save
#endif
 !
#if defined _DOUBLE
#  define magmaf_xgeev_m magmaf_zgeev_m
#else
#  define magmaf_xgeev_m magmaf_cgeev_m
#endif
 !
 call timing('SERIAL_diago',OPR='start')
 !
 ! Workspace query
 !
 allocate(WS%v_cmplx(1))
 YAMBO_ALLOC(WS%v_real,(2*n))
 !
#if defined _MAGMA
 !
 if (.not.magma_init_done) then
   call msg('sr','[LA] Initializing MAGMA library')
   call magma_setup()
 endif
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
 call magmaf_xgeev_m('V','V',n,M,n,E,V_left,n,V_right,n,WS%v_cmplx,-1,WS%v_real,WS%i_fail)
#else
 call la_xgeev('V','V',n,M,n,E,V_left,n,V_right,n,WS%v_cmplx,-1,WS%v_real,WS%i_fail)
#endif
 !
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error('SERIAL_diago','?GEEV workspace query failed')
 !
 WS%dim=max(1,int(real(WS%v_cmplx(1))))
 deallocate(WS%v_cmplx)
 YAMBO_ALLOC(WS%v_cmplx,(WS%dim))
 !
 ! Diagonalization
 !
#if defined _MAGMA
 !
 call msg('sr','[LA] Non-hermitian diagonalization with MAGMA')
 call magmaf_xgeev_m('V','V',n,M,n,E,V_left,n,V_right,n,WS%v_cmplx,WS%dim,WS%v_real,WS%i_fail)
 call magmaf_setdevice(dev)
 !
#  if defined _OPENMP
 call omp_set_num_threads(nthreads_save)
#  endif
 !
#else
 !
 call la_xgeev('V','V',n,M,n,E,V_left,n,V_right,n,WS%v_cmplx,WS%dim,WS%v_real,WS%i_fail)
 !
#endif
 !
 if(WS%i_fail/=0) call LINEAR_ALGEBRA_error('SERIAL_diago','?GEEV failed')
 !
 call LINEAR_ALGEBRA_WS_reset(WS)
 !
 call timing('SERIAL_diago',OPR='stop')
 !
end subroutine
