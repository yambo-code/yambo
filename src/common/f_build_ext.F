!
! License-Identifier: GPL
!
! Copyright (C) 2006 The Yambo Team
!
! Authors (see AUTHORS file for details): AM
!
subroutine f_build_ext(E,Ef)
 !
 use pars,       ONLY:SP
 use electrons,  ONLY:levels,spin_occ,n_sp_pol
 use D_lattice,  ONLY:T_elecs,T_holes
 use functions,  ONLY:Fermi_fnc
 !
 implicit none 
 !
 real(SP), intent(in)           :: Ef
 type(levels), intent(inout)    :: E
 !
 ! Work Space
 !
 integer :: i1,i2,is
 !
 ! nvfortran -mp=gpu: a host collapse() loop with a zero extent
 ! aborts with an integer divide by zero (e.g. E(k+q) with no fine-grid points)
 if (E%nb<=0 .or. E%nk<=0 .or. n_sp_pol<=0) return
 !
 !$omp parallel do default(shared), private(i1,i2,is), collapse(3)
 do i1=1,E%nb
   do i2=1,E%nk
     do is=1,n_sp_pol
       if((E%E(i1,i2,is)-Ef)<=0._SP) E%f(i1,i2,is)=spin_occ*Fermi_fnc(E%E(i1,i2,is)-Ef,T_holes)
       if((E%E(i1,i2,is)-Ef)> 0._SP) E%f(i1,i2,is)=spin_occ*Fermi_fnc(E%E(i1,i2,is)-Ef,T_elecs)
     enddo
   enddo 
 enddo
 !$omp end parallel do
 !
end subroutine
