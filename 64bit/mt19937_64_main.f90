!----------------------------------------------------------------!
!                                                                !
! Test the Mersenne Twister RNG (64-bit) in file mt19937-64.f90  !
! Compilation: gfortran mt19937-64.f90 mt19937_64_main.f90       !
!                                                                !
! Uses the getseed() function added to mt19937_64 module.        !
!                                                                !
!----------------------------------------------------------------!


program mt19937_64_main
  use mt19937_64
  implicit none
  real(r8) :: x,rn,rnmax=0.0_r8,rnmin=1.0_r8
  integer(i8) :: seed
  character(80) :: arg,fmt='(i0,x,i0,5x,g20.10,10x,g20.10)'
  integer(i8) :: nmax,i,nones=0
  real(r8) :: t1,t2
  
  call get_command_argument(1,arg); read(arg,*) seed
  call get_command_argument(2,arg); read(arg,*) nmax
  if (seed<=0) seed=getseed(1,0)
  call init_genrand64(seed)
  
  call cpu_time(t1)
  do i=1,nmax
     rn=genrand64_real1()
     if (rn>rnmax) rnmax=rn
     if (rn<rnmin) rnmin=rn       
     if (rn>=1.0_8) then
        nones=nones+1
        print *,rn
     end if
  end do
  call cpu_time(t2)
  
  print fmt,nones,nmax,real(nones,r8)/real(nmax,r8),t2-t1
end program mt19937_64_main
