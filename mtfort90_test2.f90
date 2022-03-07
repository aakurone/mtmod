!----------------------------------------------------------------------!
!                                                                      !
! Test function igrnd(lo,hi) for returning values outside the range.   !
! Needs modules 'mtdefs' and 'mtmod' in file 'mtfort90.f90'.           !
!                                                                      !
!     A. Kuronen, 2022                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program mtfort90_test2
  use mtdefs ! Only defines rk as the double precision kind
  use mtmod
  implicit none
  integer,parameter :: MAXBUF=80,ik=selected_int_kind(12) ! argument 12 gives 8 byte ints
  real(rk_mtmod) :: t1,t2
  integer :: seed
  character(MAXBUF) :: arg,ofile='grnd_test.dat',fmt='(i0,x,i0,x,i0,5x,2g20.10,10x,g20.10)'
  integer(ik) :: n,nmax,nlo=0,nhi=0
  integer :: lo,hi,rn,i
  integer(ik),allocatable :: a(:)

  call sgrnd(getseed(info=1))
  call get_command_argument(1,arg); read(arg,*) lo
  call get_command_argument(2,arg); read(arg,*) hi
  call get_command_argument(3,arg); read(arg,*) nmax
  allocate(a(lo-1:hi+1))
  a=0

  call cpu_time(t1)
  do n=1,nmax
     rn=igrnd(lo,hi)
     a(rn)=a(rn)+1
     if (rn<lo) nlo=nlo+1
     if (rn>hi) nhi=nhi+1
  end do
  call cpu_time(t2)

  print fmt,nlo,nhi,nmax,real(nhi,rk)/real(nmax,rk),real(nlo,rk)/real(nmax,rk),t2-t1
  print '(a,3(i0,x))','ymax ',ymax,huge(ymax),huge(ymax)-ymax
  do i=lo-1,hi+1
     write(10,*) i,a(i)
  end do
  

end program mtfort90_test2
