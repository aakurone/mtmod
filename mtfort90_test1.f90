!----------------------------------------------------------------------!
!                                                                      !
! Test function grnd() for returning ones.                             !
! Needs modules 'mtdefs' and 'mtmod' in file 'mtfort90.f90'.           !
!                                                                      !
!     A. Kuronen, 2021, 2022                                           !
!                                                                      !
!----------------------------------------------------------------------!

program mtfort90_test1
  use mtdefs ! Only defines rk as the double precision kind
  use mtmod
  implicit none
  integer,parameter :: MAXBUF=80,ik=selected_int_kind(12) ! argument 12 gives 8 byte ints
  real(rk_mtmod) :: x,rn,t1,t2
  integer :: seed
  character(MAXBUF) :: arg,ofile='grnd_test.dat',fmt='(i0,x,i0,5x,g20.10,10x,g20.10)'
  integer(ik) :: nmax,n,nones=0

  call sgrnd(getseed(info=0))
  call mtsave('state.dat','f')
  call get_command_argument(1,arg)
  read(arg,*) nmax
  call cpu_time(t1)
  do n=1,nmax
     rn=grnd()
     if (rn>=1.0_rk) then
        nones=nones+1
     end if
  end do
  call cpu_time(t2)

  print fmt,nones,nmax,real(nones,rk)/real(nmax,rk),t2-t1
  print '(a,3(i0,x))','ymax ',ymax,huge(ymax),huge(ymax)-ymax
  open(1,file=ofile,position='append',recl=132)
  write(1,fmt) nones,nmax,real(nones,rk)/real(nmax,rk),t2-t1
  close(1)

  

end program mtfort90_test1
