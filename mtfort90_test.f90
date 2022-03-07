!----------------------------------------------------------------------!
!                                                                      !
! An example main program for using the Mersenne twister RNG module    !
! 'mtmod' in file 'mtfort90.f90'.                                      !
!                                                                      !
! Note that file 'mtfort90.f90' contains module 'mtdefs' that defines  !
! integer constant 'rk' used for the real variable kind in module      !
! 'mtmod' with name 'rk_mtmod'.                                        !
!                                                                      !
!     A. Kuronen, 2014                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program mtfort90_test
  use mtdefs ! Only defines rk as the double precision kind
  use mtmod
  implicit none
  integer,parameter :: MAXBUF=80,ikb=selected_int_kind(2)
  integer(ikb),parameter :: SP=32
  real(rk_mtmod) :: x
  integer :: seed
  character(MAXBUF) :: fname,ws,hs,ms
  integer :: w,h,i,j,maxpix,rf
  integer(ikb) :: r,g,b

  call sgrnd(getseed(info=1))

  w=512
  h=512
  maxpix=255

  rf=5

  fname='tmp.ppm'
  open(10,file=fname,form='unformatted',access='stream',action='write')

  write(ws,'(i0)') w
  write(hs,'(i0)') h
  write(ms,'(i0)') maxpix
  write(10) 'P6',SP,trim(ws),SP,trim(hs),SP,trim(ms),SP

  do i=1,h
     do j=1,w
        r=f(i+j+igrnd(-128,127)/rf)
        g=f(i+j+igrnd(-128,127)/rf)
        b=f(i+j+igrnd(-128,127)/rf)
        write(10) r,g,b
     end do
  end do

  close(10)

contains
  
  integer function f(k)
    implicit none
    integer,intent(in) :: k
    f=(sin(real(k)/50.0))**2*maxpix
  end function f

  integer function e(k)
    implicit none
    integer,intent(in) :: k
    e=(cos(real(k)/50.0))**2*maxpix
  end function e

end program mtfort90_test
