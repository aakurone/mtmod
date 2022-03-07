program huuuge

  implicit none
  integer(4) :: i4
  integer(8) :: i8
  integer(16) :: i16

  print *,huge(i4),huge(i8),huge(i16)
  print *,2_4**31-1,2_8**63-1,2_16**127-1

end program huuuge
