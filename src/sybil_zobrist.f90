! =====================================================================
!  SYBIL Fortran — clés de hachage Zobrist (splitmix64, graine fixe)
! =====================================================================
module sybil_zobrist
  use sybil_types
  implicit none
  private
  public :: zobrist_init, z_piece, z_side, z_castle, z_ep

  integer(i8), save :: z_piece(0:11, 0:63), z_side, z_castle(0:15), z_ep(0:7)
  integer(i8), save :: sm_state = 20261203_i8

contains

  function splitmix64() result(z)
    integer(i8) :: z
    sm_state = sm_state - 7046029254386353131_i8          ! + 0x9E3779B97F4A7C15
    z = sm_state
    z = ieor(z, ishft(z, -30)) * (-4658895280553007687_i8) ! 0xBF58476D1CE4E5B9
    z = ieor(z, ishft(z, -27)) * (-7723592293110705685_i8) ! 0x94D049BB133111EB
    z = ieor(z, ishft(z, -31))
  end function splitmix64

  subroutine zobrist_init()
    integer :: p, s, i
    do p = 0, 11
       do s = 0, 63
          z_piece(p, s) = splitmix64()
       end do
    end do
    z_side = splitmix64()
    z_castle(0) = 0
    do i = 1, 15
       z_castle(i) = splitmix64()
    end do
    do i = 0, 7
       z_ep(i) = splitmix64()
    end do
  end subroutine zobrist_init

end module sybil_zobrist
