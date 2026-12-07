! =====================================================================
!  SYBIL Fortran — constantes et types de base
! =====================================================================
module sybil_types
  use iso_fortran_env, only: int64, int32
  implicit none
  public

  integer, parameter :: i8 = int64

  character(len=*), parameter :: ENGINE_NAME    = 'SYBIL Fortran'
  character(len=*), parameter :: ENGINE_VERSION = '0.5.0'
  character(len=*), parameter :: ENGINE_AUTHOR  = 'SYBIL project'

  ! Couleurs
  integer, parameter :: WHITE = 0, BLACK = 1

  ! Types de pièces ; identifiant de pièce = couleur*6 + type (0..11)
  integer, parameter :: PAWN = 0, KNIGHT = 1, BISHOP = 2, ROOK = 3, QUEEN = 4, KING = 5
  integer, parameter :: EMPTY = 12
  character(len=12), parameter :: PIECE_CHARS = 'PNBRQKpnbrqk'

  ! Droits de roque (bits)
  integer, parameter :: CR_WK = 1, CR_WQ = 2, CR_BK = 4, CR_BQ = 8

  ! Limites
  integer, parameter :: MAXMOVES = 256     ! coups par position
  integer, parameter :: MAXHIST  = 4096    ! demi-coups mémorisés (partie + recherche)

  ! Codage d'un coup (int32) : from (6 bits) | to (6 bits) << 6 | drapeau (4 bits) << 12
  integer, parameter :: F_QUIET = 0, F_DOUBLE = 1, F_KCASTLE = 2, F_QCASTLE = 3
  integer, parameter :: F_CAPTURE = 4, F_EP = 5
  integer, parameter :: F_PROMO = 8        ! 8..11  = promotion N,B,R,Q
  integer, parameter :: F_PROMO_CAP = 12   ! 12..15 = promotion avec prise N,B,R,Q

  character(len=*), parameter :: START_FEN = &
       'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1'

contains

  elemental integer function move_from(m)
    integer, intent(in) :: m
    move_from = iand(m, 63)
  end function

  elemental integer function move_to(m)
    integer, intent(in) :: m
    move_to = iand(ishft(m, -6), 63)
  end function

  elemental integer function move_flag(m)
    integer, intent(in) :: m
    move_flag = iand(ishft(m, -12), 15)
  end function

  elemental integer function encode_move(from, to, flag)
    integer, intent(in) :: from, to, flag
    encode_move = ior(ior(from, ishft(to, 6)), ishft(flag, 12))
  end function

end module sybil_types
