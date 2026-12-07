! =====================================================================
!  SYBIL Fortran — bitboards, tables d'attaque, magic bitboards
!  Case a1 = 0, b1 = 1, ..., h8 = 63. Bit n du int64 = case n.
!  Les nombres magiques sont recherchés au démarrage (graine fixe,
!  donc résultat reproductible).
! =====================================================================
module sybil_bitboards
  use sybil_types
  use iso_c_binding, only: c_int, c_int64_t, c_int32_t
  implicit none
  private

  public :: bb_init, rook_attacks, bishop_attacks, queen_attacks
  public :: knight_att, king_att, pawn_att, rook_attacks_magic, bishop_attacks_magic

  integer(i8), save :: knight_att(0:63), king_att(0:63)
  integer(i8), save :: pawn_att(0:63, 0:1)      ! (case, couleur du pion)

  integer(i8), save :: rook_mask(0:63), rook_magic(0:63)
  integer(i8), save :: bishop_mask(0:63), bishop_magic(0:63)
  integer, save :: rook_shift(0:63), bishop_shift(0:63)
  integer(i8), allocatable, save :: rook_table(:, :), bishop_table(:, :)

  logical, save :: initialized = .false.
#ifdef PEXT
  ! Tables pour les attaques par PEXT (lues directement par l'assembleur)
  integer(c_int64_t), bind(C, name='sy_rmask') :: sy_rmask(0:63)
  integer(c_int64_t), bind(C, name='sy_bmask') :: sy_bmask(0:63)
  integer(c_int32_t), bind(C, name='sy_roff')  :: sy_roff(0:63)
  integer(c_int32_t), bind(C, name='sy_boff')  :: sy_boff(0:63)
  integer(c_int64_t), bind(C, name='sy_rtab')  :: sy_rtab(0:102399)
  integer(c_int64_t), bind(C, name='sy_btab')  :: sy_btab(0:5247)
  integer(c_int64_t), bind(C, name='sy_knight') :: sy_knight(0:63)
  integer(c_int64_t), bind(C, name='sy_king')   :: sy_king(0:63)
  integer(c_int64_t), bind(C, name='sy_pawn')   :: sy_pawn(0:127)
  interface
     pure function asm_rook(sq, occ) bind(C, name='sybil_rook_pext') result(a)
       import :: c_int, c_int64_t
       integer(c_int), value :: sq
       integer(c_int64_t), value :: occ
       integer(c_int64_t) :: a
     end function
     pure function asm_bishop(sq, occ) bind(C, name='sybil_bishop_pext') result(a)
       import :: c_int, c_int64_t
       integer(c_int), value :: sq
       integer(c_int64_t), value :: occ
       integer(c_int64_t) :: a
     end function
  end interface
#endif
  integer(i8), save :: rng_state = 88172645463325252_i8

contains

  subroutine bb_init()
    integer :: sq
    if (initialized) return
    allocate(rook_table(0:4095, 0:63), bishop_table(0:511, 0:63))
    call init_leapers()
    do sq = 0, 63
       call find_magic(sq, .true.)
       call find_magic(sq, .false.)
    end do
#ifdef PEXT
    call init_pext()
#endif
    initialized = .true.
  end subroutine bb_init

  ! ------------------------------------------------------------------
  subroutine set_if(b, f, r)
    integer(i8), intent(inout) :: b
    integer, intent(in) :: f, r
    if (f >= 0 .and. f <= 7 .and. r >= 0 .and. r <= 7) b = ibset(b, r*8 + f)
  end subroutine

  subroutine init_leapers()
    integer :: sq, f, r, k
    integer, parameter :: kdf(8) = [1, 2, 2, 1, -1, -2, -2, -1]
    integer, parameter :: kdr(8) = [2, 1, -1, -2, -2, -1, 1, 2]
    integer, parameter :: gdf(8) = [1, 1, 1, 0, -1, -1, -1, 0]
    integer, parameter :: gdr(8) = [1, 0, -1, -1, -1, 0, 1, 1]
    do sq = 0, 63
       f = mod(sq, 8); r = sq / 8
       knight_att(sq) = 0; king_att(sq) = 0
       pawn_att(sq, WHITE) = 0; pawn_att(sq, BLACK) = 0
       do k = 1, 8
          call set_if(knight_att(sq), f + kdf(k), r + kdr(k))
          call set_if(king_att(sq),   f + gdf(k), r + gdr(k))
       end do
       call set_if(pawn_att(sq, WHITE), f - 1, r + 1)
       call set_if(pawn_att(sq, WHITE), f + 1, r + 1)
       call set_if(pawn_att(sq, BLACK), f - 1, r - 1)
       call set_if(pawn_att(sq, BLACK), f + 1, r - 1)
    end do
  end subroutine init_leapers

  ! ------------------------------------------------------------------
  ! Attaques de référence (lentes) : utilisées seulement à l'initialisation
  function slide_attacks(sq, occ, rook) result(a)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    logical, intent(in) :: rook
    integer(i8) :: a
    integer :: d, f, r, df, dr, s
    integer, parameter :: rdf(4) = [1, -1, 0, 0], rdr(4) = [0, 0, 1, -1]
    integer, parameter :: bdf(4) = [1, 1, -1, -1], bdr(4) = [1, -1, 1, -1]
    a = 0
    do d = 1, 4
       if (rook) then
          df = rdf(d); dr = rdr(d)
       else
          df = bdf(d); dr = bdr(d)
       end if
       f = mod(sq, 8) + df; r = sq / 8 + dr
       do while (f >= 0 .and. f <= 7 .and. r >= 0 .and. r <= 7)
          s = r*8 + f
          a = ibset(a, s)
          if (btest(occ, s)) exit
          f = f + df; r = r + dr
       end do
    end do
  end function slide_attacks

  ! Masque d'occupation pertinente (bords exclus)
  function slide_mask(sq, rook) result(a)
    integer, intent(in) :: sq
    logical, intent(in) :: rook
    integer(i8) :: a
    integer :: d, f, r, df, dr
    integer, parameter :: rdf(4) = [1, -1, 0, 0], rdr(4) = [0, 0, 1, -1]
    integer, parameter :: bdf(4) = [1, 1, -1, -1], bdr(4) = [1, -1, 1, -1]
    a = 0
    do d = 1, 4
       if (rook) then
          df = rdf(d); dr = rdr(d)
       else
          df = bdf(d); dr = bdr(d)
       end if
       f = mod(sq, 8) + df; r = sq / 8 + dr
       do while (on_board(f + df, r + dr) .and. on_board(f, r))
          a = ibset(a, r*8 + f)
          f = f + df; r = r + dr
       end do
    end do
  end function slide_mask

  pure logical function on_board(f, r)
    integer, intent(in) :: f, r
    on_board = (f >= 0 .and. f <= 7 .and. r >= 0 .and. r <= 7)
  end function

  ! xorshift64* (multiplication modulo 2^64 : compiler avec -fwrapv)
  function rand64() result(r)
    integer(i8) :: r, x
    x = rng_state
    x = ieor(x, ishft(x, -12))
    x = ieor(x, ishft(x, 25))
    x = ieor(x, ishft(x, -27))
    rng_state = x
    r = x * 2685821657736338717_i8
  end function rand64

  subroutine find_magic(sq, rook)
    integer, intent(in) :: sq
    logical, intent(in) :: rook
    integer(i8) :: mask, sub, magic
    integer(i8), allocatable :: occs(:), atts(:), used(:)
    integer, allocatable :: epoch(:)
    integer :: bits, n, k, shift, idx, trial
    logical :: ok

    mask = slide_mask(sq, rook)
    bits = popcnt(mask)
    n = 2**bits
    allocate(occs(n), atts(n), used(0:n-1), epoch(0:n-1))
    sub = 0; k = 0
    do
       k = k + 1
       occs(k) = sub
       atts(k) = slide_attacks(sq, sub, rook)
       sub = iand(sub - mask, mask)
       if (sub == 0) exit
    end do
    shift = 64 - bits
    epoch = 0
    trial = 0
    do
       trial = trial + 1
       magic = iand(iand(rand64(), rand64()), rand64())
       if (popcnt(ishft(mask * magic, -56)) < 6) cycle
       ok = .true.
       do k = 1, n
          idx = int(ishft(occs(k) * magic, -shift))
          if (epoch(idx) /= trial) then
             epoch(idx) = trial
             used(idx) = atts(k)
          else if (used(idx) /= atts(k)) then
             ok = .false.
             exit
          end if
       end do
       if (ok) exit
    end do
    if (rook) then
       rook_mask(sq) = mask; rook_magic(sq) = magic; rook_shift(sq) = shift
       do k = 1, n
          rook_table(int(ishft(occs(k) * magic, -shift)), sq) = atts(k)
       end do
    else
       bishop_mask(sq) = mask; bishop_magic(sq) = magic; bishop_shift(sq) = shift
       do k = 1, n
          bishop_table(int(ishft(occs(k) * magic, -shift)), sq) = atts(k)
       end do
    end if
    deallocate(occs, atts, used, epoch)
  end subroutine find_magic

  ! ------------------------------------------------------------------
#ifdef PEXT
  ! PEXT logiciel : sert seulement à remplir les tables au démarrage
  pure integer(i8) function soft_pext(x, mask)
    integer(i8), intent(in) :: x, mask
    integer(i8) :: m
    integer :: k
    soft_pext = 0; m = mask; k = 0
    do while (m /= 0)
       if (btest(x, trailz(m))) soft_pext = ibset(soft_pext, k)
       k = k + 1
       m = iand(m, m - 1)
    end do
  end function soft_pext

  subroutine init_pext()
    integer :: sq, n, k, offr, offb
    integer(i8) :: sub, mask
    offr = 0; offb = 0
    do sq = 0, 63
       sy_knight(sq) = knight_att(sq); sy_king(sq) = king_att(sq)
       sy_pawn(sq) = pawn_att(sq, WHITE); sy_pawn(64 + sq) = pawn_att(sq, BLACK)
    end do
    do sq = 0, 63
       mask = slide_mask(sq, .true.)
       sy_rmask(sq) = mask; sy_roff(sq) = offr
       sub = 0
       do
          sy_rtab(offr + soft_pext(sub, mask)) = slide_attacks(sq, sub, .true.)
          sub = iand(sub - mask, mask)
          if (sub == 0) exit
       end do
       offr = offr + 2**popcnt(mask)
       mask = slide_mask(sq, .false.)
       sy_bmask(sq) = mask; sy_boff(sq) = offb
       sub = 0
       do
          sy_btab(offb + soft_pext(sub, mask)) = slide_attacks(sq, sub, .false.)
          sub = iand(sub - mask, mask)
          if (sub == 0) exit
       end do
       offb = offb + 2**popcnt(mask)
    end do
    n = offr; k = offb
  end subroutine init_pext

  pure integer(i8) function rook_attacks(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    rook_attacks = asm_rook(int(sq, c_int), occ)
  end function

  pure integer(i8) function bishop_attacks(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    bishop_attacks = asm_bishop(int(sq, c_int), occ)
  end function
#else
  pure integer(i8) function rook_attacks(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    rook_attacks = rook_attacks_magic(sq, occ)
  end function

  pure integer(i8) function bishop_attacks(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    bishop_attacks = bishop_attacks_magic(sq, occ)
  end function
#endif

  pure integer(i8) function rook_attacks_magic(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    rook_attacks_magic = rook_table(int(ishft(iand(occ, rook_mask(sq)) * rook_magic(sq), &
         -rook_shift(sq))), sq)
  end function

  pure integer(i8) function bishop_attacks_magic(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    bishop_attacks_magic = bishop_table(int(ishft(iand(occ, bishop_mask(sq)) * bishop_magic(sq), &
         -bishop_shift(sq))), sq)
  end function

  pure integer(i8) function queen_attacks(sq, occ)
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    queen_attacks = ior(rook_attacks(sq, occ), bishop_attacks(sq, occ))
  end function

end module sybil_bitboards
