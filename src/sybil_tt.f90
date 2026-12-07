! =====================================================================
!  SYBIL Fortran — table de transposition partagée entre les fils
!  Chaque entrée = 2 entiers 64 bits : (clé XOR données, données).
!  Données : coup (16 bits) | score+32768 (16) | profondeur+1 (8) |
!            borne (2) | âge (5).
!  Accès sans verrou : une entrée déchirée par deux fils est détectée
!  par le contrôle XOR et simplement ignorée.
! =====================================================================
module sybil_tt
  use sybil_types
  implicit none
  private
  public :: tt_resize, tt_clear, tt_probe, tt_store, tt_new_search, tt_hashfull, tt_mb
  public :: TT_NONE, TT_EXACT, TT_LOWER, TT_UPPER

  integer, parameter :: TT_NONE = 0, TT_EXACT = 1, TT_LOWER = 2, TT_UPPER = 3

  integer(i8), allocatable, save :: tt_k(:), tt_d(:)
  integer(i8), save :: tt_mask = 0
  integer, save :: tt_age = 0, tt_mb = 0

contains

  subroutine tt_resize(mb)
    integer, intent(in) :: mb
    integer(i8) :: n, want
    want = int(max(mb, 1), i8) * 1048576_i8 / 16_i8
    n = 1
    do while (n * 2 <= want)
       n = n * 2
    end do
    if (allocated(tt_k)) deallocate(tt_k, tt_d)
    allocate(tt_k(0:n-1), tt_d(0:n-1))
    tt_mask = n - 1
    tt_mb = mb
    call tt_clear()
  end subroutine tt_resize

  subroutine tt_clear()
    tt_k = 0; tt_d = 0
    tt_age = 0
  end subroutine

  subroutine tt_new_search()
    tt_age = mod(tt_age + 1, 32)
  end subroutine

  logical function tt_probe(key, move, score, depth, bound)
    integer(i8), intent(in) :: key
    integer, intent(out) :: move, score, depth, bound
    integer(i8) :: i, k, d, b
    integer :: e
    b = iand(key, tt_mask - 1)        ! paire d'entrées (indice pair)
    d = 0
    do e = 0, 1
       i = b + e
       !$omp atomic read
       d = tt_d(i)
       !$omp atomic read
       k = tt_k(i)
       if (d /= 0 .and. ieor(k, d) == key) exit
       d = 0
    end do
    if (d /= 0) then
       move  = int(iand(d, 65535_i8))
       score = int(iand(ishft(d, -16), 65535_i8)) - 32768
       depth = int(iand(ishft(d, -32), 255_i8)) - 1
       bound = int(iand(ishft(d, -40), 3_i8))
       tt_probe = .true.
    else
       move = 0; score = 0; depth = -1; bound = TT_NONE
       tt_probe = .false.
    end if
  end function tt_probe

  subroutine tt_store(key, move, score, depth, bound)
    integer(i8), intent(in) :: key
    integer, intent(in) :: move, score, depth, bound
    integer(i8) :: i, k, d, nd, b, dd(0:1), kk(0:1)
    integer :: old_depth, old_age, mv, e, worst, val(0:1)
    logical :: same
    b = iand(key, tt_mask - 1)
    same = .false.
    i = b
    do e = 0, 1
       !$omp atomic read
       dd(e) = tt_d(b + e)
       !$omp atomic read
       kk(e) = tt_k(b + e)
       if (dd(e) /= 0 .and. ieor(kk(e), dd(e)) == key) then
          same = .true.
          i = b + e
          exit
       end if
    end do
    if (.not. same) then
       ! remplacer l'entrée la moins précieuse : vide, ancienne, ou la moins profonde
       do e = 0, 1
          if (dd(e) == 0) then
             val(e) = -1000
          else
             val(e) = int(iand(ishft(dd(e), -32), 255_i8)) - 1
             if (int(iand(ishft(dd(e), -42), 31_i8)) /= tt_age) val(e) = val(e) - 100
          end if
       end do
       worst = 0
       if (val(1) < val(0)) worst = 1
       i = b + worst
    end if
    d = dd(i - b)
    old_depth = int(iand(ishft(d, -32), 255_i8)) - 1
    old_age = int(iand(ishft(d, -42), 31_i8))
    if (same .and. old_age == tt_age .and. depth < old_depth - 2 .and. bound /= TT_EXACT) return
    mv = move
    if (mv == 0 .and. same) mv = int(iand(d, 65535_i8))
    nd = ior(ior(ior(ior(int(mv, i8), ishft(int(score + 32768, i8), 16)), &
         ishft(int(max(-1, min(depth, 250)) + 1, i8), 32)), ishft(int(bound, i8), 40)), &
         ishft(int(tt_age, i8), 42))
    !$omp atomic write
    tt_d(i) = nd
    !$omp atomic write
    tt_k(i) = ieor(key, nd)
  end subroutine tt_store

  ! Remplissage pour 1000 (échantillon des 1000 premières entrées)
  integer function tt_hashfull()
    integer(i8) :: i
    tt_hashfull = 0
    do i = 0, min(999_i8, tt_mask)
       if (tt_d(i) /= 0 .and. int(iand(ishft(tt_d(i), -42), 31_i8)) == tt_age) &
            tt_hashfull = tt_hashfull + 1
    end do
  end function tt_hashfull

end module sybil_tt
