! =====================================================================
!  SYBIL Fortran — base de finales Roi + Pion contre Roi (KPK)
!  Calculée au démarrage par analyse rétrograde (environ 200 000
!  positions, quelques millisecondes) : résultat exact gain / nulle.
!  Convention interne : le camp fort est Blanc, pion sur les colonnes
!  a à d (symétrie), le camp au trait est stm (0 = Blanc, 1 = Noir).
! =====================================================================
module sybil_kpk
  use sybil_types
  implicit none
  private
  public :: kpk_init, kpk_probe

  integer, parameter :: INVALID = 0, UNKNOWN = 1, DRAW = 2, WIN = 4
  ! indice : stm (2) x roi blanc (64) x roi noir (64) x pion (24 : colonnes a-d, rangées 2-7)
  integer, parameter :: KPK_SIZE = 2 * 64 * 64 * 24
  integer(1), allocatable, save :: res(:)
  logical, save :: ready = .false.

contains

  pure integer function idx(stm, wk, bk, psq)
    integer, intent(in) :: stm, wk, bk, psq
    ! psq : case du pion (colonne 0..3, rangée 1..6)
    idx = stm + 2 * (wk + 64 * (bk + 64 * ((psq / 8 - 1) * 4 + mod(psq, 8))))
  end function idx

  pure integer function dist(a, b)
    integer, intent(in) :: a, b
    dist = max(abs(a / 8 - b / 8), abs(mod(a, 8) - mod(b, 8)))
  end function dist

  ! la case s est-elle attaquée par le pion blanc en p ?
  pure logical function pawn_attacks(p, s)
    integer, intent(in) :: p, s
    pawn_attacks = (s / 8 == p / 8 + 1 .and. abs(mod(s, 8) - mod(p, 8)) == 1)
  end function

  subroutine kpk_init()
    integer :: stm, wk, bk, f, r, psq, i, it
    logical :: changed
    if (ready) return
    allocate(res(0:KPK_SIZE - 1))
    ! classification initiale
    do stm = 0, 1
       do wk = 0, 63
          do bk = 0, 63
             do f = 0, 3
                do r = 1, 6
                   psq = r * 8 + f
                   res(idx(stm, wk, bk, psq)) = int(initial(stm, wk, bk, psq), 1)
                end do
             end do
          end do
       end do
    end do
    ! itérations jusqu'à stabilité
    do it = 1, 200
       changed = .false.
       do stm = 0, 1
          do wk = 0, 63
             do bk = 0, 63
                do f = 0, 3
                   do r = 1, 6
                      psq = r * 8 + f
                      i = idx(stm, wk, bk, psq)
                      if (res(i) /= UNKNOWN) cycle
                      res(i) = int(classify(stm, wk, bk, psq), 1)
                      if (res(i) /= UNKNOWN) changed = .true.
                   end do
                end do
             end do
          end do
       end do
       if (.not. changed) exit
    end do
    ! ce qui reste inconnu est nul
    where (res == UNKNOWN) res = int(DRAW, 1)
    ready = .true.
  end subroutine kpk_init

  integer function initial(stm, wk, bk, psq)
    integer, intent(in) :: stm, wk, bk, psq
    integer :: prom, s, d
    if (wk == bk .or. wk == psq .or. bk == psq .or. dist(wk, bk) <= 1) then
       initial = INVALID; return
    end if
    if (stm == 0 .and. pawn_attacks(psq, bk)) then
       initial = INVALID; return               ! roi noir en échec avec les Blancs au trait
    end if
    ! Blancs au trait, pion en 7e : promotion sûre
    if (stm == 0 .and. psq / 8 == 6) then
       prom = psq + 8
       if (prom /= wk .and. prom /= bk) then
          if (dist(bk, prom) > 1 .or. dist(wk, prom) == 1) then
             initial = WIN; return
          end if
       end if
    end if
    if (stm == 1) then
       ! pat, ou pion non défendu pris par le roi noir
       if (dist(bk, psq) == 1 .and. dist(wk, psq) > 1) then
          initial = DRAW; return
       end if
       d = 0
       do s = 0, 63
          if (dist(bk, s) /= 1) cycle
          if (dist(wk, s) <= 1 .or. pawn_attacks(psq, s)) cycle
          d = d + 1
       end do
       if (d == 0) then
          initial = DRAW; return
       end if
    end if
    initial = UNKNOWN
  end function initial

  integer function classify(stm, wk, bk, psq)
    integer, intent(in) :: stm, wk, bk, psq
    integer :: s, v, acc
    if (stm == 0) then
       ! Blancs : gain si un coup mène à un gain ; nulle si tous mènent à la nulle
       acc = 0
       do s = 0, 63
          if (dist(wk, s) /= 1 .or. s == psq .or. dist(s, bk) <= 1) cycle
          v = res(idx(1, s, bk, psq))
          acc = ior(acc, v)
       end do
       if (psq / 8 < 6) then
          if (psq + 8 /= wk .and. psq + 8 /= bk) then
             acc = ior(acc, int(res(idx(1, wk, bk, psq + 8))))
             if (psq / 8 == 1 .and. psq + 16 /= wk .and. psq + 16 /= bk) &
                  acc = ior(acc, int(res(idx(1, wk, bk, psq + 16))))
          end if
       end if
       if (iand(acc, WIN) /= 0) then
          classify = WIN
       else if (iand(acc, UNKNOWN) /= 0) then
          classify = UNKNOWN
       else
          classify = DRAW
       end if
    else
       ! Noirs : nulle si un coup mène à la nulle ; gain blanc si tous mènent au gain
       acc = 0
       do s = 0, 63
          if (dist(bk, s) /= 1 .or. s == psq .or. dist(s, wk) <= 1 .or. pawn_attacks(psq, s)) cycle
          v = res(idx(0, wk, s, psq))
          acc = ior(acc, v)
       end do
       if (iand(acc, DRAW) /= 0) then
          classify = DRAW
       else if (iand(acc, UNKNOWN) /= 0) then
          classify = UNKNOWN
       else
          classify = WIN
       end if
    end if
  end function classify

  ! Résultat exact de K+P contre K. strong = camp du pion, stm = camp au trait.
  ! Retourne .true. si le camp fort gagne.
  pure logical function kpk_probe(strong, stm, wk_in, bk_in, p_in)
    integer, intent(in) :: strong, stm, wk_in, bk_in, p_in
    integer :: wk, bk, p, us
    wk = wk_in; bk = bk_in; p = p_in
    if (strong == BLACK) then
       wk = ieor(wk, 56); bk = ieor(bk, 56); p = ieor(p, 56)
    end if
    us = merge(0, 1, stm == strong)
    if (mod(p, 8) > 3) then
       wk = ieor(wk, 7); bk = ieor(bk, 7); p = ieor(p, 7)
    end if
    kpk_probe = (res(idx(us, wk, bk, p)) == WIN)
  end function kpk_probe

end module sybil_kpk
