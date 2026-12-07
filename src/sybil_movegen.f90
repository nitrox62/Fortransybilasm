! =====================================================================
!  SYBIL Fortran — génération des coups pseudo-légaux, notation UCI
!  La légalité finale est vérifiée par make_move (roi laissé en échec).
! =====================================================================
module sybil_movegen
  use sybil_types
  use iso_c_binding, only: c_int, c_int64_t
  use sybil_bitboards
  use sybil_board
  implicit none
  private
  public :: use_asm_gen, gen_moves, move_to_str, parse_move, sq_name, has_legal_move

  ! génération des coups en assembleur (vérifiée au démarrage)
  logical, save :: use_asm_gen = .false.
  interface
     ! on passe p%pieces : premier champ, donc l'adresse de la position
     pure subroutine asm_gen(p, list, tactical, n) bind(C, name='asm_gen')
       import :: c_int, c_int64_t, MAXMOVES
       integer(c_int64_t), intent(in) :: p(*)
       integer(c_int), intent(out) :: list(MAXMOVES)
       integer(c_int), value :: tactical
       integer(c_int), intent(out) :: n
     end subroutine
  end interface

contains

  ! tactical = .true. : prises et promotions en dame seulement (quiescence)
  pure subroutine gen_moves(p, list, n, tactical)
    type(position_t), intent(in) :: p
    logical, intent(in) :: tactical
    integer, intent(out) :: list(MAXMOVES)
    integer, intent(out) :: n
    integer :: us, them, u6, from, to, fwd, start_rank, promo_rank, pt
    integer(i8) :: own, enemy, occ, b, t

    if (use_asm_gen) then
       call asm_gen(p%pieces, list, merge(1_c_int, 0_c_int, tactical), n)
       return
    end if
    n = 0
    us = p%side; them = 1 - us; u6 = us*6
    own = p%occ(us); enemy = p%occ(them); occ = p%occ(2)

    if (us == WHITE) then
       fwd = 8; start_rank = 1; promo_rank = 7
    else
       fwd = -8; start_rank = 6; promo_rank = 0
    end if

    ! --- pions
    b = p%pieces(u6 + PAWN)
    do while (b /= 0)
       from = trailz(b); b = iand(b, b - 1)
       to = from + fwd
       if (p%board(to) == EMPTY) then
          if (to / 8 == promo_rank) then
             if (tactical) then
                call add(list, n, from, to, F_PROMO + 3)
             else
                call add_promos(list, n, from, to, F_PROMO)
             end if
          else if (.not. tactical) then
             call add(list, n, from, to, F_QUIET)
             if (from / 8 == start_rank) then
                if (p%board(to + fwd) == EMPTY) call add(list, n, from, to + fwd, F_DOUBLE)
             end if
          end if
       end if
       t = iand(pawn_att(from, us), enemy)
       do while (t /= 0)
          to = trailz(t); t = iand(t, t - 1)
          if (to / 8 == promo_rank) then
             if (tactical) then
                call add(list, n, from, to, F_PROMO_CAP + 3)
             else
                call add_promos(list, n, from, to, F_PROMO_CAP)
             end if
          else
             call add(list, n, from, to, F_CAPTURE)
          end if
       end do
       if (p%ep >= 0) then
          if (btest(pawn_att(from, us), p%ep)) call add(list, n, from, p%ep, F_EP)
       end if
    end do

    ! --- pièces
    do pt = KNIGHT, KING
       b = p%pieces(u6 + pt)
       do while (b /= 0)
          from = trailz(b); b = iand(b, b - 1)
          select case (pt)
          case (KNIGHT); t = knight_att(from)
          case (BISHOP); t = bishop_attacks(from, occ)
          case (ROOK);   t = rook_attacks(from, occ)
          case (QUEEN);  t = queen_attacks(from, occ)
          case default;  t = king_att(from)
          end select
          if (tactical) then
             t = iand(t, enemy)
          else
             t = iand(t, not(own))
          end if
          do while (t /= 0)
             to = trailz(t); t = iand(t, t - 1)
             if (btest(enemy, to)) then
                call add(list, n, from, to, F_CAPTURE)
             else
                call add(list, n, from, to, F_QUIET)
             end if
          end do
       end do
    end do

    ! --- roques (la case d'arrivée est contrôlée par make_move)
    if (tactical) return
    if (us == WHITE) then
       if (iand(p%castle, CR_WK) /= 0) then
          if (p%board(5) == EMPTY .and. p%board(6) == EMPTY) then
             if (.not. is_attacked(p, 4, them) .and. .not. is_attacked(p, 5, them)) &
                  call add(list, n, 4, 6, F_KCASTLE)
          end if
       end if
       if (iand(p%castle, CR_WQ) /= 0) then
          if (p%board(1) == EMPTY .and. p%board(2) == EMPTY .and. p%board(3) == EMPTY) then
             if (.not. is_attacked(p, 4, them) .and. .not. is_attacked(p, 3, them)) &
                  call add(list, n, 4, 2, F_QCASTLE)
          end if
       end if
    else
       if (iand(p%castle, CR_BK) /= 0) then
          if (p%board(61) == EMPTY .and. p%board(62) == EMPTY) then
             if (.not. is_attacked(p, 60, them) .and. .not. is_attacked(p, 61, them)) &
                  call add(list, n, 60, 62, F_KCASTLE)
          end if
       end if
       if (iand(p%castle, CR_BQ) /= 0) then
          if (p%board(57) == EMPTY .and. p%board(58) == EMPTY .and. p%board(59) == EMPTY) then
             if (.not. is_attacked(p, 60, them) .and. .not. is_attacked(p, 59, them)) &
                  call add(list, n, 60, 58, F_QCASTLE)
          end if
       end if
    end if

  end subroutine gen_moves

  pure subroutine add(list, n, f, t2, fl)
    integer, intent(inout) :: list(MAXMOVES), n
    integer, intent(in) :: f, t2, fl
    n = n + 1
    list(n) = ior(ior(f, ishft(t2, 6)), ishft(fl, 12))
  end subroutine add

  pure subroutine add_promos(list, n, f, t2, base)
    integer, intent(inout) :: list(MAXMOVES), n
    integer, intent(in) :: f, t2, base
    call add(list, n, f, t2, base + 3)   ! dame en premier
    call add(list, n, f, t2, base + 0)
    call add(list, n, f, t2, base + 2)
    call add(list, n, f, t2, base + 1)
  end subroutine add_promos

  ! ------------------------------------------------------------------
  function sq_name(sq) result(s)
    integer, intent(in) :: sq
    character(len=2) :: s
    s = achar(97 + mod(sq, 8)) // achar(49 + sq / 8)
  end function

  function move_to_str(m) result(s)
    integer, intent(in) :: m
    character(len=5) :: s
    character(len=4), parameter :: PROMO = 'nbrq'
    integer :: flag
    if (m == 0) then
       s = '0000'
       return
    end if
    flag = ishft(m, -12)
    s = sq_name(iand(m, 63)) // sq_name(iand(ishft(m, -6), 63))
    if (flag >= F_PROMO) s(5:5) = PROMO(iand(flag, 3) + 1:iand(flag, 3) + 1)
  end function move_to_str

  ! Convertit "e2e4" / "e7e8q" en coup légal ; 0 si illégal
  integer function parse_move(p, str)
    type(position_t), intent(inout) :: p
    character(len=*), intent(in) :: str
    integer :: list(MAXMOVES), n, i
    character(len=5) :: s
    s = adjustl(str)
    parse_move = 0
    call gen_moves(p, list, n, .false.)
    do i = 1, n
       if (move_to_str(list(i)) == s) then
          if (make_move(p, list(i))) then
             call unmake_move(p)
             parse_move = list(i)
          end if
          return
       end if
    end do
  end function parse_move

  logical function has_legal_move(p)
    type(position_t), intent(inout) :: p
    integer :: list(MAXMOVES), n, i
    call gen_moves(p, list, n, .false.)
    has_legal_move = .false.
    do i = 1, n
       if (make_move(p, list(i))) then
          call unmake_move(p)
          has_legal_move = .true.
          return
       end if
    end do
  end function has_legal_move

end module sybil_movegen
