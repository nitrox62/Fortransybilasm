! =====================================================================
!  SYBIL — noyau perft « lite » en Fortran : exactement le même
!  algorithme et la même représentation que sybil_core.asm (copie de
!  la position à chaque coup, sans hachage ni évaluation), pour
!  comparer à armes égales Fortran compilé et assembleur écrit à la main.
! =====================================================================
module sybil_lite
  use sybil_types
  use sybil_bitboards
  use sybil_board, only: position_t
  use iso_c_binding
  implicit none
  private
  public :: lite_t, lite_from, lite_perft, asm_perft

  type, bind(C) :: lite_t
     integer(c_int64_t) :: pc(0:11)
     integer(c_int64_t) :: occ(0:2)
     integer(c_int8_t)  :: brd(0:63)
     integer(c_int32_t) :: side, castle, ep
  end type lite_t

  interface
     function asm_perft(p, depth) bind(C, name='asm_perft') result(n)
       import :: lite_t, c_int, c_int64_t
       type(lite_t), intent(in) :: p
       integer(c_int), value :: depth
       integer(c_int64_t) :: n
     end function
  end interface

  integer, parameter :: CMASK(0:63) = [13,15,15,15,12,15,15,14, spread(15, 1, 48), &
       7,15,15,15,3,15,15,11]

contains

  function lite_from(p) result(l)
    type(position_t), intent(in) :: p
    type(lite_t) :: l
    l%pc = p%pieces; l%occ = p%occ
    l%brd = int(p%board, c_int8_t)
    l%side = p%side; l%castle = p%castle; l%ep = p%ep
  end function lite_from

  pure logical function attacked(l, sq, by)
    type(lite_t), intent(in) :: l
    integer, intent(in) :: sq, by
    integer :: b6
    b6 = by * 6
    attacked = .true.
    if (iand(pawn_att(sq, 1 - by), l%pc(b6)) /= 0) return
    if (iand(knight_att(sq), l%pc(b6 + 1)) /= 0) return
    if (iand(king_att(sq), l%pc(b6 + 5)) /= 0) return
    if (iand(bishop_attacks_magic(sq, l%occ(2)), ior(l%pc(b6 + 2), l%pc(b6 + 4))) /= 0) return
    if (iand(rook_attacks_magic(sq, l%occ(2)), ior(l%pc(b6 + 3), l%pc(b6 + 4))) /= 0) return
    attacked = .false.
  end function attacked

  pure subroutine gen(l, list, n)
    type(lite_t), intent(in) :: l
    integer, intent(out) :: list(256), n
    integer :: us, from, to, pt, fwd, prom, start
    integer(i8) :: b, t, own, enemy
    n = 0
    us = l%side
    own = l%occ(us); enemy = l%occ(1 - us)
    if (us == WHITE) then
       fwd = 8; prom = 7; start = 1
    else
       fwd = -8; prom = 0; start = 6
    end if
    b = l%pc(us*6)
    do while (b /= 0)
       from = trailz(b); b = iand(b, b - 1)
       to = from + fwd
       if (l%brd(to) == 12) then
          if (to / 8 == prom) then
             call promos(list, n, from, to, 8)
          else
             call addm(list, n, from, to, 0)
             if (from / 8 == start) then
                if (l%brd(to + fwd) == 12) call addm(list, n, from, to + fwd, 1)
             end if
          end if
       end if
       t = pawn_att(from, us)
       if (l%ep >= 0) then
          if (btest(t, l%ep)) call addm(list, n, from, l%ep, 5)
       end if
       t = iand(t, enemy)
       do while (t /= 0)
          to = trailz(t); t = iand(t, t - 1)
          if (to / 8 == prom) then
             call promos(list, n, from, to, 12)
          else
             call addm(list, n, from, to, 4)
          end if
       end do
    end do
    do pt = 1, 5
       b = l%pc(us*6 + pt)
       do while (b /= 0)
          from = trailz(b); b = iand(b, b - 1)
          select case (pt)
          case (1); t = knight_att(from)
          case (2); t = bishop_attacks_magic(from, l%occ(2))
          case (3); t = rook_attacks_magic(from, l%occ(2))
          case (4); t = ior(rook_attacks_magic(from, l%occ(2)), bishop_attacks_magic(from, l%occ(2)))
          case default; t = king_att(from)
          end select
          t = iand(t, not(own))
          do while (t /= 0)
             to = trailz(t); t = iand(t, t - 1)
             if (btest(enemy, to)) then
                call addm(list, n, from, to, 4)
             else
                call addm(list, n, from, to, 0)
             end if
          end do
       end do
    end do
    if (us == WHITE) then
       if (iand(l%castle, 1) /= 0 .and. l%brd(5) == 12 .and. l%brd(6) == 12) then
          if (.not. attacked(l, 4, 1) .and. .not. attacked(l, 5, 1)) call addm(list, n, 4, 6, 2)
       end if
       if (iand(l%castle, 2) /= 0 .and. l%brd(1) == 12 .and. l%brd(2) == 12 .and. l%brd(3) == 12) then
          if (.not. attacked(l, 4, 1) .and. .not. attacked(l, 3, 1)) call addm(list, n, 4, 2, 3)
       end if
    else
       if (iand(l%castle, 4) /= 0 .and. l%brd(61) == 12 .and. l%brd(62) == 12) then
          if (.not. attacked(l, 60, 0) .and. .not. attacked(l, 61, 0)) call addm(list, n, 60, 62, 2)
       end if
       if (iand(l%castle, 8) /= 0 .and. l%brd(57) == 12 .and. l%brd(58) == 12 .and. l%brd(59) == 12) then
          if (.not. attacked(l, 60, 0) .and. .not. attacked(l, 59, 0)) call addm(list, n, 60, 58, 3)
       end if
    end if
  end subroutine gen

  pure subroutine addm(list, n, f, t2, fl)
    integer, intent(inout) :: list(256), n
    integer, intent(in) :: f, t2, fl
    n = n + 1
    list(n) = ior(ior(f, ishft(t2, 6)), ishft(fl, 12))
  end subroutine addm

  pure subroutine promos(list, n, f, t2, base)
    integer, intent(inout) :: list(256), n
    integer, intent(in) :: f, t2, base
    call addm(list, n, f, t2, base + 3); call addm(list, n, f, t2, base)
    call addm(list, n, f, t2, base + 2); call addm(list, n, f, t2, base + 1)
  end subroutine promos

  pure subroutine toggle(l, pc, sq)
    type(lite_t), intent(inout) :: l
    integer, intent(in) :: pc, sq
    integer(i8) :: bit
    bit = ishft(1_i8, sq)
    l%pc(pc) = ieor(l%pc(pc), bit)
    l%occ(pc / 6) = ieor(l%occ(pc / 6), bit)
    l%occ(2) = ieor(l%occ(2), bit)
  end subroutine toggle

  ! joue le coup sur la copie ; légal ?
  logical function domove(l, m)
    type(lite_t), intent(inout) :: l
    integer, intent(in) :: m
    integer :: from, to, flag, us, pc, cp, capsq, newpc, rk, eps
    from = iand(m, 63); to = iand(ishft(m, -6), 63); flag = ishft(m, -12)
    us = l%side
    pc = l%brd(from)
    l%ep = -1
    if (flag == F_EP) then
       capsq = merge(to - 8, to + 8, us == WHITE)
       cp = l%brd(capsq)
       call toggle(l, cp, capsq)
       l%brd(capsq) = 12
    else if (iand(flag, 4) /= 0) then
       cp = l%brd(to)
       call toggle(l, cp, to)
    end if
    call toggle(l, pc, from)
    l%brd(from) = 12
    newpc = pc
    if (flag >= F_PROMO) newpc = us*6 + iand(flag, 3) + 1
    call toggle(l, newpc, to)
    l%brd(to) = int(newpc, c_int8_t)
    if (flag == F_KCASTLE .or. flag == F_QCASTLE) then
       rk = us*6 + ROOK
       if (flag == F_KCASTLE) then
          call toggle(l, rk, from + 3); l%brd(from + 3) = 12
          call toggle(l, rk, from + 1); l%brd(from + 1) = int(rk, c_int8_t)
       else
          call toggle(l, rk, from - 4); l%brd(from - 4) = 12
          call toggle(l, rk, from - 1); l%brd(from - 1) = int(rk, c_int8_t)
       end if
    else if (flag == F_DOUBLE) then
       eps = (from + to) / 2
       if (iand(pawn_att(eps, us), l%pc((1 - us)*6)) /= 0) l%ep = eps
    end if
    l%castle = iand(iand(l%castle, CMASK(from)), CMASK(to))
    l%side = 1 - us
    domove = .not. attacked(l, trailz(l%pc(us*6 + KING)), 1 - us)
  end function domove

  recursive function lite_perft(l, depth) result(nodes)
    type(lite_t), intent(in) :: l
    integer, intent(in) :: depth
    integer(i8) :: nodes
    integer :: list(256), n, i
    type(lite_t) :: c
    nodes = 0
    if (depth == 0) then
       nodes = 1
       return
    end if
    call gen(l, list, n)
    do i = 1, n
       c = l
       if (domove(c, list(i))) then
          if (depth == 1) then
             nodes = nodes + 1
          else
             nodes = nodes + lite_perft(c, depth - 1)
          end if
       end if
    end do
  end function lite_perft

end module sybil_lite
