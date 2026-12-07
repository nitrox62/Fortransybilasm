program gen_check
  use sybil_types
  use sybil_bitboards
  use sybil_zobrist
  use sybil_evaltab
  use sybil_board
  use sybil_movegen
  implicit none
  type(position_t), allocatable :: p
  integer :: la(MAXMOVES), lb(MAXMOVES), na, nb, g, k, m, bad, tot, n, list(MAXMOVES), mode
  logical :: ok, legal
  real :: r
  call bb_init(); call zobrist_init(); call evaltab_init(); call board_init()
  allocate(p)
  bad = 0; tot = 0
  do g = 1, 3000
     call set_fen(p, START_FEN, ok)
     do k = 1, 200
        do mode = 0, 1
           use_asm_gen = .false.; call gen_moves(p, la, na, mode == 1)
           use_asm_gen = .true.;  call gen_moves(p, lb, nb, mode == 1)
           tot = tot + 1
           if (na /= nb) then
              bad = bad + 1
           else if (any(sorted(la(1:na)) /= sorted(lb(1:nb)))) then
              bad = bad + 1
           end if
        end do
        use_asm_gen = .false.; call gen_moves(p, list, n, .false.)
        legal = .false.
        do m = 1, 40
           if (n == 0) exit
           call random_number(r)
           if (make_move(p, list(1 + int(r * n)))) then
              legal = .true.; exit
           end if
        end do
        if (.not. legal .or. p%hist_len > 3000) exit
     end do
  end do
  print '(A,I0,A,I0)', 'listes comparées : ', tot, '   différences : ', bad
contains
  function sorted(a) result(b)
    integer, intent(in) :: a(:)
    integer :: b(size(a)), i, j, t
    b = a
    do i = 2, size(b)
       t = b(i); j = i - 1
       do while (j >= 1)
          if (b(j) <= t) exit
          b(j + 1) = b(j); j = j - 1
       end do
       b(j + 1) = t
    end do
  end function
end program gen_check
