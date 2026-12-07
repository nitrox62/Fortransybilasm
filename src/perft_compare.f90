! Comparaison des trois perft : Fortran complet (moteur), Fortran « lite »,
! assembleur écrit à la main (même algorithme que lite).
program perft_compare
  use sybil_types
  use sybil_bitboards
  use sybil_zobrist
  use sybil_evaltab
  use sybil_board
  use sybil_eval
  use sybil_perft
  use sybil_lite
  use iso_fortran_env, only: output_unit
  implicit none
  character(len=100) :: fens(6)
  integer :: depths(6), i, k
  type(position_t), allocatable :: p
  type(lite_t) :: l
  integer(i8) :: n(3), t0, t1, rate, tot(3), tim(3)
  logical :: ok
  real(8) :: s
  fens(1) = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1'; depths(1) = 6
  fens(2) = 'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1'; depths(2) = 5
  fens(3) = '8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1'; depths(3) = 7
  fens(4) = 'r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1'; depths(4) = 5
  fens(5) = 'rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8'; depths(5) = 5
  fens(6) = 'r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P3/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10'; depths(6) = 5
  call bb_init(); call zobrist_init(); call evaltab_init(); call board_init(); call eval_init()
  allocate(p)
  perft_threads = 1
  tot = 0; tim = 0
  write(output_unit, '(A)') 'position          profondeur   Fortran complet     Fortran lite        assembleur'
  do i = 1, 6
     call set_fen(p, trim(fens(i)), ok)
     l = lite_from(p)
     do k = 1, 3
        call system_clock(t0, rate)
        select case (k)
        case (1); n(k) = perft(p, depths(i))
        case (2); n(k) = lite_perft(l, depths(i))
        case (3); n(k) = asm_perft(l, depths(i))
        end select
        call system_clock(t1)
        tot(k) = tot(k) + n(k); tim(k) = tim(k) + (t1 - t0) * 1000 / rate
     end do
     write(output_unit, '(I2,16X,I2,3(5X,I14))') i, depths(i), n
     if (n(1) /= n(2) .or. n(1) /= n(3)) write(output_unit, '(A)') '   *** ECART ***'
  end do
  do k = 1, 3
     s = real(tim(k), 8) / 1000d0
     write(output_unit, '(A20, I12, " noeuds  ", F8.2, " s  ", F8.1, " M noeuds/s")') &
          trim(merge('Fortran complet     ', merge('Fortran lite        ', 'assembleur          ', k == 2), k == 1)), &
          tot(k), s, real(tot(k), 8) / s / 1d6
  end do
end program perft_compare
