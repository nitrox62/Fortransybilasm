! =====================================================================
!  SYBIL Fortran — programme principal
!    sybil                 -> mode UCI (stdin/stdout)
!    sybil perft-suite     -> suite de validation rapide
!    sybil perft-suite full-> suite complète (plusieurs minutes)
!    sybil perft N [FEN]   -> perft divide
!    sybil bench           -> mesure de vitesse
!    sybil version
! =====================================================================
program sybil_main
  use sybil_types
  use sybil_bitboards
  use sybil_zobrist
  use sybil_board
  use sybil_evaltab
  use sybil_eval
  use sybil_perft
  use sybil_tt
  use sybil_uci
  use sybil_search
  use sybil_datagen
  use iso_fortran_env, only: output_unit
  use omp_lib
  implicit none

  character(len=256) :: arg, arg2
  character(len=:), allocatable :: fen
  integer :: nargs, failures, depth, ios, k
  type(position_t), allocatable :: p
  logical :: ok
  integer(i8) :: t0, t1, rate, nodes
  real(8) :: sec

  call bb_init()
  call evaltab_init()
  call eval_init()
  call zobrist_init()
  call board_init()
#ifdef ASMGEN
  call asm_gen_check()
#endif

  nargs = command_argument_count()
  if (nargs == 0) then
     call uci_main()
     stop
  end if

  call get_command_argument(1, arg)
  select case (trim(arg))
  case ('perft-suite')
     arg2 = ' '
     if (nargs >= 2) call get_command_argument(2, arg2)
     call perft_suite(trim(arg2) == 'full', failures)
     if (failures /= 0) error stop 1
  case ('perft')
     depth = 5
     if (nargs >= 2) then
        call get_command_argument(2, arg2)
        read(arg2, *, iostat=ios) depth
        if (ios /= 0) depth = 5
     end if
     fen = ''
     do k = 3, nargs
        call get_command_argument(k, arg2)
        fen = fen // ' ' // trim(arg2)
     end do
     if (len_trim(fen) == 0) fen = START_FEN
     allocate(p)
     call set_fen(p, fen, ok)
     if (.not. ok) then
        write(output_unit, '(A)') 'FEN invalide'
        error stop 1
     end if
     call perft_divide(p, depth)
  case ('bench')
     perft_threads = 1
     allocate(p)
     call set_fen(p, START_FEN, ok)
     call system_clock(t0, rate)
     nodes = perft(p, 6)
     call set_fen(p, 'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1', ok)
     nodes = nodes + perft(p, 5)
     call system_clock(t1)
     sec = max(real(t1 - t0, 8) / real(rate, 8), 1.0d-6)
     write(output_unit, '("bench perft : ",I0," noeuds  ",F0.2," s  ",I0," noeuds/s")') &
          nodes, sec, int(real(nodes, 8) / sec, i8)
  case ('datagen')
     ! sybil datagen <parties> <noeuds> <graine> <fichier>
     if (nargs < 5) then
        write(output_unit, '(A)') 'Usage : sybil datagen <parties> <noeuds> <graine> <fichier>'
        error stop 1
     end if
     call get_command_argument(2, arg2); read(arg2, *) depth
     call get_command_argument(3, arg); read(arg, *) nodes
     call get_command_argument(4, arg); read(arg, *) k
     call get_command_argument(5, arg)
     call search_init()
     call tt_resize(16)
     call datagen(depth, nodes, k, trim(arg))
  case ('bench-threads')
     ! sybil bench-threads [ms par position] [fils max]
     k = 5000; depth = 8
     if (nargs >= 2) then
        call get_command_argument(2, arg2); read(arg2, *, iostat=ios) k
     end if
     if (nargs >= 3) then
        call get_command_argument(3, arg2); read(arg2, *, iostat=ios) depth
     end if
     call search_init()
     call tt_resize(256)
     call omp_set_max_active_levels(2)
     call bench_threads(k, depth)
  case ('version')
     write(output_unit, '(A)') ENGINE_NAME // ' ' // ENGINE_VERSION
  case default
     write(output_unit, '(A)') 'Usage : sybil [perft-suite [full] | perft N [FEN] | bench | bench-threads [ms] [fils] | datagen ... | version]'
     write(output_unit, '(A)') 'Sans argument : mode UCI.'
  end select
#ifdef ASMGEN
contains
  ! active la génération en assembleur si le processeur a BMI1/BMI2 et si
  ! l'organisation mémoire de position_t est celle attendue par l'assembleur
  subroutine asm_gen_check()
    use sybil_movegen, only: use_asm_gen
    use iso_c_binding, only: c_int
    interface
       function asm_cpu_ok() bind(C, name='asm_cpu_ok') result(r)
         import :: c_int
         integer(c_int) :: r
       end function
    end interface
    type(position_t), target :: q
    integer(i8) :: b
    b = loc(q)
    use_asm_gen = (asm_cpu_ok() == 1) .and. loc(q%occ) - b == 96 .and. loc(q%board) - b == 120 &
         .and. loc(q%side) - b == 376 .and. loc(q%castle) - b == 380 .and. loc(q%ep) - b == 384
  end subroutine asm_gen_check
#endif
end program sybil_main
