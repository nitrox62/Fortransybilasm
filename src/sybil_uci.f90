! =====================================================================
!  SYBIL Fortran — protocole UCI
!  Deux fils OpenMP : le fil de lecture traite stdin en permanence
!  (il peut donc recevoir « stop » et répondre à « isready » pendant
!  une recherche) ; la recherche s'exécute dans une tâche OpenMP sur
!  le second fil. Le flux UCI passe par stdout, les diagnostics par stderr.
! =====================================================================
module sybil_uci
  use sybil_types
  use sybil_board
  use sybil_movegen
  use sybil_perft
  use sybil_tt
  use sybil_search
  use sybil_eval
  use omp_lib
  use iso_fortran_env, only: input_unit, output_unit, error_unit, iostat_end, iostat_eor
  implicit none
  private
  public :: uci_main, read_line

  integer, parameter :: MAXTOK = 8192
  integer, parameter :: DEFAULT_HASH = 64
  character(len=128), allocatable, save :: toks(:)
  type(position_t), allocatable, save :: pos

contains

  subroutine send(s)
    character(len=*), intent(in) :: s
    write(output_unit, '(A)') s
    flush(output_unit)
  end subroutine

  subroutine diag(s)
    character(len=*), intent(in) :: s
    write(error_unit, '(A)') s
    flush(error_unit)
  end subroutine

  ! Lecture d'une ligne de longueur quelconque ; supprime le CR Windows
  subroutine read_line(line, eof)
    character(len=:), allocatable, intent(out) :: line
    logical, intent(out) :: eof
    character(len=1024) :: buf
    integer :: ios, sz, n
    line = ''
    eof = .false.
    do
       read(input_unit, '(A)', advance='no', iostat=ios, size=sz) buf
       if (sz > 0) line = line // buf(1:sz)
       if (ios == iostat_eor) exit
       if (ios == iostat_end) then
          if (len(line) == 0) eof = .true.
          exit
       end if
       if (ios /= 0) then
          eof = .true.
          exit
       end if
    end do
    n = len(line)
    do while (n > 0)
       if (line(n:n) /= achar(13) .and. line(n:n) /= ' ' .and. line(n:n) /= achar(9)) exit
       n = n - 1
    end do
    line = line(1:n)
  end subroutine read_line

  subroutine split(line, nt)
    character(len=*), intent(in) :: line
    integer, intent(out) :: nt
    integer :: i, j, n
    nt = 0; i = 1; n = len(line)
    do while (i <= n .and. nt < MAXTOK)
       do while (i <= n)
          if (line(i:i) /= ' ' .and. line(i:i) /= achar(9)) exit
          i = i + 1
       end do
       if (i > n) exit
       j = i
       do while (j <= n)
          if (line(j:j) == ' ' .or. line(j:j) == achar(9)) exit
          j = j + 1
       end do
       nt = nt + 1
       toks(nt) = line(i:j-1)
       i = j
    end do
  end subroutine split

  ! ------------------------------------------------------------------
  logical function is_searching()
    integer :: s
    !$omp atomic read
    s = searching
    is_searching = (s /= 0)
  end function

  subroutine wait_search()
    ! attente active : on ne cède pas la main au planificateur de tâches,
    ! pour que la recherche reste sur l'autre fil
    do while (is_searching())
    end do
  end subroutine

  subroutine request_stop()
    !$omp atomic write
    stop_flag = 1
  end subroutine

  ! ------------------------------------------------------------------
  subroutine cmd_position(nt)
    integer, intent(in) :: nt
    character(len=:), allocatable :: fen
    integer :: i, k, m
    logical :: ok, legal
    if (nt < 2) return
    if (toks(2) == 'startpos') then
       fen = START_FEN
       i = 3
    else if (toks(2) == 'fen') then
       fen = ''
       i = 3
       do while (i <= nt)
          if (toks(i) == 'moves') exit
          fen = fen // ' ' // trim(toks(i))
          i = i + 1
       end do
    else
       return
    end if
    call set_fen(pos, fen, ok)
    if (.not. ok) then
       call diag('info string FEN invalide, retour a la position initiale')
       call set_fen(pos, START_FEN, ok)
       return
    end if
    if (i <= nt) then
       if (toks(i) == 'moves') then
          do k = i + 1, nt
             if (pos%hist_len >= MAXHIST - 512) call set_fen(pos, get_fen(pos), ok)
             m = parse_move(pos, toks(k))
             if (m == 0) then
                call diag('info string coup illegal ignore : ' // trim(toks(k)))
                exit
             end if
             legal = make_move(pos, m)
          end do
       end if
    end if
  end subroutine cmd_position

  subroutine cmd_go(nt)
    integer, intent(in) :: nt
    integer :: i, ios, depth, movetime, wtime, btime, winc, binc, mtg, v
    integer(i8) :: nodes_lim
    logical :: inf_flag, ponder_flag

    if (nt >= 3) then
       if (toks(2) == 'perft') then
          read(toks(3), *, iostat=ios) depth
          if (ios == 0 .and. depth >= 1) call perft_divide(pos, depth)
          return
       end if
    end if

    depth = 0; movetime = 0; wtime = 0; btime = 0; winc = 0; binc = 0; mtg = 0
    nodes_lim = 0; inf_flag = .false.; ponder_flag = .false.
    i = 2
    do while (i <= nt)
       select case (trim(toks(i)))
       case ('infinite'); inf_flag = .true.
       case ('ponder');   ponder_flag = .true.
       case ('depth', 'movetime', 'wtime', 'btime', 'winc', 'binc', 'movestogo', 'nodes', 'mate')
          if (i + 1 <= nt) then
             read(toks(i+1), *, iostat=ios) v
             if (ios /= 0) v = 0
             select case (trim(toks(i)))
             case ('depth');     depth = v
             case ('movetime');  movetime = v
             case ('wtime');     wtime = v
             case ('btime');     btime = v
             case ('winc');      winc = v
             case ('binc');      binc = v
             case ('movestogo'); mtg = v
             case ('nodes');     nodes_lim = int(v, i8)
             case ('mate');      depth = 2 * v
             end select
             i = i + 1
          end if
       end select
       i = i + 1
    end do
    ! aucune limite donnée : recherche infinie
    if (depth == 0 .and. movetime == 0 .and. wtime == 0 .and. btime == 0 .and. nodes_lim == 0) &
         inf_flag = .true.

    call wait_search()
    spos = pos
    call set_limits(depth, nodes_lim, movetime, wtime, btime, winc, binc, mtg, inf_flag)
    call set_ponder(ponder_flag)
    !$omp atomic write
    stop_flag = 0
    !$omp atomic write
    searching = 1
    !$omp task
    call run_search()
    !$omp atomic write
    searching = 0
    !$omp end task
  end subroutine cmd_go

  subroutine cmd_setoption(nt)
    integer, intent(in) :: nt
    character(len=:), allocatable :: name, value
    integer :: i, v, ios
    logical :: ok
    name = ''; value = ''
    i = 2
    if (nt >= 2) then
       if (toks(2) == 'name') i = 3
    end if
    do while (i <= nt)
       if (toks(i) == 'value') exit
       if (len(name) > 0) name = name // ' '
       name = name // trim(toks(i))
       i = i + 1
    end do
    if (i < nt) value = trim(toks(i + 1))
    call wait_search()
    select case (lower(name))
    case ('hash')
       read(value, *, iostat=ios) v
       if (ios == 0) call tt_resize(max(1, min(v, 8192)))
    case ('ponder')
       ! rien à régler : la réflexion anticipée suit les commandes go ponder / ponderhit
    case ('clear hash')
       call search_clear()
    case ('move overhead')
       read(value, *, iostat=ios) v
       if (ios == 0) move_overhead = max(0, min(v, 5000))
    case ('threads')
       read(value, *, iostat=ios) v
       if (ios == 0) then
          call set_threads(v)
          perft_threads = num_threads
       end if
    case default
       ! options de développement (non déclarées) : dev_lmr, dev_nullmove...
       call set_feature(trim(lower(name)), trim(lower(value)) == 'true', ok)
       if (.not. ok) call set_eval_feature(trim(lower(name)), trim(lower(value)) == 'true', ok)
       if (.not. ok) call diag('info string option inconnue : ' // name)
    end select
  end subroutine cmd_setoption

  function lower(s) result(r)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: r
    integer :: i, c
    r = s
    do i = 1, len(s)
       c = ichar(s(i:i))
       if (c >= 65 .and. c <= 90) r(i:i) = achar(c + 32)
    end do
  end function

  ! ------------------------------------------------------------------
  subroutine uci_loop()
    character(len=:), allocatable :: line
    logical :: eof, ok
    integer :: nt, depth, ios

    do
       call read_line(line, eof)
       if (eof) then
          call request_stop()
          exit
       end if
       call split(line, nt)
       if (nt == 0) cycle
       select case (trim(toks(1)))
       case ('uci')
          call send('id name ' // ENGINE_NAME // ' ' // ENGINE_VERSION)
          call send('id author ' // ENGINE_AUTHOR)
          call send('option name Hash type spin default 64 min 1 max 8192')
          call send('option name Clear Hash type button')
          call send('option name Ponder type check default false')
          call send('option name Threads type spin default 1 min 1 max 64')
          call send('option name Move Overhead type spin default 30 min 0 max 5000')
          call send('uciok')
       case ('isready')
          call send('readyok')
       case ('ucinewgame')
          call wait_search()
          call search_clear()
          call set_fen(pos, START_FEN, ok)
       case ('position')
          call wait_search()
          call cmd_position(nt)
       case ('go')
          call cmd_go(nt)
       case ('stop')
          call request_stop()
       case ('ponderhit')
          ! le coup attendu a été joué : la recherche continue, l'horloge démarre
          !$omp atomic write
          pondering = 0
       case ('setoption')
          call cmd_setoption(nt)
       case ('debug', 'register')
       case ('d')
          call wait_search()
          call print_board(pos, output_unit)
          write(output_unit, '("Eval: ",I0," cp (camp au trait)")') evaluate(pos)
          flush(output_unit)
       case ('perft')
          call wait_search()
          if (nt >= 2) then
             read(toks(2), *, iostat=ios) depth
             if (ios == 0 .and. depth >= 1) call perft_divide(pos, depth)
          end if
       case ('quit')
          call request_stop()
          exit
       case default
          call diag('info string commande inconnue : ' // trim(toks(1)))
       end select
    end do
    call wait_search()
  end subroutine uci_loop

  subroutine uci_main()
    logical :: ok
    allocate(toks(MAXTOK), pos)
    call search_init()
    call tt_resize(DEFAULT_HASH)
    call set_fen(pos, START_FEN, ok)
    call omp_set_max_active_levels(2)
    !$omp parallel num_threads(2)
    !$omp single
    call uci_loop()
    !$omp end single
    !$omp end parallel
  end subroutine uci_main

end module sybil_uci
