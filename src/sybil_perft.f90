! =====================================================================
!  SYBIL Fortran — perft, divide, suite de validation
! =====================================================================
module sybil_perft
  use sybil_types
  use sybil_board
  use sybil_movegen
  use sybil_evaltab
  use iso_fortran_env, only: output_unit
  implicit none
  private
  public :: perft, perft_divide, perft_suite

  integer, parameter :: NPOS = 6, MAXD = 6
  integer, public, save :: perft_threads = 1

contains

  ! perft récursif, procédure pure (utilisable dans do concurrent)
  pure recursive subroutine perft_rec(p, depth, nodes)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: depth
    integer(i8), intent(out) :: nodes
    integer :: list(MAXMOVES), n, i
    integer(i8) :: sub
    logical :: legal
    nodes = 0
    if (depth == 0) then
       nodes = 1
       return
    end if
    call gen_moves(p, list, n, .false.)
    do i = 1, n
       call do_move(p, list(i), legal)
       if (legal) then
          if (depth == 1) then
             nodes = nodes + 1
          else
             call perft_rec(p, depth - 1, sub)
             nodes = nodes + sub
          end if
          call unmake_move(p)
       end if
    end do
  end subroutine perft_rec

  ! Un coup de la racine sur une copie locale de la position (pure)
  pure subroutine perft_one(p, m, depth, legal, cnt)
    type(position_t), intent(in) :: p
    integer, intent(in) :: m, depth
    logical, intent(out) :: legal
    integer(i8), intent(out) :: cnt
    type(position_t) :: q
    q = p
    cnt = 0
    call do_move(q, m, legal)
    if (legal) call perft_rec(q, depth - 1, cnt)
  end subroutine perft_one

  function perft(p, depth) result(nodes)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: depth
    integer(i8) :: nodes
    if (depth <= 1) then
       call perft_rec(p, depth, nodes)
    else
       nodes = perft_split(p, depth)
    end if
  end function perft

  ! Coups de la racine répartis par do concurrent : chaque itération
  ! travaille sur sa propre copie de la position.
  function perft_split(p, depth, counts, moves, nmoves) result(total)
    type(position_t), intent(in) :: p
    integer, intent(in) :: depth
    integer(i8), intent(out), optional :: counts(MAXMOVES)
    integer, intent(out), optional :: moves(MAXMOVES), nmoves
    integer(i8) :: total
    integer :: list(MAXMOVES), n, i
    integer(i8) :: cnt(MAXMOVES)
    logical :: ok(MAXMOVES)
    call gen_moves(p, list, n, .false.)
    cnt = 0; ok = .false.
    if (perft_threads > 1) then
       ! gfortran ne parallélise pas lui-même un do concurrent qui appelle
       ! des procédures : on confie alors la même boucle à OpenMP.
       !$omp parallel do num_threads(perft_threads) schedule(dynamic, 1)
       do i = 1, n
          call perft_one(p, list(i), depth, ok(i), cnt(i))
       end do
       !$omp end parallel do
    else
       do concurrent (i = 1:n)
          call perft_one(p, list(i), depth, ok(i), cnt(i))
       end do
    end if
    total = sum(cnt(1:n), mask=ok(1:n))
    if (present(counts)) counts = cnt
    if (present(moves)) then
       moves = 0
       nmoves = 0
       do i = 1, n
          if (ok(i)) then
             nmoves = nmoves + 1
             moves(nmoves) = list(i)
             if (present(counts)) counts(nmoves) = cnt(i)
          end if
       end do
    end if
  end function perft_split

  subroutine perft_divide(p, depth)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: depth
    integer :: mv(MAXMOVES), nm, i
    integer(i8) :: cnt(MAXMOVES), total, t0, t1, rate
    real(8) :: sec
    call system_clock(t0, rate)
    total = perft_split(p, max(depth, 1), cnt, mv, nm)
    call system_clock(t1)
    do i = 1, nm
       write(output_unit, '(A,": ",I0)') trim(move_to_str(mv(i))), cnt(i)
    end do
    sec = max(real(t1 - t0, 8) / real(rate, 8), 1.0d-6)
    write(output_unit, '(/,"Nodes searched: ",I0)') total
    write(output_unit, '("Time: ",F0.3," s   NPS: ",I0)') sec, int(real(total, 8) / sec, i8)
    flush(output_unit)
  end subroutine perft_divide

  ! Vérifie à chaque nœud : clé Zobrist incrémentale = clé recalculée,
  ! cohérence bitboards/tableau, et restauration exacte après annulation.
  recursive subroutine verify(p, depth, ok)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: depth
    logical, intent(inout) :: ok
    integer :: list(MAXMOVES), n, i, k, mg, eg, ph
    integer(i8) :: all, key0
    integer :: board0(0:63)
    if (.not. ok) return
    if (p%key /= compute_key(p)) ok = .false.
    all = 0
    do k = 0, 11
       all = ior(all, p%pieces(k))
    end do
    if (all /= p%occ(2) .or. ior(p%occ(0), p%occ(1)) /= p%occ(2)) ok = .false.
    ! évaluation incrémentale = évaluation recalculée
    mg = 0; eg = 0; ph = 0
    do k = 0, 63
       if (p%board(k) /= EMPTY) then
          mg = mg + pst_mg(p%board(k), k); eg = eg + pst_eg(p%board(k), k)
          ph = ph + PHASE_INC(mod(p%board(k), 6))
       end if
    end do
    if (mg /= p%mg .or. eg /= p%eg .or. ph /= p%phase) ok = .false.
    if (depth == 0 .or. .not. ok) return
    key0 = p%key; board0 = p%board
    call gen_moves(p, list, n, .false.)
    do i = 1, n
       if (make_move(p, list(i))) then
          call verify(p, depth - 1, ok)
          call unmake_move(p)
          if (p%key /= key0 .or. any(p%board /= board0)) ok = .false.
          if (.not. ok) return
       end if
    end do
  end subroutine verify

  subroutine perft_suite(full, failures)
    logical, intent(in) :: full
    integer, intent(out) :: failures
    character(len=100) :: fens(NPOS)
    character(len=24) :: names(NPOS)
    integer(i8) :: expect(MAXD, NPOS), got, total, t0, t1, rate, limit
    integer :: ip, d
    type(position_t), allocatable :: p
    logical :: ok
    real(8) :: sec

    allocate(p)
    names(1) = 'Position initiale'
    fens(1)  = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1'
    expect(:, 1) = [20_i8, 400_i8, 8902_i8, 197281_i8, 4865609_i8, 119060324_i8]
    names(2) = 'Kiwipete'
    fens(2)  = 'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1'
    expect(:, 2) = [48_i8, 2039_i8, 97862_i8, 4085603_i8, 193690690_i8, 0_i8]
    names(3) = 'Position 3'
    fens(3)  = '8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1'
    expect(:, 3) = [14_i8, 191_i8, 2812_i8, 43238_i8, 674624_i8, 11030083_i8]
    names(4) = 'Position 4'
    fens(4)  = 'r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1'
    expect(:, 4) = [6_i8, 264_i8, 9467_i8, 422333_i8, 15833292_i8, 0_i8]
    names(5) = 'Position 5'
    fens(5)  = 'rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8'
    expect(:, 5) = [44_i8, 1486_i8, 62379_i8, 2103487_i8, 89941194_i8, 0_i8]
    names(6) = 'Position 6'
    fens(6)  = 'r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P3/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10'
    expect(:, 6) = [47_i8, 1845_i8, 81467_i8, 3065277_i8, 131966677_i8, 0_i8]   ! valeurs python-chess

    if (full) then
       limit = huge(1_i8)
    else
       limit = 6000000_i8
    end if

    failures = 0
    total = 0
    call system_clock(t0, rate)
    do ip = 1, NPOS
       call set_fen(p, trim(fens(ip)), ok)
       if (.not. ok) then
          write(output_unit, '(A)') 'FEN invalide : ' // trim(fens(ip))
          failures = failures + 1
          cycle
       end if
       write(output_unit, '(/,A)') '== ' // trim(names(ip)) // ' : ' // trim(fens(ip))
       ok = .true.
       call verify(p, 3, ok)
       if (ok) then
          write(output_unit, '(A)') '   controle Zobrist / eval / annulation (prof. 3) : OK'
       else
          write(output_unit, '(A)') '   controle Zobrist / eval / annulation (prof. 3) : ECHEC'
          failures = failures + 1
       end if
       do d = 1, MAXD
          if (expect(d, ip) == 0 .or. expect(d, ip) > limit) exit
          got = perft(p, d)
          total = total + got
          if (got == expect(d, ip)) then
             write(output_unit, '("   perft ",I0," = ",I0,"  OK")') d, got
          else
             write(output_unit, '("   perft ",I0," = ",I0,"  ECHEC (attendu ",I0,")")') d, got, expect(d, ip)
             failures = failures + 1
          end if
          flush(output_unit)
       end do
    end do
    call system_clock(t1)
    sec = max(real(t1 - t0, 8) / real(rate, 8), 1.0d-6)
    write(output_unit, '(/,"Total : ",I0," noeuds en ",F0.2," s  (",I0," noeuds/s)")') &
         total, sec, int(real(total, 8) / sec, i8)
    if (failures == 0) then
       write(output_unit, '(A)') 'RESULTAT : TOUS LES TESTS REUSSIS'
    else
       write(output_unit, '("RESULTAT : ",I0," ECHEC(S)")') failures
    end if
    flush(output_unit)
  end subroutine perft_suite

end module sybil_perft
