! =====================================================================
!  SYBIL Fortran — évaluation et recherche (phase 3)
!  Negamax alpha-bêta PVS, approfondissement itératif avec fenêtres
!  d'aspiration, quiescence avec SEE, table de transposition partagée,
!  élagages (coup nul, futilité inverse et directe, razoring, LMP,
!  SEE), réductions LMR, réduction itérative interne (IIR),
!  ordre des coups (TT, SEE/MVV-LVA, killers, contre-coup, historique).
!  Multi-fil « Lazy SMP » : chaque fil cherche la même position avec
!  ses propres tables et partage la table de transposition.
! =====================================================================
module sybil_search
  use sybil_types
  use sybil_bitboards
  use sybil_board
  use sybil_movegen
  use sybil_evaltab
  use sybil_eval
  use sybil_tt
  use omp_lib
  use iso_fortran_env, only: int16
  use iso_fortran_env, only: output_unit
  implicit none
  private
  public :: search_init, run_search, set_limits, search_clear, set_threads
  public :: stop_flag, searching, spos, move_overhead, num_threads, set_feature
  public :: search_fixed, qscore, pondering, set_ponder, bench_threads

  integer, parameter :: INF = 32000, MATE = 31000, MAXPLY = 128
  integer, parameter :: MATE_BOUND = MATE - MAXPLY
  integer, parameter :: MAX_THREADS = 64

  ! Synchronisation (accès par !$omp atomic)
  integer, save :: stop_flag = 0, searching = 0, abort_helpers = 0, pondering = 0
  logical, save :: was_pondering = .false.

  type(position_t), allocatable, save :: spos

  ! Limites de la recherche en cours
  integer, save :: lim_depth = MAXPLY - 1
  integer(i8), save :: lim_nodes = 0, soft_ms = 0, hard_ms = 0
  logical, save :: use_time = .false., infinite = .false.
  integer, save :: move_overhead = 30
  integer(i8), save :: t_start = 0, t_rate = 1

  ! Interrupteurs des techniques (options de développement non déclarées)
  logical, save :: f_asp = .true., f_nmp = .true., f_rfp = .true., f_razor = .true.
  logical, save :: f_iir = .true., f_fut = .true., f_lmp = .true., f_lmr = .true.
  logical, save :: f_seep = .true., f_qsee = .true., f_sing = .true., f_tstab = .false.
  ! techniques de la 0.5 (activées seulement après un test concluant)
  logical, save :: f_caph = .false., f_conth = .false., f_corr = .false., f_lmr2 = .false.
  logical, save :: f_probcut = .false., f_sing2 = .false., f_tskip = .false., f_hcopy = .false.
  logical, save :: f_rep3 = .false.  ! .true. : règle exacte (triple répétition pour l'historique de la partie)
  integer, parameter :: CORR_SIZE = 16384, CORR_GRAIN = 256

  integer, save :: lmr_tab(0:63, 0:63) = 0

  type :: thread_t
     type(position_t) :: pos
     integer :: id = 0
     integer(i8) :: nodes = 0
     integer :: seldepth = 0
     logical :: stopped = .false.
     integer :: killers(2, 0:MAXPLY) = 0
     integer :: history(0:11, 0:63) = 0
     integer :: counter(0:11, 0:63) = 0
     integer :: pv_table(0:MAXPLY, 0:MAXPLY) = 0, pv_len(0:MAXPLY) = 0
     integer :: seval(0:MAXPLY) = 0
     integer :: root_best = 0
     integer :: excluded(0:MAXPLY) = 0
     integer :: mpc(0:MAXPLY) = -1, mto(0:MAXPLY) = 0     ! pièce jouée et case d'arrivée par profondeur
     integer :: dext(0:MAXPLY) = 0                        ! doubles extensions cumulées
     integer :: capt_hist(0:11, 0:63, 0:5) = 0
     integer(int16) :: cont(0:11, 0:63, 0:11, 0:63) = 0_int16
     integer :: corr(0:1, 0:CORR_SIZE - 1) = 0
  end type thread_t

  integer, save :: num_threads = 1
  logical, save :: silent = .false.
  integer, save :: last_score = 0, last_depth = 0
  type(thread_t), allocatable, target, save :: threads(:)

  integer, parameter :: VICTIM(0:12) = [100, 320, 330, 500, 900, 0, 100, 320, 330, 500, 900, 0, 0]

contains

  subroutine search_init()
    integer :: d, m
    if (.not. allocated(spos)) allocate(spos)
    do d = 1, 63
       do m = 1, 63
          lmr_tab(d, m) = int(0.75d0 + log(real(d, 8)) * log(real(m, 8)) / 2.25d0)
       end do
    end do
    call set_threads(1)
  end subroutine search_init

  subroutine set_threads(n)
    integer, intent(in) :: n
    integer :: k
    num_threads = max(1, min(n, MAX_THREADS))
    if (allocated(threads)) deallocate(threads)
    allocate(threads(0:num_threads - 1))
    do k = 0, num_threads - 1
       threads(k)%id = k
    end do
  end subroutine set_threads

  subroutine search_clear()
    integer :: k
    do k = 0, num_threads - 1
       threads(k)%killers = 0
       threads(k)%history = 0
       threads(k)%counter = 0
       threads(k)%capt_hist = 0
       threads(k)%cont = 0_int16
       threads(k)%corr = 0
    end do
    call tt_clear()
  end subroutine search_clear

  subroutine set_feature(name, val, ok)
    character(len=*), intent(in) :: name
    logical, intent(in) :: val
    logical, intent(out) :: ok
    ok = .true.
    select case (name)
    case ('dev_aspiration'); f_asp = val
    case ('dev_nullmove');   f_nmp = val
    case ('dev_rfp');        f_rfp = val
    case ('dev_razoring');   f_razor = val
    case ('dev_iir');        f_iir = val
    case ('dev_futility');   f_fut = val
    case ('dev_lmp');        f_lmp = val
    case ('dev_lmr');        f_lmr = val
    case ('dev_seeprune');   f_seep = val
    case ('dev_qsee');       f_qsee = val
    case ('dev_singular');   f_sing = val
    case ('dev_timestab');   f_tstab = val
    case ('dev_capthist');   f_caph = val
    case ('dev_conthist');   f_conth = val
    case ('dev_corrhist');   f_corr = val
    case ('dev_lmr2');       f_lmr2 = val
    case ('dev_probcut');    f_probcut = val
    case ('dev_singular2');  f_sing2 = val
    case ('dev_threadskip'); f_tskip = val
    case ('dev_histcopy');   f_hcopy = val
    case ('dev_rep3');       f_rep3 = val
    case default;            ok = .false.
    end select
  end subroutine set_feature

  pure logical function has_non_pawn(p, c)
    type(position_t), intent(in) :: p
    integer, intent(in) :: c
    has_non_pawn = ior(ior(p%pieces(c*6+KNIGHT), p%pieces(c*6+BISHOP)), &
         ior(p%pieces(c*6+ROOK), p%pieces(c*6+QUEEN))) /= 0
  end function

  ! ------------------------------------------------------------------
  !  Limites et temps
  ! ------------------------------------------------------------------
  subroutine set_limits(depth, nodes_lim, movetime, wtime, btime, winc, binc, mtg, inf_flag)
    integer, intent(in) :: depth, movetime, wtime, btime, winc, binc, mtg
    integer(i8), intent(in) :: nodes_lim
    logical, intent(in) :: inf_flag
    integer(i8) :: mytime, myinc, avail, alloc, moves
    lim_depth = MAXPLY - 1
    if (depth > 0) lim_depth = min(depth, MAXPLY - 1)
    lim_nodes = nodes_lim
    infinite = inf_flag
    use_time = .false.
    if (inf_flag) return
    if (movetime > 0) then
       use_time = .true.
       hard_ms = max(int(movetime, i8) - move_overhead, 1_i8)
       soft_ms = hard_ms
       return
    end if
    if (spos%side == WHITE) then
       mytime = wtime; myinc = winc
    else
       mytime = btime; myinc = binc
    end if
    if (mytime > 0) then
       use_time = .true.
       avail = max(mytime - move_overhead, 1_i8)
       if (mtg > 0) then
          moves = min(int(mtg, i8), 40_i8)
       else
          moves = 30
       end if
       alloc = avail / moves + myinc * 3 / 4
       hard_ms = max(min(alloc * 3, avail / 3 + myinc / 2, avail), 1_i8)
       soft_ms = min(alloc, hard_ms)
    end if
  end subroutine set_limits

  subroutine set_ponder(flag)
    logical, intent(in) :: flag
    was_pondering = flag
    if (flag) then
       !$omp atomic write
       pondering = 1
    else
       !$omp atomic write
       pondering = 0
    end if
  end subroutine set_ponder

  integer(i8) function elapsed_ms()
    integer(i8) :: t
    call system_clock(t)
    elapsed_ms = (t - t_start) * 1000_i8 / t_rate
  end function

  subroutine check_stop(td)
    type(thread_t), intent(inout) :: td
    integer :: f
    if (td%id == 0 .and. lim_nodes > 0) then
       if (td%nodes >= lim_nodes) td%stopped = .true.
    end if
    if (iand(td%nodes, 2047_i8) /= 0) return
    !$omp atomic read
    f = stop_flag
    if (f /= 0) td%stopped = .true.
    if (td%id == 0) then
       if (was_pondering) then
          !$omp atomic read
          f = pondering
          if (f == 0) then
             ! ponderhit : l'horloge démarre maintenant
             was_pondering = .false.
             call system_clock(t_start)
          end if
       end if
       if (use_time .and. .not. was_pondering) then
          if (elapsed_ms() >= hard_ms) td%stopped = .true.
       end if
    else
       !$omp atomic read
       f = abort_helpers
       if (f /= 0) td%stopped = .true.
    end if
  end subroutine check_stop

  ! ------------------------------------------------------------------
  !  Tri des coups
  ! ------------------------------------------------------------------
  subroutine score_moves(td, list, n, scores, ttmove, ply, cm)
    type(thread_t), intent(in) :: td
    integer, intent(in) :: list(MAXMOVES), n, ttmove, ply, cm
    integer, intent(out) :: scores(MAXMOVES)
    integer :: i, m, flag, to, from, vic
    do i = 1, n
       m = list(i)
       from = iand(m, 63); to = iand(ishft(m, -6), 63); flag = ishft(m, -12)
       if (m == ttmove) then
          scores(i) = 2000000
       else if (iand(flag, 4) /= 0) then
          if (flag == F_EP) then
             vic = 100
          else
             vic = VICTIM(td%pos%board(to))
          end if
          if (see_ge(td%pos, m, 0)) then
             scores(i) = 1000000 + 10 * vic - mod(td%pos%board(from), 6)
          else
             scores(i) = -200000 + 10 * vic - mod(td%pos%board(from), 6)
          end if
          if (f_caph) scores(i) = scores(i) + td%capt_hist(td%pos%board(from), to, cap_type(td, m)) / 16
          if (flag >= F_PROMO_CAP) scores(i) = scores(i) + 5000 * (iand(flag, 3) - 2)
       else if (flag >= F_PROMO) then
          scores(i) = 950000 + 1000 * iand(flag, 3)
          if (iand(flag, 3) /= 3) scores(i) = -300000
       else if (m == td%killers(1, ply)) then
          scores(i) = 900000
       else if (m == td%killers(2, ply)) then
          scores(i) = 800000
       else if (m == cm) then
          scores(i) = 700000
       else
          scores(i) = td%history(td%pos%board(from), to)
          if (f_conth) scores(i) = scores(i) + cont_score(td, ply, td%pos%board(from), to)
       end if
    end do
  end subroutine score_moves

  ! Type de la pièce prise (pion pour la prise en passant)
  pure integer function cap_type(td, m)
    type(thread_t), intent(in) :: td
    integer, intent(in) :: m
    integer :: to
    to = iand(ishft(m, -6), 63)
    if (ishft(m, -12) == F_EP .or. td%pos%board(to) == EMPTY) then
       cap_type = PAWN
    else
       cap_type = mod(td%pos%board(to), 6)
    end if
  end function cap_type

  ! Historique de continuation : coups précédents à 1 et 2 demi-coups
  pure integer function cont_score(td, ply, pc, to)
    type(thread_t), intent(in) :: td
    integer, intent(in) :: ply, pc, to
    cont_score = 0
    if (ply >= 1) then
       if (td%mpc(ply - 1) >= 0) cont_score = cont_score + td%cont(td%mpc(ply - 1), td%mto(ply - 1), pc, to)
    end if
    if (ply >= 2) then
       if (td%mpc(ply - 2) >= 0) cont_score = cont_score + td%cont(td%mpc(ply - 2), td%mto(ply - 2), pc, to)
    end if
  end function cont_score

  subroutine cont_update(td, ply, pc, to, bonus)
    type(thread_t), intent(inout) :: td
    integer, intent(in) :: ply, pc, to, bonus
    integer :: h, k
    do k = 1, 2
       if (ply >= k) then
          if (td%mpc(ply - k) >= 0) then
             h = td%cont(td%mpc(ply - k), td%mto(ply - k), pc, to)
             call hist_update(h, bonus)
             td%cont(td%mpc(ply - k), td%mto(ply - k), pc, to) = int(h, int16)
          end if
       end if
    end do
  end subroutine cont_update

  ! Historique de correction : écart moyen recherche / évaluation statique
  ! selon la structure de pions
  pure integer function corr_index(p)
    type(position_t), intent(in) :: p
    corr_index = int(iand(p%pawn_key, int(CORR_SIZE - 1, i8)))
  end function corr_index

  pure subroutine pick(list, scores, n, i)
    integer, intent(inout) :: list(MAXMOVES), scores(MAXMOVES)
    integer, intent(in) :: n, i
    integer :: j, b, t
    b = i
    do j = i + 1, n
       if (scores(j) > scores(b)) b = j
    end do
    if (b /= i) then
       t = list(i); list(i) = list(b); list(b) = t
       t = scores(i); scores(i) = scores(b); scores(b) = t
    end if
  end subroutine pick

  pure subroutine hist_update(h, bonus)
    integer, intent(inout) :: h
    integer, intent(in) :: bonus
    h = h + bonus - h * abs(bonus) / 16384
  end subroutine

  ! ------------------------------------------------------------------
  !  Quiescence
  ! ------------------------------------------------------------------
  recursive integer function qsearch(td, alpha_in, beta, ply) result(best)
    type(thread_t), intent(inout) :: td
    integer, intent(in) :: alpha_in, beta, ply
    integer :: alpha, list(MAXMOVES), scores(MAXMOVES), n, i, score, legal, m, flag, vic
    logical :: chk

    td%nodes = td%nodes + 1
    td%pv_len(ply) = ply
    call check_stop(td)
    if (td%stopped) then
       best = 0
       return
    end if
    if (ply > td%seldepth) td%seldepth = ply
    if (ply >= MAXPLY - 1) then
       best = evaluate(td%pos)
       return
    end if

    alpha = alpha_in
    chk = in_check(td%pos)
    if (chk) then
       best = -INF
       call gen_moves(td%pos, list, n, .false.)
    else
       best = evaluate(td%pos)
       if (best >= beta) return
       if (best > alpha) alpha = best
       call gen_moves(td%pos, list, n, .true.)
    end if
    call score_moves(td, list, n, scores, 0, ply, 0)

    legal = 0
    do i = 1, n
       call pick(list, scores, n, i)
       m = list(i)
       if (.not. chk) then
          flag = ishft(m, -12)
          if (flag < F_PROMO) then
             ! élagage delta : même en gagnant la pièce, on reste sous alpha
             if (flag == F_EP) then
                vic = 100
             else
                vic = VICTIM(td%pos%board(iand(ishft(m, -6), 63)))
             end if
             if (best + vic + 200 <= alpha) cycle
          end if
          if (f_qsee .and. scores(i) < 0) cycle      ! prise perdante (SEE < 0)
       end if
       if (.not. make_move(td%pos, m)) cycle
       legal = legal + 1
       score = -qsearch(td, -beta, -alpha, ply + 1)
       call unmake_move(td%pos)
       if (td%stopped) then
          best = 0
          return
       end if
       if (score > best) then
          best = score
          if (score > alpha) then
             alpha = score
             if (alpha >= beta) return
          end if
       end if
    end do
    if (chk .and. legal == 0) best = -MATE + ply
  end function qsearch

  ! ------------------------------------------------------------------
  !  Negamax alpha-bêta PVS avec élagages et réductions
  ! ------------------------------------------------------------------
  recursive integer function negamax(td, alpha_in, beta_in, depth_in, ply, null_ok) result(best)
    type(thread_t), intent(inout) :: td
    integer, intent(in) :: alpha_in, beta_in, depth_in, ply
    logical, intent(in) :: null_ok
    integer :: alpha, beta, depth, list(MAXMOVES), scores(MAXMOVES), n, i, m, score
    integer :: legal, bestmove, ttmove, ttscore, ttdepth, ttbound, bound, k, flag, pc, to
    integer :: seval, eval, r, new_depth, nquiets, quiets(MAXMOVES), cm, prev, prev_to, bonus
    integer :: excl, ext, sbeta, ncaps, caps(MAXMOVES), pcm, ci, w, err, rbeta, hsum
    logical :: chk, pvnode, hit, improving, quiet, gives

    td%pv_len(ply) = ply
    alpha = alpha_in; beta = beta_in; depth = depth_in
    pvnode = (beta - alpha > 1)
    excl = td%excluded(ply)

    if (ply > 0) then
       td%nodes = td%nodes + 1
       call check_stop(td)
       if (td%stopped) then
          best = 0
          return
       end if
       if (merge(is_repetition_ply(td%pos, ply), is_repetition(td%pos), f_rep3) .or. insufficient(td%pos)) then
          best = 0
          return
       end if
       ! règle des 50 coups : nulle, sauf si la position est un mat
       if (td%pos%halfmove >= 100) then
          best = 0
          if (in_check(td%pos)) then
             if (.not. has_legal_move(td%pos)) best = -MATE + ply
          end if
          return
       end if
       alpha = max(alpha, -MATE + ply)
       beta = min(beta, MATE - ply - 1)
       if (alpha >= beta) then
          best = alpha
          return
       end if
    end if

    chk = in_check(td%pos)
    if (chk) depth = depth + 1
    if (depth <= 0) then
       best = qsearch(td, alpha, beta, ply)
       return
    end if
    if (ply >= MAXPLY - 1) then
       best = evaluate(td%pos)
       return
    end if
    if (ply > td%seldepth) td%seldepth = ply

    hit = tt_probe(td%pos%key, ttmove, ttscore, ttdepth, ttbound)
    if (hit) ttscore = score_from_tt(ttscore, ply)
    if (hit .and. .not. pvnode .and. ply > 0 .and. ttdepth >= depth .and. excl == 0) then
       if (ttbound == TT_EXACT .or. (ttbound == TT_LOWER .and. ttscore >= beta) .or. &
            (ttbound == TT_UPPER .and. ttscore <= alpha)) then
          best = ttscore
          return
       end if
    end if

    ! évaluation statique
    if (chk) then
       seval = -INF; eval = -INF
       improving = .false.
    else
       seval = evaluate(td%pos)
       if (f_corr) then
          ci = corr_index(td%pos)
          seval = max(-MATE_BOUND + 1, min(MATE_BOUND - 1, seval + td%corr(td%pos%side, ci) / CORR_GRAIN))
       end if
       eval = seval
       if (hit .and. abs(ttscore) < MATE_BOUND) then
          if (ttbound == TT_EXACT .or. (ttbound == TT_LOWER .and. ttscore > eval) .or. &
               (ttbound == TT_UPPER .and. ttscore < eval)) eval = ttscore
       end if
       improving = .true.
       if (ply >= 2) improving = (seval > td%seval(ply - 2))
    end if
    td%seval(ply) = seval

    ! élagages avant la boucle des coups (nœuds non principaux)
    if (.not. pvnode .and. .not. chk .and. ply > 0 .and. excl == 0) then
       ! futilité inverse (« static null move »)
       if (f_rfp .and. depth <= 8 .and. abs(beta) < MATE_BOUND) then
          if (eval - (80 * depth - merge(60, 0, improving)) >= beta) then
             best = eval
             return
          end if
       end if
       ! razoring
       if (f_razor .and. depth <= 3 .and. eval + 200 + 150 * depth < alpha) then
          score = qsearch(td, alpha, beta, ply)
          if (td%stopped) then
             best = 0
             return
          end if
          if (score <= alpha) then
             best = score
             return
          end if
       end if
       ! coup nul
       if (f_nmp .and. null_ok .and. depth >= 3 .and. eval >= beta .and. abs(beta) < MATE_BOUND &
            .and. has_non_pawn(td%pos, td%pos%side)) then
          r = 3 + depth / 3 + min((eval - beta) / 200, 3)
          call do_null(td%pos)
          td%mpc(ply) = -1
          td%dext(ply + 1) = td%dext(ply)
          score = -negamax(td, -beta, -beta + 1, depth - 1 - r, ply + 1, .false.)
          call undo_null(td%pos)
          if (td%stopped) then
             best = 0
             return
          end if
          if (score >= beta) then
             if (score >= MATE_BOUND) score = beta
             best = score
             return
          end if
       end if
    end if

    ! ProbCut : une prise qui dépasse nettement beta en recherche réduite
    if (f_probcut .and. .not. pvnode .and. .not. chk .and. ply > 0 .and. excl == 0 .and. depth >= 5 &
         .and. abs(beta) < MATE_BOUND) then
       rbeta = min(beta + 200, MATE_BOUND - 1)
       if (.not. (hit .and. ttdepth >= depth - 3 .and. ttscore < rbeta)) then
          call gen_moves(td%pos, list, n, .true.)
          call score_moves(td, list, n, scores, ttmove, ply, 0)
          do i = 1, n
             call pick(list, scores, n, i)
             m = list(i)
             if (.not. see_ge(td%pos, m, rbeta - eval)) cycle
             pcm = td%pos%board(iand(m, 63))
             if (.not. make_move(td%pos, m)) cycle
             td%mpc(ply) = pcm; td%mto(ply) = iand(ishft(m, -6), 63)
             td%dext(ply + 1) = td%dext(ply)
             score = -qsearch(td, -rbeta, -rbeta + 1, ply + 1)
             if (score >= rbeta) score = -negamax(td, -rbeta, -rbeta + 1, depth - 4, ply + 1, .true.)
             call unmake_move(td%pos)
             if (td%stopped) then
                best = 0
                return
             end if
             if (score >= rbeta) then
                call tt_store(td%pos%key, m, score_to_tt(score, ply), depth - 3, TT_LOWER)
                best = score
                return
             end if
          end do
       end if
    end if

    ! réduction itérative interne : pas de coup en table, on réduit
    if (f_iir .and. depth >= 4 .and. ttmove == 0) depth = depth - 1

    ! contre-coup du coup précédent
    cm = 0
    if (td%pos%hist_len > 0) then
       prev = td%pos%u_move(td%pos%hist_len)
       if (prev /= 0) then
          prev_to = iand(ishft(prev, -6), 63)
          cm = td%counter(td%pos%board(prev_to), prev_to)
       end if
    else
       prev = 0
    end if

    call gen_moves(td%pos, list, n, .false.)
    call score_moves(td, list, n, scores, ttmove, ply, cm)

    best = -INF
    bestmove = 0
    legal = 0
    nquiets = 0
    ncaps = 0
    do i = 1, n
       call pick(list, scores, n, i)
       m = list(i)
       if (m == excl) cycle
       flag = ishft(m, -12)
       quiet = (iand(flag, 4) == 0 .and. flag < F_PROMO)

       ! élagages dans la boucle (jamais avant un premier coup légal)
       if (ply > 0 .and. best > -MATE_BOUND .and. .not. chk) then
          if (quiet) then
             if (f_lmp .and. depth <= 6 .and. nquiets >= (3 + depth * depth) / merge(1, 2, improving)) cycle
             if (f_fut .and. depth <= 6 .and. .not. pvnode .and. eval + 100 + 110 * depth <= alpha) cycle
          else if (f_seep .and. depth <= 6 .and. scores(i) < 0) then
             if (.not. see_ge(td%pos, m, -90 * depth)) cycle
          end if
       end if

       ! extension singulière : le coup de la table est-il nettement le seul bon ?
       ext = 0
       if (f_sing .and. m == ttmove .and. ply > 0 .and. depth >= 8 .and. excl == 0 .and. hit .and. &
            (ttbound == TT_LOWER .or. ttbound == TT_EXACT) .and. ttdepth >= depth - 3 .and. &
            abs(ttscore) < MATE_BOUND) then
          sbeta = ttscore - 2 * depth
          td%excluded(ply) = m
          score = negamax(td, sbeta - 1, sbeta, (depth - 1) / 2, ply, .false.)
          td%excluded(ply) = 0
          if (td%stopped) then
             best = 0
             return
          end if
          if (score < sbeta) then
             ext = 1
             ! double extension si le coup est très nettement le seul bon
             if (f_sing2 .and. .not. pvnode .and. score < sbeta - 25 .and. td%dext(ply) < 8) ext = 2
          else if (sbeta >= beta) then
             best = sbeta              ! coupure multiple
             return
          else if (f_sing2 .and. ttscore >= beta) then
             ext = -1                  ! extension négative : d'autres coups tiennent aussi
          end if
       end if

       pcm = td%pos%board(iand(m, 63))
       if (.not. make_move(td%pos, m)) cycle
       legal = legal + 1
       td%mpc(ply) = pcm; td%mto(ply) = iand(ishft(m, -6), 63)
       td%dext(ply + 1) = td%dext(ply)
       if (ext >= 2) td%dext(ply + 1) = td%dext(ply) + 1
       gives = in_check(td%pos)
       if (quiet) then
          nquiets = nquiets + 1
          quiets(nquiets) = m
       else if (iand(flag, 4) /= 0) then
          ncaps = ncaps + 1
          caps(ncaps) = m
       end if
       new_depth = depth - 1 + ext

       if (legal == 1) then
          score = -negamax(td, -beta, -alpha, new_depth, ply + 1, .true.)
       else
          r = 0
          if (f_lmr .and. depth >= 3 .and. legal > 1 + merge(1, 0, pvnode) .and. quiet) then
             r = lmr_tab(min(depth, 63), min(legal, 63))
             if (pvnode) r = r - 1
             if (m == td%killers(1, ply) .or. m == td%killers(2, ply) .or. m == cm) r = r - 1
             if (.not. improving) r = r + 1
             if (gives) r = r - 1
             hsum = td%history(pcm, td%mto(ply))
             if (f_conth) then
                hsum = hsum + cont_score(td, ply, pcm, td%mto(ply))
                r = r - hsum / 12000
             else
                r = r - hsum / 8000
             end if
             if (f_lmr2 .and. ttmove /= 0) then
                if (iand(ishft(ttmove, -12), 4) /= 0) r = r + 1     ! coup de table tactique
             end if
             r = max(0, min(r, new_depth - 1))
          else if (f_lmr2 .and. depth >= 3 .and. legal > 3 .and. .not. quiet .and. scores(i) < 0) then
             ! prises perdantes (SEE < 0) : réduction modérée
             r = max(0, min(lmr_tab(min(depth, 63), min(legal, 63)) / 2, new_depth - 1))
          end if
          score = -negamax(td, -alpha - 1, -alpha, new_depth - r, ply + 1, .true.)
          if (score > alpha .and. r > 0) &
               score = -negamax(td, -alpha - 1, -alpha, new_depth, ply + 1, .true.)
          if (score > alpha .and. score < beta) &
               score = -negamax(td, -beta, -alpha, new_depth, ply + 1, .true.)
       end if
       call unmake_move(td%pos)
       if (td%stopped) then
          best = 0
          return
       end if

       if (score > best) then
          best = score
          bestmove = m
          if (score > alpha) then
             alpha = score
             td%pv_table(ply, ply) = m
             do k = ply + 1, td%pv_len(ply + 1) - 1
                td%pv_table(ply, k) = td%pv_table(ply + 1, k)
             end do
             td%pv_len(ply) = max(td%pv_len(ply + 1), ply + 1)
             if (ply == 0) td%root_best = m
             if (alpha >= beta) then
                bonus = min(16 * depth * depth, 1600)
                if (f_caph) then
                   ! prise qui coupe : bonus ; autres prises essayées : malus
                   do k = 1, ncaps
                      if (caps(k) == m) cycle
                      call hist_update(td%capt_hist(td%pos%board(iand(caps(k), 63)), &
                           iand(ishft(caps(k), -6), 63), cap_type(td, caps(k))), -bonus)
                   end do
                   if (.not. quiet .and. iand(flag, 4) /= 0) &
                        call hist_update(td%capt_hist(td%pos%board(iand(m, 63)), &
                        iand(ishft(m, -6), 63), cap_type(td, m)), bonus)
                end if
                if (quiet) then
                   if (td%killers(1, ply) /= m) then
                      td%killers(2, ply) = td%killers(1, ply)
                      td%killers(1, ply) = m
                   end if
                   if (prev /= 0) td%counter(td%pos%board(prev_to), prev_to) = m
                   do k = 1, nquiets
                      pc = td%pos%board(iand(quiets(k), 63))
                      to = iand(ishft(quiets(k), -6), 63)
                      if (quiets(k) == m) then
                         call hist_update(td%history(pc, to), bonus)
                         if (f_conth) call cont_update(td, ply, pc, to, bonus)
                      else
                         call hist_update(td%history(pc, to), -bonus)
                         if (f_conth) call cont_update(td, ply, pc, to, -bonus)
                      end if
                   end do
                end if
                exit
             end if
          end if
       end if
    end do

    if (legal == 0) then
       if (excl /= 0) then
          best = alpha               ! seul coup exclu : pas de conclusion
       else if (chk) then
          best = -MATE + ply
       else
          best = 0
       end if
       return
    end if
    if (excl /= 0) return

    if (best >= beta) then
       bound = TT_LOWER
    else if (best > alpha_in) then
       bound = TT_EXACT
    else
       bound = TT_UPPER
    end if
    call tt_store(td%pos%key, bestmove, score_to_tt(best, ply), depth, bound)

    ! mise à jour de l'historique de correction
    if (f_corr .and. .not. chk .and. abs(best) < MATE_BOUND) then
       if (bestmove == 0 .or. (iand(ishft(bestmove, -12), 4) == 0 .and. ishft(bestmove, -12) < F_PROMO)) then
          if (.not. (bound == TT_LOWER .and. best <= seval) .and. .not. (bound == TT_UPPER .and. best >= seval)) then
             ci = corr_index(td%pos)
             err = (best - seval) * CORR_GRAIN
             w = min(depth + 1, 16)
             td%corr(td%pos%side, ci) = max(-128 * CORR_GRAIN, min(128 * CORR_GRAIN, &
                  (td%corr(td%pos%side, ci) * (256 - w) + err * w) / 256))
          end if
       end if
    end if
  end function negamax

  pure integer function score_to_tt(s, ply)
    integer, intent(in) :: s, ply
    score_to_tt = s
    if (s >= MATE_BOUND) score_to_tt = s + ply
    if (s <= -MATE_BOUND) score_to_tt = s - ply
  end function

  pure integer function score_from_tt(s, ply)
    integer, intent(in) :: s, ply
    score_from_tt = s
    if (s >= MATE_BOUND) score_from_tt = s - ply
    if (s <= -MATE_BOUND) score_from_tt = s + ply
  end function

  ! ------------------------------------------------------------------
  !  Fil principal : approfondissement itératif + fenêtres d'aspiration
  ! ------------------------------------------------------------------
  subroutine main_search(td, best_move, first_legal, legal)
    type(thread_t), intent(inout) :: td
    integer, intent(out) :: best_move
    integer, intent(in) :: first_legal, legal
    integer :: d, score, prev_score, alpha, beta, delta, k, prev_best, stable
    integer(i8) :: ms, tot, soft
    character(len=:), allocatable :: line
    character(len=96) :: buf

    best_move = 0
    prev_score = 0
    prev_best = 0
    stable = 0
    if (legal == 0) return
    do d = 1, lim_depth
       td%seldepth = 0
       if (f_asp .and. d >= 5) then
          delta = 20
          alpha = max(prev_score - delta, -INF); beta = min(prev_score + delta, INF)
       else
          delta = INF
          alpha = -INF; beta = INF
       end if
       do
          score = negamax(td, alpha, beta, d, 0, .true.)
          if (td%stopped) exit
          if (score <= alpha) then
             beta = (alpha + beta) / 2
             alpha = max(score - delta, -INF)
          else if (score >= beta) then
             beta = min(score + delta, INF)
          else
             exit
          end if
          delta = delta + delta / 2
       end do
       if (td%stopped) then
          if (td%root_best /= 0) best_move = td%root_best
          exit
       end if
       best_move = td%pv_table(0, 0)
       ms = elapsed_ms()
       tot = 0
       do k = 0, num_threads - 1
          tot = tot + threads(k)%nodes
       end do

       write(buf, '("info depth ",I0," seldepth ",I0)') d, td%seldepth
       line = trim(buf)
       if (abs(score) >= MATE_BOUND) then
          if (score > 0) then
             write(buf, '(" score mate ",I0)') (MATE - score + 1) / 2
          else
             write(buf, '(" score mate ",I0)') -(MATE + score) / 2
          end if
       else
          write(buf, '(" score cp ",I0)') score
       end if
       line = line // trim(buf)
       write(buf, '(" nodes ",I0," nps ",I0," hashfull ",I0," time ",I0)') &
            tot, tot * 1000_i8 / max(ms, 1_i8), tt_hashfull(), ms
       line = line // trim(buf) // ' pv'
       do k = 0, td%pv_len(0) - 1
          line = line // ' ' // trim(move_to_str(td%pv_table(0, k)))
       end do
       if (.not. silent) then
          write(output_unit, '(A)') line
          flush(output_unit)
       end if
       last_score = score
       last_depth = d

       if (lim_nodes > 0 .and. td%nodes >= lim_nodes) exit
       ! stabilité du meilleur coup : temps réduit s'il ne change plus,
       ! augmenté s'il vient de changer
       if (best_move == prev_best) then
          stable = min(stable + 1, 6)
       else
          stable = 0
       end if
       prev_best = best_move
       if (use_time .and. .not. was_pondering) then
          if (legal == 1) exit
          soft = soft_ms
          if (f_tstab) then
             soft = soft_ms * (130 - 12 * stable) / 100
             if (abs(score - prev_score) > 40) soft = soft * 13 / 10
          end if
          if (ms >= min(soft, hard_ms) * 55 / 100) exit
       end if
       prev_score = score
       if (.not. infinite .and. .not. was_pondering .and. abs(score) >= MATE_BOUND .and. &
            d >= 2 * (MATE - abs(score)) + 2) exit
    end do
    if (best_move == 0) best_move = first_legal
  end subroutine main_search

  ! Recherche silencieuse à nombre de nœuds fixe (génération de données)
  subroutine search_fixed(p, nodes_lim, best, score)
    type(position_t), intent(in) :: p
    integer(i8), intent(in) :: nodes_lim
    integer, intent(out) :: best, score
    integer :: list(MAXMOVES), n, i, legal, first_legal
    type(thread_t), pointer :: td
    td => threads(0)
    call system_clock(t_start, t_rate)
    spos = p
    lim_depth = MAXPLY - 1; lim_nodes = nodes_lim
    use_time = .false.; infinite = .false.
    silent = .true.
    call tt_new_search()
    td%pos = p; td%nodes = 0; td%stopped = .false.; td%killers = 0
    td%history = td%history / 2; td%root_best = 0
    call gen_moves(td%pos, list, n, .false.)
    legal = 0; first_legal = 0
    do i = 1, n
       if (make_move(td%pos, list(i))) then
          call unmake_move(td%pos)
          legal = legal + 1
          if (first_legal == 0) first_legal = list(i)
       end if
    end do
    last_score = 0
    call main_search(td, best, first_legal, legal)
    score = last_score
  end subroutine search_fixed

  ! Score de quiescence (pour ne garder que des positions calmes)
  integer function qscore(p)
    type(position_t), intent(in) :: p
    threads(0)%pos = p
    threads(0)%stopped = .false.
    threads(0)%nodes = 1
    lim_nodes = 0; use_time = .false.
    qscore = qsearch(threads(0), -INF, INF, 0)
  end function qscore

  ! Fils auxiliaires (Lazy SMP) : même racine, profondeurs décalées.
  ! Avec dev_threadskip, chaque fil saute certaines profondeurs selon un
  ! motif propre (diversification des recherches).
  subroutine helper_search(td)
    type(thread_t), intent(inout) :: td
    integer, parameter :: SKIP_SIZE(0:19) = [1,1,2,2,2,2,3,3,3,3,3,3,4,4,4,4,4,4,4,4]
    integer, parameter :: SKIP_PHASE(0:19) = [0,1,0,1,2,3,0,1,2,3,4,5,0,1,2,3,4,5,6,7]
    integer :: d, score, i
    if (f_tskip) then
       i = mod(td%id - 1, 20)
       d = 1
       do while (d < MAXPLY - 1)
          if (mod((d + SKIP_PHASE(i)) / SKIP_SIZE(i), 2) == 0) then
             score = negamax(td, -INF, INF, d, 0, .true.)
             if (td%stopped) exit
          end if
          d = d + 1
       end do
    else
       d = 1 + mod(td%id, 2)
       do while (d < MAXPLY - 1)
          score = negamax(td, -INF, INF, d, 0, .true.)
          if (td%stopped) exit
          d = d + 1
       end do
    end if
  end subroutine helper_search

  subroutine run_search()
    integer :: best_move, list(MAXMOVES), n, i, legal, first_legal, f, k, tid

    call system_clock(t_start, t_rate)
    call tt_new_search()
    !$omp atomic write
    abort_helpers = 0
    do k = 0, num_threads - 1
       threads(k)%pos = spos
       threads(k)%nodes = 0
       threads(k)%stopped = .false.
       threads(k)%killers = 0
       threads(k)%history = threads(k)%history / 2
       threads(k)%root_best = 0
       threads(k)%seldepth = 0
       ! historiques partagés au départ : les auxiliaires reprennent ceux du fil principal
       if (f_hcopy .and. k > 0) then
          threads(k)%history = threads(0)%history
          threads(k)%cont = threads(0)%cont
          threads(k)%capt_hist = threads(0)%capt_hist
          threads(k)%corr = threads(0)%corr
       end if
    end do

    call gen_moves(spos, list, n, .false.)
    legal = 0; first_legal = 0
    do i = 1, n
       if (make_move(spos, list(i))) then
          call unmake_move(spos)
          legal = legal + 1
          if (first_legal == 0) first_legal = list(i)
       end if
    end do

    best_move = 0
    if (num_threads == 1) then
       call main_search(threads(0), best_move, first_legal, legal)
    else
       !$omp parallel num_threads(num_threads) private(tid)
       tid = omp_get_thread_num()
       if (tid == 0) then
          call main_search(threads(0), best_move, first_legal, legal)
          !$omp atomic write
          abort_helpers = 1
       else if (legal > 0) then
          call helper_search(threads(tid))
       end if
       !$omp end parallel
    end if

    if (infinite .or. was_pondering) then
       do
          !$omp atomic read
          f = stop_flag
          if (f /= 0) exit
          if (.not. infinite) then
             !$omp atomic read
             f = pondering
             if (f == 0) exit
          end if
       end do
    end if
    was_pondering = .false.

    if (best_move == 0) best_move = first_legal
    if (.not. silent) then
       if (threads(0)%pv_len(0) >= 2 .and. threads(0)%pv_table(0, 0) == best_move) then
          write(output_unit, '(A)') 'bestmove ' // trim(move_to_str(best_move)) // ' ponder ' // &
               trim(move_to_str(threads(0)%pv_table(0, 1)))
       else
          write(output_unit, '(A)') 'bestmove ' // trim(move_to_str(best_move))
       end if
    end if
    flush(output_unit)
  end subroutine run_search

  ! Mesure du multi-fil : 8 positions, temps fixe par position, pour
  ! 1, 2, 4 et 8 fils (ou jusqu'à maxt) : nœuds/s et profondeur atteinte.
  subroutine bench_threads(ms_per_pos, maxt)
    integer, intent(in) :: ms_per_pos, maxt
    character(len=90), parameter :: fens(8) = [character(len=90) :: &
         'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1', &
         'r1bqkb1r/pppp1ppp/2n2n2/4p3/2B1P3/5N2/PPPP1PPP/RNBQK2R w KQkq - 4 4', &
         'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1', &
         'r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P3/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10', &
         '2r3k1/pp3ppp/2n1b3/3p4/3P4/2N1B3/PP3PPP/2R3K1 w - - 0 1', &
         '8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1', &
         'r1bq1rk1/pp2bppp/2n1pn2/3p4/2PP4/2N1PN2/PP3PPP/R2QKB1R w KQ - 0 8', &
         '6k1/5ppp/8/3pP3/3P4/8/5PPP/6K1 w - - 0 1']
    integer :: t, k, i, dsum
    integer(i8) :: nodes_t, t0, t1, rate
    logical :: ok
    real(8) :: sec
    t = 1
    silent = .true.
    do while (t <= maxt)
       call set_threads(t)
       nodes_t = 0; dsum = 0
       call system_clock(t0, rate)
       do i = 1, 8
          call tt_clear()
          call set_fen(spos, trim(fens(i)), ok)
          call set_limits(0, 0_i8, ms_per_pos, 0, 0, 0, 0, 0, .false.)
          !$omp atomic write
          stop_flag = 0
          call run_search()
          do k = 0, num_threads - 1
             nodes_t = nodes_t + threads(k)%nodes
          end do
          dsum = dsum + last_depth
       end do
       call system_clock(t1)
       sec = real(t1 - t0, 8) / real(rate, 8)
       write(output_unit, '("Threads ",I2," : ",I0," noeuds/s   profondeur moyenne ",F0.1)') &
            t, int(real(nodes_t, 8) / sec, i8), real(dsum, 8) / 8d0
       flush(output_unit)
       t = t * 2
    end do
    silent = .false.
    call set_threads(1)
  end subroutine bench_threads

end module sybil_search
