! =====================================================================
!  SYBIL Fortran — position, FEN, jouer / annuler un coup, attaques
! =====================================================================
module sybil_board
  use sybil_types
  use sybil_bitboards
  use sybil_zobrist
  use sybil_evaltab
  implicit none
  private

  public :: position_t, set_fen, get_fen, print_board, compute_key
  public :: make_move, unmake_move, is_attacked, in_check, king_square
  public :: board_init, is_repetition, is_repetition_ply, do_move, do_null, undo_null, see_ge, attackers_to

  type :: position_t
     integer(i8) :: pieces(0:11) = 0     ! un bitboard par pièce
     integer(i8) :: occ(0:2) = 0         ! blancs, noirs, toutes
     integer     :: board(0:63) = EMPTY  ! pièce sur chaque case
     integer     :: side = WHITE
     integer     :: castle = 0
     integer     :: ep = -1              ! case de prise en passant ou -1
     integer     :: halfmove = 0
     integer     :: fullmove = 1
     integer(i8) :: key = 0
     integer(i8) :: pawn_key = 0         ! clé Zobrist des seuls pions
     integer     :: mg = 0, eg = 0       ! évaluation incrémentale (point de vue Blancs)
     integer     :: phase = 0            ! 24 = début de partie, 0 = finale
     ! pile d'annulation
     integer     :: hist_len = 0
     integer     :: u_move(MAXHIST), u_cap(MAXHIST), u_castle(MAXHIST)
     integer     :: u_ep(MAXHIST), u_half(MAXHIST)
     integer(i8) :: u_key(MAXHIST)
  end type position_t

  integer, save :: castle_mask(0:63)

contains

  subroutine board_init()
    castle_mask = 15
    castle_mask(4)  = iand(15, not(CR_WK + CR_WQ))   ! e1
    castle_mask(7)  = iand(15, not(CR_WK))           ! h1
    castle_mask(0)  = iand(15, not(CR_WQ))           ! a1
    castle_mask(60) = iand(15, not(CR_BK + CR_BQ))   ! e8
    castle_mask(63) = iand(15, not(CR_BK))           ! h8
    castle_mask(56) = iand(15, not(CR_BQ))           ! a8
  end subroutine board_init

  ! ------------------------------------------------------------------
  pure subroutine add_piece(p, pc, sq)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: pc, sq
    integer :: c
    c = pc / 6
    p%board(sq) = pc
    p%pieces(pc) = ibset(p%pieces(pc), sq)
    p%occ(c) = ibset(p%occ(c), sq)
    p%occ(2) = ibset(p%occ(2), sq)
    if (mod(pc, 6) == PAWN) p%pawn_key = ieor(p%pawn_key, z_piece(pc, sq))
    p%mg = p%mg + pst_mg(pc, sq)
    p%eg = p%eg + pst_eg(pc, sq)
    p%phase = p%phase + PHASE_INC(mod(pc, 6))
  end subroutine

  pure subroutine remove_piece(p, pc, sq)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: pc, sq
    integer :: c
    c = pc / 6
    p%board(sq) = EMPTY
    p%pieces(pc) = ibclr(p%pieces(pc), sq)
    p%occ(c) = ibclr(p%occ(c), sq)
    p%occ(2) = ibclr(p%occ(2), sq)
    if (mod(pc, 6) == PAWN) p%pawn_key = ieor(p%pawn_key, z_piece(pc, sq))
    p%mg = p%mg - pst_mg(pc, sq)
    p%eg = p%eg - pst_eg(pc, sq)
    p%phase = p%phase - PHASE_INC(mod(pc, 6))
  end subroutine

  pure integer function king_square(p, c)
    type(position_t), intent(in) :: p
    integer, intent(in) :: c
    king_square = trailz(p%pieces(c*6 + KING))
  end function

  ! La case sq est-elle attaquée par la couleur by ?
  pure logical function is_attacked(p, sq, by)
    type(position_t), intent(in) :: p
    integer, intent(in) :: sq, by
    integer :: b6
    b6 = by * 6
    is_attacked = .true.
    if (iand(pawn_att(sq, 1 - by), p%pieces(b6 + PAWN)) /= 0) return
    if (iand(knight_att(sq), p%pieces(b6 + KNIGHT)) /= 0) return
    if (iand(king_att(sq), p%pieces(b6 + KING)) /= 0) return
    if (iand(bishop_attacks(sq, p%occ(2)), ior(p%pieces(b6 + BISHOP), p%pieces(b6 + QUEEN))) /= 0) return
    if (iand(rook_attacks(sq, p%occ(2)), ior(p%pieces(b6 + ROOK), p%pieces(b6 + QUEEN))) /= 0) return
    is_attacked = .false.
  end function is_attacked

  ! Répétition depuis le dernier coup irréversible (une seule suffit)
  pure logical function is_repetition(p)
    type(position_t), intent(in) :: p
    integer :: k, lo
    is_repetition = .false.
    lo = max(1, p%hist_len - p%halfmove + 1)
    k = p%hist_len - 1
    do while (k >= lo)
       if (p%u_key(k) == p%key) then
          is_repetition = .true.
          return
       end if
       k = k - 2
    end do
  end function is_repetition

  ! Répétition vue depuis la recherche (ply = distance à la racine) :
  ! une seule répétition suffit si la position précédente est dans
  ! l'arbre de recherche ; sinon (historique de la partie) il en faut
  ! deux, c'est-à-dire une triple répétition réelle.
  pure logical function is_repetition_ply(p, ply)
    type(position_t), intent(in) :: p
    integer, intent(in) :: ply
    integer :: k, lo, cnt
    is_repetition_ply = .false.
    cnt = 0
    lo = max(1, p%hist_len - p%halfmove + 1)
    k = p%hist_len - 1
    do while (k >= lo)
       if (p%u_key(k) == p%key) then
          if (p%hist_len - (k - 1) < ply) then
             is_repetition_ply = .true.
             return
          end if
          cnt = cnt + 1
          if (cnt >= 2) then
             is_repetition_ply = .true.
             return
          end if
       end if
       k = k - 2
    end do
  end function is_repetition_ply

  pure logical function in_check(p)
    type(position_t), intent(in) :: p
    in_check = is_attacked(p, king_square(p, p%side), 1 - p%side)
  end function

  pure integer(i8) function compute_key(p)
    type(position_t), intent(in) :: p
    integer :: sq
    compute_key = 0
    do sq = 0, 63
       if (p%board(sq) /= EMPTY) compute_key = ieor(compute_key, z_piece(p%board(sq), sq))
    end do
    if (p%side == BLACK) compute_key = ieor(compute_key, z_side)
    compute_key = ieor(compute_key, z_castle(p%castle))
    if (p%ep >= 0) compute_key = ieor(compute_key, z_ep(mod(p%ep, 8)))
  end function compute_key

  ! ------------------------------------------------------------------
  ! Joue un coup pseudo-légal (procédure pure). legal = .false. si le
  ! coup laisse le roi en échec : il est alors déjà annulé.
  pure subroutine do_move(p, m, legal)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: m
    logical, intent(out) :: legal
    integer :: from, to, flag, us, them, pc, cp, newpc, h, capsq, epsq, newc, rk, rf, rt
    integer(i8) :: key

    from = iand(m, 63); to = iand(ishft(m, -6), 63); flag = ishft(m, -12)
    us = p%side; them = 1 - us
    pc = p%board(from)

    h = p%hist_len + 1
    p%hist_len = h
    p%u_move(h) = m; p%u_castle(h) = p%castle; p%u_ep(h) = p%ep
    p%u_half(h) = p%halfmove; p%u_key(h) = p%key; p%u_cap(h) = EMPTY

    key = p%key
    if (p%ep >= 0) key = ieor(key, z_ep(mod(p%ep, 8)))
    p%ep = -1
    p%halfmove = p%halfmove + 1

    if (flag == F_EP) then
       if (us == WHITE) then
          capsq = to - 8
       else
          capsq = to + 8
       end if
       cp = p%board(capsq)
       call remove_piece(p, cp, capsq)
       key = ieor(key, z_piece(cp, capsq))
       p%u_cap(h) = cp
       p%halfmove = 0
    else if (iand(flag, 4) /= 0) then
       cp = p%board(to)
       call remove_piece(p, cp, to)
       key = ieor(key, z_piece(cp, to))
       p%u_cap(h) = cp
       p%halfmove = 0
    end if

    call remove_piece(p, pc, from)
    key = ieor(key, z_piece(pc, from))
    if (flag >= F_PROMO) then
       newpc = us*6 + iand(flag, 3) + 1
    else
       newpc = pc
    end if
    call add_piece(p, newpc, to)
    key = ieor(key, z_piece(newpc, to))
    if (mod(pc, 6) == PAWN) p%halfmove = 0

    if (flag == F_KCASTLE .or. flag == F_QCASTLE) then
       if (flag == F_KCASTLE) then
          rf = from + 3; rt = from + 1
       else
          rf = from - 4; rt = from - 1
       end if
       rk = us*6 + ROOK
       call remove_piece(p, rk, rf)
       call add_piece(p, rk, rt)
       key = ieor(key, ieor(z_piece(rk, rf), z_piece(rk, rt)))
    else if (flag == F_DOUBLE) then
       epsq = (from + to) / 2
       ! n'activer la prise en passant que si un pion adverse peut la jouer
       if (iand(pawn_att(epsq, us), p%pieces(them*6 + PAWN)) /= 0) then
          p%ep = epsq
          key = ieor(key, z_ep(mod(epsq, 8)))
       end if
    end if

    newc = iand(iand(p%castle, castle_mask(from)), castle_mask(to))
    if (newc /= p%castle) then
       key = ieor(key, ieor(z_castle(p%castle), z_castle(newc)))
       p%castle = newc
    end if

    p%side = them
    key = ieor(key, z_side)
    if (us == BLACK) p%fullmove = p%fullmove + 1
    p%key = key

    legal = .not. is_attacked(p, trailz(p%pieces(us*6 + KING)), them)
    if (.not. legal) call unmake_move(p)
  end subroutine do_move

  ! Forme fonction, pratique dans la recherche
  logical function make_move(p, m)
    type(position_t), intent(inout) :: p
    integer, intent(in) :: m
    call do_move(p, m, make_move)
  end function make_move

  ! Coup nul (pour l'élagage du coup nul) : on passe le trait
  pure subroutine do_null(p)
    type(position_t), intent(inout) :: p
    integer :: h
    h = p%hist_len + 1
    p%hist_len = h
    p%u_move(h) = 0; p%u_castle(h) = p%castle; p%u_ep(h) = p%ep
    p%u_half(h) = p%halfmove; p%u_key(h) = p%key; p%u_cap(h) = EMPTY
    if (p%ep >= 0) p%key = ieor(p%key, z_ep(mod(p%ep, 8)))
    p%ep = -1
    p%halfmove = 0          ! la recherche de répétition ne traverse pas le coup nul
    p%side = 1 - p%side
    p%key = ieor(p%key, z_side)
  end subroutine do_null

  pure subroutine undo_null(p)
    type(position_t), intent(inout) :: p
    integer :: h
    h = p%hist_len
    p%side = 1 - p%side
    p%castle = p%u_castle(h); p%ep = p%u_ep(h)
    p%halfmove = p%u_half(h); p%key = p%u_key(h)
    p%hist_len = h - 1
  end subroutine undo_null

  ! Toutes les pièces (des deux camps) qui attaquent sq avec l'occupation occ
  pure integer(i8) function attackers_to(p, sq, occ)
    type(position_t), intent(in) :: p
    integer, intent(in) :: sq
    integer(i8), intent(in) :: occ
    integer(i8) :: bq, rq
    bq = ior(ior(p%pieces(BISHOP), p%pieces(QUEEN)), ior(p%pieces(6+BISHOP), p%pieces(6+QUEEN)))
    rq = ior(ior(p%pieces(ROOK), p%pieces(QUEEN)), ior(p%pieces(6+ROOK), p%pieces(6+QUEEN)))
    attackers_to = ior(ior(iand(pawn_att(sq, BLACK), p%pieces(PAWN)), &
                           iand(pawn_att(sq, WHITE), p%pieces(6+PAWN))), &
                   ior(ior(iand(knight_att(sq), ior(p%pieces(KNIGHT), p%pieces(6+KNIGHT))), &
                           iand(king_att(sq), ior(p%pieces(KING), p%pieces(6+KING)))), &
                       ior(iand(bishop_attacks(sq, occ), bq), iand(rook_attacks(sq, occ), rq))))
  end function attackers_to

  ! Échange statique (SEE) : le coup gagne-t-il au moins « threshold » ?
  pure logical function see_ge(p, m, threshold)
    type(position_t), intent(in) :: p
    integer, intent(in) :: m, threshold
    integer, parameter :: SV(0:6) = [100, 320, 330, 500, 900, 20000, 0]
    integer :: from, to, flag, swap, stm, res, victim
    integer(i8) :: occ, att, stm_att, bb, bq, rq

    from = iand(m, 63); to = iand(ishft(m, -6), 63); flag = ishft(m, -12)
    if (flag == F_KCASTLE .or. flag == F_QCASTLE .or. flag == F_EP .or. flag >= F_PROMO) then
       see_ge = (0 >= threshold)
       return
    end if
    victim = 6
    if (p%board(to) /= EMPTY) victim = mod(p%board(to), 6)
    swap = SV(victim) - threshold
    if (swap < 0) then
       see_ge = .false.
       return
    end if
    swap = SV(mod(p%board(from), 6)) - swap
    if (swap <= 0) then
       see_ge = .true.
       return
    end if
    occ = ieor(p%occ(2), ior(ishft(1_i8, from), ishft(1_i8, to)))
    stm = p%side
    att = attackers_to(p, to, occ)
    bq = ior(ior(p%pieces(BISHOP), p%pieces(QUEEN)), ior(p%pieces(6+BISHOP), p%pieces(6+QUEEN)))
    rq = ior(ior(p%pieces(ROOK), p%pieces(QUEEN)), ior(p%pieces(6+ROOK), p%pieces(6+QUEEN)))
    res = 1
    do
       stm = 1 - stm
       att = iand(att, occ)
       stm_att = iand(att, p%occ(stm))
       if (stm_att == 0) exit
       res = ieor(res, 1)
       bb = iand(stm_att, p%pieces(stm*6 + PAWN))
       if (bb /= 0) then
          swap = SV(PAWN) - swap
          if (swap < res) exit
          occ = ieor(occ, iand(bb, -bb))
          att = ior(att, iand(bishop_attacks(to, occ), bq))
          cycle
       end if
       bb = iand(stm_att, p%pieces(stm*6 + KNIGHT))
       if (bb /= 0) then
          swap = SV(KNIGHT) - swap
          if (swap < res) exit
          occ = ieor(occ, iand(bb, -bb))
          cycle
       end if
       bb = iand(stm_att, p%pieces(stm*6 + BISHOP))
       if (bb /= 0) then
          swap = SV(BISHOP) - swap
          if (swap < res) exit
          occ = ieor(occ, iand(bb, -bb))
          att = ior(att, iand(bishop_attacks(to, occ), bq))
          cycle
       end if
       bb = iand(stm_att, p%pieces(stm*6 + ROOK))
       if (bb /= 0) then
          swap = SV(ROOK) - swap
          if (swap < res) exit
          occ = ieor(occ, iand(bb, -bb))
          att = ior(att, iand(rook_attacks(to, occ), rq))
          cycle
       end if
       bb = iand(stm_att, p%pieces(stm*6 + QUEEN))
       if (bb /= 0) then
          swap = SV(QUEEN) - swap
          if (swap < res) exit
          occ = ieor(occ, iand(bb, -bb))
          att = ior(att, ior(iand(bishop_attacks(to, occ), bq), iand(rook_attacks(to, occ), rq)))
          cycle
       end if
       ! roi : il ne peut prendre que si l'adversaire n'a plus d'attaquant
       if (iand(att, not(p%occ(stm))) /= 0) res = ieor(res, 1)
       exit
    end do
    see_ge = (res /= 0)
  end function see_ge

  pure subroutine unmake_move(p)
    type(position_t), intent(inout) :: p
    integer :: h, m, from, to, flag, us, pc, orig, cp, capsq, rk

    h = p%hist_len
    m = p%u_move(h)
    from = iand(m, 63); to = iand(ishft(m, -6), 63); flag = ishft(m, -12)
    p%side = 1 - p%side
    us = p%side

    pc = p%board(to)
    call remove_piece(p, pc, to)
    if (flag >= F_PROMO) then
       orig = us*6 + PAWN
    else
       orig = pc
    end if
    call add_piece(p, orig, from)

    rk = us*6 + ROOK
    if (flag == F_KCASTLE) then
       call remove_piece(p, rk, from + 1)
       call add_piece(p, rk, from + 3)
    else if (flag == F_QCASTLE) then
       call remove_piece(p, rk, from - 1)
       call add_piece(p, rk, from - 4)
    end if

    cp = p%u_cap(h)
    if (cp /= EMPTY) then
       if (flag == F_EP) then
          if (us == WHITE) then
             capsq = to - 8
          else
             capsq = to + 8
          end if
          call add_piece(p, cp, capsq)
       else
          call add_piece(p, cp, to)
       end if
    end if

    p%castle = p%u_castle(h); p%ep = p%u_ep(h)
    p%halfmove = p%u_half(h); p%key = p%u_key(h)
    if (us == BLACK) p%fullmove = p%fullmove - 1
    p%hist_len = h - 1
  end subroutine unmake_move

  ! ------------------------------------------------------------------
  subroutine set_fen(p, fen, ok)
    type(position_t), intent(inout) :: p
    character(len=*), intent(in) :: fen
    logical, intent(out) :: ok
    character(len=128) :: fld(6)
    integer :: nf, i, j, n, r, f, pc, ios, c

    ok = .false.
    p%pieces = 0; p%occ = 0; p%board = EMPTY
    p%mg = 0; p%eg = 0; p%phase = 0; p%pawn_key = 0
    p%side = WHITE; p%castle = 0; p%ep = -1
    p%halfmove = 0; p%fullmove = 1; p%hist_len = 0

    ! découpage en champs
    fld = ' '; nf = 0; i = 1; n = len_trim(fen)
    do while (i <= n .and. nf < 6)
       do while (i <= n)
          if (fen(i:i) /= ' ') exit
          i = i + 1
       end do
       if (i > n) exit
       j = i
       do while (j <= n)
          if (fen(j:j) == ' ') exit
          j = j + 1
       end do
       nf = nf + 1
       fld(nf) = fen(i:j-1)
       i = j
    end do
    if (nf < 2) return

    ! placement
    r = 7; f = 0
    do i = 1, len_trim(fld(1))
       c = ichar(fld(1)(i:i))
       if (fld(1)(i:i) == '/') then
          r = r - 1; f = 0
          if (r < 0) return
       else if (c >= ichar('1') .and. c <= ichar('8')) then
          f = f + c - ichar('0')
       else
          pc = index(PIECE_CHARS, fld(1)(i:i)) - 1
          if (pc < 0 .or. f > 7) return
          call add_piece(p, pc, r*8 + f)
          f = f + 1
       end if
    end do
    if (popcnt(p%pieces(WHITE*6 + KING)) /= 1 .or. popcnt(p%pieces(BLACK*6 + KING)) /= 1) return

    if (fld(2)(1:1) == 'b') then
       p%side = BLACK
    else if (fld(2)(1:1) == 'w') then
       p%side = WHITE
    else
       return
    end if

    if (nf >= 3) then
       do i = 1, len_trim(fld(3))
          select case (fld(3)(i:i))
          case ('K'); if (p%board(4) == WHITE*6+KING .and. p%board(7) == WHITE*6+ROOK) &
               p%castle = ior(p%castle, CR_WK)
          case ('Q'); if (p%board(4) == WHITE*6+KING .and. p%board(0) == WHITE*6+ROOK) &
               p%castle = ior(p%castle, CR_WQ)
          case ('k'); if (p%board(60) == BLACK*6+KING .and. p%board(63) == BLACK*6+ROOK) &
               p%castle = ior(p%castle, CR_BK)
          case ('q'); if (p%board(60) == BLACK*6+KING .and. p%board(56) == BLACK*6+ROOK) &
               p%castle = ior(p%castle, CR_BQ)
          end select
       end do
    end if

    if (nf >= 4) then
       if (fld(4)(1:1) /= '-' .and. len_trim(fld(4)) >= 2) then
          f = ichar(fld(4)(1:1)) - ichar('a')
          r = ichar(fld(4)(2:2)) - ichar('1')
          if (f >= 0 .and. f <= 7 .and. (r == 2 .or. r == 5)) then
             p%ep = r*8 + f
             ! normalisation : seulement si une prise est possible
             if (iand(pawn_att(p%ep, 1 - p%side), p%pieces(p%side*6 + PAWN)) == 0) p%ep = -1
          end if
       end if
    end if

    if (nf >= 5) then
       read(fld(5), *, iostat=ios) p%halfmove
       if (ios /= 0) p%halfmove = 0
    end if
    if (nf >= 6) then
       read(fld(6), *, iostat=ios) p%fullmove
       if (ios /= 0 .or. p%fullmove < 1) p%fullmove = 1
    end if

    ! le camp qui n'a pas le trait ne doit pas être en échec
    if (is_attacked(p, king_square(p, 1 - p%side), p%side)) return

    p%key = compute_key(p)
    ok = .true.
  end subroutine set_fen

  function get_fen(p) result(s)
    type(position_t), intent(in) :: p
    character(len=:), allocatable :: s
    character(len=16) :: buf
    integer :: r, f, e, pc
    s = ''
    do r = 7, 0, -1
       e = 0
       do f = 0, 7
          pc = p%board(r*8 + f)
          if (pc == EMPTY) then
             e = e + 1
          else
             if (e > 0) s = s // achar(48 + e)
             e = 0
             s = s // PIECE_CHARS(pc+1:pc+1)
          end if
       end do
       if (e > 0) s = s // achar(48 + e)
       if (r > 0) s = s // '/'
    end do
    if (p%side == WHITE) then
       s = s // ' w '
    else
       s = s // ' b '
    end if
    if (p%castle == 0) then
       s = s // '-'
    else
       if (iand(p%castle, CR_WK) /= 0) s = s // 'K'
       if (iand(p%castle, CR_WQ) /= 0) s = s // 'Q'
       if (iand(p%castle, CR_BK) /= 0) s = s // 'k'
       if (iand(p%castle, CR_BQ) /= 0) s = s // 'q'
    end if
    if (p%ep < 0) then
       s = s // ' -'
    else
       s = s // ' ' // achar(97 + mod(p%ep, 8)) // achar(49 + p%ep / 8)
    end if
    write(buf, '(I0,1X,I0)') p%halfmove, p%fullmove
    s = s // ' ' // trim(buf)
  end function get_fen

  subroutine print_board(p, unit)
    type(position_t), intent(in) :: p
    integer, intent(in) :: unit
    integer :: r, f, pc
    character(len=40) :: line
    write(unit, '(A)') ' +---+---+---+---+---+---+---+---+'
    do r = 7, 0, -1
       line = ' |'
       do f = 0, 7
          pc = p%board(r*8 + f)
          if (pc == EMPTY) then
             line = trim(line) // '   |'
          else
             line = trim(line) // ' ' // PIECE_CHARS(pc+1:pc+1) // ' |'
          end if
       end do
       write(unit, '(A,1X,I0)') trim(line), r + 1
       write(unit, '(A)') ' +---+---+---+---+---+---+---+---+'
    end do
    write(unit, '(A)') '   a   b   c   d   e   f   g   h'
    write(unit, '(A)') 'Fen: ' // get_fen(p)
    write(unit, '(A,Z16.16)') 'Key: ', p%key
  end subroutine print_board

end module sybil_board
