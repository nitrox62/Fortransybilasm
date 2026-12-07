! =====================================================================
!  SYBIL Fortran — évaluation multicritère
!  Termes : matériel et tables pièce-case (PeSTO réglé), mobilité,
!  pions passés (rang, chemin libre, distance des rois), pions doublés,
!  isolés, liés ; tours sur colonnes ouvertes et en 7e ; avant-postes ;
!  menaces ; abri et colonnes ouvertes du roi ; attaques coordonnées sur
!  la zone du roi ; paire de fous ; trait ; facteurs de nulle en finale.
!
!  Fichier compilé deux fois :
!   - moteur : terme = poids, évaluation pure ;
!   - outil de réglage (-DTRACE) : on relève en plus le coefficient de
!     chaque paramètre (évaluation linéaire en ses paramètres).
! =====================================================================
#ifdef TRACE
#define ADD(i,s) mg = mg + (s)*Pmg(i); eg = eg + (s)*Peg(i); tr_coef(i) = tr_coef(i) + (s)
#define PURE_
#else
#define ADD(i,s) mg = mg + (s)*Pmg(i); eg = eg + (s)*Peg(i)
#define PURE_ pure
#endif
module sybil_eval
  use sybil_types
  use sybil_bitboards
  use sybil_board
  use sybil_params
  use sybil_evaltab
  use sybil_kpk
  implicit none
  private
  public :: eval_init, evaluate, insufficient, set_eval_feature
  ! termes de la 0.5 (activés seulement après un test concluant)
  logical, save :: e_backward = .false., e_rookpass = .false., e_candidate = .false.
  logical, save :: e_holes = .false., e_drawish = .false., e_kingact = .false., e_kpk = .true.
#ifdef TRACE
  public :: tr_coef, tr_sf, tr_reset
  real(8), save :: tr_coef(NP) = 0
  integer, save :: tr_sf = 64
#endif

  integer(i8), save :: file_bb(0:7), adj_files(0:7), light_sq
  integer(i8), save :: passed_mask(0:1, 0:63), front_file(0:1, 0:63), outpost_span(0:1, 0:63)
  integer, save :: kdist(0:63, 0:63)

contains

  subroutine set_eval_feature(name, val, ok)
    character(len=*), intent(in) :: name
    logical, intent(in) :: val
    logical, intent(out) :: ok
    ok = .true.
    select case (name)
    case ('dev_backward');  e_backward = val
    case ('dev_rookpass');  e_rookpass = val
    case ('dev_candidate'); e_candidate = val
    case ('dev_holes');     e_holes = val
    case ('dev_drawish');   e_drawish = val
    case ('dev_kingact');   e_kingact = val
    case ('dev_kpk');       e_kpk = val
    case default;           ok = .false.
    end select
  end subroutine set_eval_feature

#ifdef TRACE
  subroutine tr_reset()
    tr_coef = 0
    tr_sf = 64
  end subroutine
#endif

  subroutine eval_init()
    integer :: f, sq, s2, r, c
    call kpk_init()
    do f = 0, 7
       file_bb(f) = 0
       do r = 0, 7
          file_bb(f) = ibset(file_bb(f), r*8 + f)
       end do
    end do
    do f = 0, 7
       adj_files(f) = 0
       if (f > 0) adj_files(f) = ior(adj_files(f), file_bb(f - 1))
       if (f < 7) adj_files(f) = ior(adj_files(f), file_bb(f + 1))
    end do
    light_sq = 0
    do sq = 0, 63
       if (mod(sq/8 + mod(sq, 8), 2) == 1) light_sq = ibset(light_sq, sq)
    end do
    do sq = 0, 63
       do s2 = 0, 63
          kdist(sq, s2) = max(abs(sq/8 - s2/8), abs(mod(sq, 8) - mod(s2, 8)))
       end do
    end do
    do c = 0, 1
       do sq = 0, 63
          passed_mask(c, sq) = 0; front_file(c, sq) = 0; outpost_span(c, sq) = 0
          f = mod(sq, 8)
          do s2 = 0, 63
             if (c == WHITE) then
                if (s2/8 <= sq/8) cycle
             else
                if (s2/8 >= sq/8) cycle
             end if
             if (mod(s2, 8) == f) front_file(c, sq) = ibset(front_file(c, sq), s2)
             if (abs(mod(s2, 8) - f) == 1) outpost_span(c, sq) = ibset(outpost_span(c, sq), s2)
             if (abs(mod(s2, 8) - f) <= 1) passed_mask(c, sq) = ibset(passed_mask(c, sq), s2)
          end do
       end do
    end do
  end subroutine eval_init

  ! Positions mortes : aucun mat possible quelle que soit la suite
  ! (roi seul, une pièce mineure en tout, ou seulement des fous tous
  ! sur des cases de même couleur).
  PURE_ logical function insufficient(p)
    type(position_t), intent(in) :: p
    integer(i8) :: heavy, bishops
    heavy = ior(ior(p%pieces(WHITE*6+PAWN), p%pieces(BLACK*6+PAWN)), &
         ior(ior(p%pieces(WHITE*6+ROOK), p%pieces(BLACK*6+ROOK)), &
         ior(p%pieces(WHITE*6+QUEEN), p%pieces(BLACK*6+QUEEN))))
    insufficient = .false.
    if (heavy /= 0) return
    if (popcnt(p%occ(2)) <= 3) then
       insufficient = .true.
       return
    end if
    if (ior(p%pieces(WHITE*6+KNIGHT), p%pieces(BLACK*6+KNIGHT)) /= 0) return
    bishops = ior(p%pieces(WHITE*6+BISHOP), p%pieces(BLACK*6+BISHOP))
    insufficient = (iand(bishops, light_sq) == 0 .or. iand(bishops, not(light_sq)) == 0)
  end function insufficient

  ! Évaluation du point de vue du camp au trait
  PURE_ integer function evaluate(p) result(v)
    type(position_t), intent(in) :: p
    integer :: mg, eg, c, s, them, pt, sq, mob, z, attackers, kcnt(1:4), ph, sf, rr, f, k
    integer :: units_mg, units_eg, w, sqf, npm(0:1), strong, ksq(0:1), cnt
    integer(i8) :: occ, pawnatt(0:1), bb, att, kzone, own_p, enemy_p, mask, enemy_heavy
    integer(i8) :: wp, bp, passers(0:1), rbb, fr, holes, own_def
    integer :: sqp, nsup, nopp, pc_cnt

    v = 0
    if (insufficient(p)) return
    passers = 0
    ! Roi + pion contre roi : résultat exact par la base KPK
    if (e_kpk .and. popcnt(p%occ(2)) == 3) then
       if (popcnt(ior(p%pieces(PAWN), p%pieces(6 + PAWN))) == 1) then
          if (p%pieces(PAWN) /= 0) then
             c = WHITE; sq = trailz(p%pieces(PAWN))
          else
             c = BLACK; sq = trailz(p%pieces(6 + PAWN))
          end if
          if (.not. kpk_probe(c, p%side, trailz(p%pieces(c*6 + KING)), &
               trailz(p%pieces((1 - c)*6 + KING)), sq)) return     ! nulle exacte
       end if
    end if

#ifdef TRACE
    call tr_reset()
    mg = 0; eg = 0
    do sq = 0, 63
       if (p%board(sq) /= EMPTY) then
          c = p%board(sq) / 6
          pt = mod(p%board(sq), 6)
          s = 1 - 2*c
          ADD(P_PST + pt*64 + pst_index(c, sq) - 1, s)
       end if
    end do
#else
    mg = p%mg; eg = p%eg
#endif

    occ = p%occ(2)
    wp = p%pieces(WHITE*6 + PAWN); bp = p%pieces(BLACK*6 + PAWN)
    pawnatt(WHITE) = ior(ishft(iand(wp, not(file_bb(0))), 7), ishft(iand(wp, not(file_bb(7))), 9))
    pawnatt(BLACK) = ior(ishft(iand(bp, not(file_bb(0))), -9), ishft(iand(bp, not(file_bb(7))), -7))
    ksq(WHITE) = trailz(p%pieces(WHITE*6 + KING))
    ksq(BLACK) = trailz(p%pieces(BLACK*6 + KING))

    do c = WHITE, BLACK
       s = 1 - 2*c
       them = 1 - c
       own_p = p%pieces(c*6 + PAWN)
       enemy_p = p%pieces(them*6 + PAWN)
       kzone = ibset(king_att(ksq(them)), ksq(them))
       enemy_heavy = ior(p%pieces(them*6 + ROOK), p%pieces(them*6 + QUEEN))
       attackers = 0
       kcnt = 0

       ! --- pièces : mobilité, attaques sur le roi, tours, avant-postes, menaces
       do pt = KNIGHT, QUEEN
          bb = p%pieces(c*6 + pt)
          do while (bb /= 0)
             sq = trailz(bb); bb = iand(bb, bb - 1)
             select case (pt)
             case (KNIGHT); att = knight_att(sq)
             case (BISHOP); att = bishop_attacks(sq, occ)
             case (ROOK);   att = rook_attacks(sq, occ)
             case default;  att = queen_attacks(sq, occ)
             end select
             mob = popcnt(iand(att, not(ior(p%occ(c), pawnatt(them)))))
             select case (pt)
             case (KNIGHT)
                ADD(P_MOBN + mob, s)
             case (BISHOP)
                ADD(P_MOBB + mob, s)
             case (ROOK)
                ADD(P_MOBR + mob, s)
             case default
                ADD(P_MOBQ + mob, s)
             end select
             z = popcnt(iand(att, kzone))
             if (z > 0) then
                attackers = attackers + 1
                kcnt(pt) = kcnt(pt) + z
             end if
             if (pt == KNIGHT .or. pt == BISHOP) then
                cnt = popcnt(iand(att, enemy_heavy))
                if (cnt > 0) then
                   ADD(P_THREAT_MINOR, s*cnt)
                end if
                rr = sq / 8
                if (c == BLACK) rr = 7 - rr
                if (rr >= 3 .and. rr <= 5) then
                   if (iand(pawn_att(sq, them), own_p) /= 0 .and. iand(outpost_span(c, sq), enemy_p) == 0) then
                      if (pt == KNIGHT) then
                         ADD(P_OUTPOST_N, s)
                      else
                         ADD(P_OUTPOST_B, s)
                      end if
                   end if
                end if
             else if (pt == ROOK) then
                f = mod(sq, 8)
                if (iand(file_bb(f), own_p) == 0) then
                   if (iand(file_bb(f), enemy_p) == 0) then
                      ADD(P_ROOK_OPEN, s)
                   else
                      ADD(P_ROOK_SEMI, s)
                   end if
                end if
                rr = sq / 8
                if (c == BLACK) rr = 7 - rr
                if (rr == 6) then
                   ADD(P_ROOK7, s)
                end if
             end if
          end do
       end do

       ! attaque coordonnée sur la zone du roi adverse (au moins deux pièces)
       if (attackers >= 2) then
          units_mg = 0; units_eg = 0
          do k = 1, 4
             units_mg = units_mg + Pmg(P_KATT + k - 1) * kcnt(k)
             units_eg = units_eg + Peg(P_KATT + k - 1) * kcnt(k)
#ifdef TRACE
             tr_coef(P_KATT + k - 1) = tr_coef(P_KATT + k - 1) + s * kcnt(k) * attackers / 4.0d0
#endif
          end do
          mg = mg + s * units_mg * attackers / 4
          eg = eg + s * units_eg * attackers / 4
       end if

       ! menaces des pions sur les pièces
       cnt = popcnt(iand(pawnatt(c), iand(p%occ(them), not(ior(enemy_p, p%pieces(them*6 + KING))))))
       if (cnt > 0) then
          ADD(P_THREAT_PAWN, s*cnt)
       end if

       if (popcnt(p%pieces(c*6 + BISHOP)) >= 2) then
          ADD(P_BPAIR, s)
       end if

       ! --- structure de pions
       bb = own_p
       do while (bb /= 0)
          sq = trailz(bb); bb = iand(bb, bb - 1)
          f = mod(sq, 8)
          rr = sq / 8
          if (c == BLACK) rr = 7 - rr
          if (popcnt(iand(file_bb(f), own_p)) > 1) then
             ADD(P_DOUBLED, s)
          end if
          if (iand(adj_files(f), own_p) == 0) then
             ADD(P_ISOLATED, s)
          else
             mask = iand(adj_files(f), ishft(255_i8, (sq/8)*8))       ! même rangée
             if (iand(mask, own_p) /= 0 .or. iand(pawn_att(sq, them), own_p) /= 0) then
                ADD(P_CONNECTED + rr, s)
             end if
          end if
          ! pion arriéré : ne peut plus être soutenu et sa case d'avance est contrôlée
          if (e_backward .and. iand(adj_files(f), own_p) /= 0) then
             if (iand(iand(adj_files(f), not(passed_mask(c, sq))), own_p) == 0 .or. &
                  iand(iand(adj_files(f), own_p), ishft(255_i8, (sq/8)*8)) == 0) then
                if (iand(iand(adj_files(f), not(passed_mask(c, sq))), own_p) == 0) then
                   if (iand(pawn_att(sq + 8*s, c), enemy_p) /= 0) then
                      mg = mg - s*8; eg = eg - s*10
                   end if
                end if
             end if
          end if
          ! candidat passé : colonne libre devant, soutiens >= adversaires
          if (e_candidate .and. iand(passed_mask(c, sq), enemy_p) /= 0 .and. &
               iand(front_file(c, sq), enemy_p) == 0) then
             nopp = popcnt(iand(outpost_span(c, sq), enemy_p))
             nsup = popcnt(iand(iand(adj_files(f), not(front_file(c, sq))), own_p)) - &
                    popcnt(iand(outpost_span(c, sq), own_p))
             if (nsup >= nopp) then
                mg = mg + s*(3*rr); eg = eg + s*(6*rr)
             end if
          end if
          if (iand(passed_mask(c, sq), enemy_p) == 0) then
             passers(c) = ibset(passers(c), sq)
             ADD(P_PASS + rr, s)
             if (iand(front_file(c, sq), occ) == 0) then
                ADD(P_PASSFREE + rr, s)
             end if
             w = max(rr - 2, 0)
             if (w > 0) then
                sqf = sq + 8*s
                ADD(P_PASS_KOWN, s * kdist(ksq(c), sqf) * w)
                ADD(P_PASS_KENEMY, s * kdist(ksq(them), sqf) * w)
             end if
          end if
       end do

       ! --- abri du roi
       k = ksq(c)
       f = mod(k, 8)
       rr = k / 8
       if (c == BLACK) rr = 7 - rr
       if (rr <= 1) then
          ! pions de bouclier sur les deux rangées devant le roi
          cnt = popcnt(iand(iand(passed_mask(c, k), own_p), &
               ior(ishft(255_i8, (k/8 + s)*8), ishft(255_i8, max(0, min(7, k/8 + 2*s))*8))))
          if (cnt > 0) then
             ADD(P_SHIELD, s*cnt)
          end if
          do k = max(0, f - 1), min(7, f + 1)
             if (iand(file_bb(k), own_p) == 0) then
                ADD(P_KING_SEMIOPEN, s)
             end if
          end do
       end if
    end do

    ! tour derrière un pion passé (le sien ou celui de l'adversaire)
    if (e_rookpass) then
       do c = WHITE, BLACK
          s = 1 - 2*c
          rbb = p%pieces(c*6 + ROOK)
          do while (rbb /= 0)
             sq = trailz(rbb); rbb = iand(rbb, rbb - 1)
             fr = iand(file_bb(mod(sq, 8)), ior(passers(WHITE), passers(BLACK)))
             do while (fr /= 0)
                sqp = trailz(fr); fr = iand(fr, fr - 1)
                ! derrière = du côté opposé à la promotion de ce pion
                if (btest(passers(WHITE), sqp)) then
                   if (sq < sqp .and. iand(rook_attacks(sq, occ), ishft(1_i8, sqp)) /= 0) then
                      mg = mg + s*5; eg = eg + s*20
                   end if
                else
                   if (sq > sqp .and. iand(rook_attacks(sq, occ), ishft(1_i8, sqp)) /= 0) then
                      mg = mg + s*5; eg = eg + s*20
                   end if
                end if
             end do
          end do
       end do
    end if

    ! cases faibles du centre élargi dans son propre camp (jamais défendables
    ! par un pion), comptées si l'adversaire a encore des pièces mineures
    if (e_holes) then
       do c = WHITE, BLACK
          s = 1 - 2*c
          them = 1 - c
          if (ior(p%pieces(them*6 + KNIGHT), p%pieces(them*6 + BISHOP)) == 0) cycle
          holes = 0
          do f = 2, 5
             do rr = 2, 3
                if (c == WHITE) then
                   sq = rr*8 + f
                else
                   sq = (7 - rr)*8 + f
                end if
                ! défendable si un pion ami des colonnes voisines est encore derrière ou au même rang
                own_def = iand(iand(adj_files(f), p%pieces(c*6 + PAWN)), not(passed_mask(c, sq)))
                own_def = iand(own_def, not(ishft(255_i8, (sq/8)*8)))
                if (own_def == 0) holes = ibset(holes, sq)
             end do
          end do
          pc_cnt = popcnt(holes)
          mg = mg - s*4*pc_cnt
       end do
    end if

    ! activité du roi en finale : proximité des pions (les siens et ceux d'en face)
    if (e_kingact) then
       do c = WHITE, BLACK
          s = 1 - 2*c
          bb = ior(wp, bp)
          k = 0; cnt = 0
          do while (bb /= 0)
             sq = trailz(bb); bb = iand(bb, bb - 1)
             k = k + kdist(ksq(c), sq); cnt = cnt + 1
          end do
          if (cnt > 0) eg = eg - s * (2 * k / cnt)
       end do
    end if

    ! trait
    if (p%side == WHITE) then
       ADD(P_TEMPO, 1)
    else
       ADD(P_TEMPO, -1)
    end if

    ! facteur d'échelle de la finale
    sf = 64
    do c = WHITE, BLACK
       npm(c) = 3*popcnt(p%pieces(c*6+KNIGHT)) + 3*popcnt(p%pieces(c*6+BISHOP)) + &
                5*popcnt(p%pieces(c*6+ROOK)) + 9*popcnt(p%pieces(c*6+QUEEN))
    end do
    if (npm(WHITE) == 3 .and. npm(BLACK) == 3 .and. popcnt(p%pieces(BISHOP)) == 1 .and. &
         popcnt(p%pieces(6 + BISHOP)) == 1) then
       if ((iand(p%pieces(BISHOP), light_sq) == 0) .neqv. (iand(p%pieces(6 + BISHOP), light_sq) == 0)) sf = 32
    end if
    if (eg > 0) then
       strong = WHITE
    else
       strong = BLACK
    end if
    if (p%pieces(strong*6 + PAWN) == 0 .and. npm(strong) - npm(1 - strong) <= 3) sf = 8
    if (e_drawish .and. sf == 64) sf = drawish_scale(p, strong, npm)
#ifdef TRACE
    tr_sf = sf
#endif

    ph = min(p%phase, 24)
    v = (mg * ph * 64 + eg * sf * (24 - ph)) / (24 * 64)
    if (p%side == BLACK) v = -v
  end function evaluate

  ! Finales souvent nulles malgré l'avantage
  PURE_ integer function drawish_scale(p, strong, npm) result(sf)
    type(position_t), intent(in) :: p
    integer, intent(in) :: strong, npm(0:1)
    integer :: weak, ps, pw, prom, wk
    integer(i8) :: spawns, allp
    sf = 64
    weak = 1 - strong
    spawns = p%pieces(strong*6 + PAWN)
    ps = popcnt(spawns); pw = popcnt(p%pieces(weak*6 + PAWN))
    ! fou + pion(s) de tour de la mauvaise couleur, roi adverse dans le coin
    if (npm(strong) == 3 .and. popcnt(p%pieces(strong*6 + BISHOP)) == 1 .and. npm(weak) == 0 .and. ps > 0) then
       if (iand(spawns, not(file_bb(0))) == 0 .or. iand(spawns, not(file_bb(7))) == 0) then
          if (iand(spawns, file_bb(0)) /= 0) then
             prom = merge(56, 0, strong == WHITE)
          else
             prom = merge(63, 7, strong == WHITE)
          end if
          wk = trailz(p%pieces(weak*6 + KING))
          if ((iand(p%pieces(strong*6 + BISHOP), light_sq) /= 0) .neqv. btest(light_sq, prom)) then
             if (kdist(wk, prom) <= 1) then
                sf = 0
                return
             end if
          end if
       end if
    end if
    ! fous de couleurs opposées avec d'autres pièces
    if (popcnt(p%pieces(BISHOP)) == 1 .and. popcnt(p%pieces(6 + BISHOP)) == 1) then
       if ((iand(p%pieces(BISHOP), light_sq) == 0) .neqv. (iand(p%pieces(6 + BISHOP), light_sq) == 0)) sf = 48
    end if
    ! matériel égal, un pion de plus, tous les pions sur une seule aile
    if (npm(strong) == npm(weak) .and. ps - pw == 1) then
       allp = ior(spawns, p%pieces(weak*6 + PAWN))
       if (iand(allp, ior(ior(file_bb(0), file_bb(1)), ior(file_bb(2), file_bb(3)))) == 0 .or. &
            iand(allp, ior(ior(file_bb(4), file_bb(5)), ior(file_bb(6), file_bb(7)))) == 0) sf = min(sf, 40)
    end if
  end function drawish_scale

end module sybil_eval
