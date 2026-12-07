! =====================================================================
!  SYBIL Fortran — génération de positions d'entraînement par auto-jeu
!  SYBIL joue contre lui-même (nombre de nœuds fixe par coup) à partir
!  d'ouvertures aléatoires ; on garde les positions calmes, étiquetées
!  par le résultat final de la partie (méthode de Texel).
!  Sortie : une ligne « FEN|résultat » (1.0, 0.5 ou 0.0 pour les Blancs).
! =====================================================================
module sybil_datagen
  use sybil_types
  use sybil_board
  use sybil_movegen
  use sybil_eval
  use sybil_tt
  use sybil_search
  use iso_fortran_env, only: output_unit
  implicit none
  private
  public :: datagen

  integer(i8), save :: rs = 1

contains

  integer function rnd(n)
    integer, intent(in) :: n
    rs = ieor(rs, ishft(rs, 13)); rs = ieor(rs, ishft(rs, -7)); rs = ieor(rs, ishft(rs, 17))
    rnd = int(modulo(rs, int(n, i8)))
  end function

  subroutine legal_moves(p, list, n)
    type(position_t), intent(inout) :: p
    integer, intent(out) :: list(MAXMOVES), n
    integer :: all(MAXMOVES), na, i
    call gen_moves(p, all, na, .false.)
    n = 0
    do i = 1, na
       if (make_move(p, all(i))) then
          call unmake_move(p)
          n = n + 1
          list(n) = all(i)
       end if
    end do
  end subroutine legal_moves

  subroutine datagen(ngames, nodes, seed, fname)
    integer, intent(in) :: ngames, seed
    integer(i8), intent(in) :: nodes
    character(len=*), intent(in) :: fname
    type(position_t), allocatable :: p
    character(len=100) :: fens(600)
    integer :: g, i, n, list(MAXMOVES), best, score, sw, ply, nf, win_run, draw_run, u, total
    logical :: ok, legal, done
    real :: res
    character(len=3) :: rstr

    allocate(p)
    rs = 88172645463325252_i8 + int(seed, i8) * 7919_i8
    open(newunit=u, file=fname, status='replace', action='write')
    total = 0
    do g = 1, ngames
       ! ouverture aléatoire de 8 demi-coups
       do
          call set_fen(p, START_FEN, ok)
          ok = .true.
          do i = 1, 8
             call legal_moves(p, list, n)
             if (n == 0) then
                ok = .false.
                exit
             end if
             legal = make_move(p, list(rnd(n) + 1))
          end do
          if (ok) then
             call legal_moves(p, list, n)
             if (n > 0) exit
          end if
       end do
       call set_fen(p, get_fen(p), ok)
       call search_clear()

       nf = 0; win_run = 0; draw_run = 0; ply = 0
       done = .false.; res = 0.5
       do while (.not. done)
          call legal_moves(p, list, n)
          if (n == 0) then
             if (in_check(p)) then
                if (p%side == WHITE) then
                   res = 0.0
                else
                   res = 1.0
                end if
             else
                res = 0.5
             end if
             exit
          end if
          if (p%halfmove >= 100 .or. is_repetition(p) .or. insufficient(p) .or. ply >= 400) then
             res = 0.5
             exit
          end if

          call search_fixed(p, nodes, best, score)
          sw = score
          if (p%side == BLACK) sw = -score

          ! arbitrage
          if (abs(score) >= 1500) then
             win_run = win_run + 1
          else
             win_run = 0
          end if
          if (win_run >= 4) then
             if (sw > 0) then
                res = 1.0
             else
                res = 0.0
             end if
             exit
          end if
          if (ply >= 120 .and. abs(score) <= 10) then
             draw_run = draw_run + 1
          else
             draw_run = 0
          end if
          if (draw_run >= 12) then
             res = 0.5
             exit
          end if

          ! position calme : pas d'échec, coup choisi tranquille, éval = quiescence
          if (ply >= 8 .and. nf < 600 .and. .not. in_check(p) .and. abs(score) < 1500) then
             if (iand(ishft(best, -12), 4) == 0 .and. ishft(best, -12) < F_PROMO) then
                if (qscore(p) == evaluate(p)) then
                   nf = nf + 1
                   fens(nf) = get_fen(p)
                end if
             end if
          end if

          if (p%hist_len >= MAXHIST - 8) call set_fen(p, get_fen(p), ok)
          legal = make_move(p, best)
          ply = ply + 1
       end do

       if (res > 0.75) then
          rstr = '1.0'
       else if (res < 0.25) then
          rstr = '0.0'
       else
          rstr = '0.5'
       end if
       do i = 1, nf
          write(u, '(A)') trim(fens(i)) // '|' // rstr
       end do
       total = total + nf
       if (mod(g, 50) == 0) then
          write(output_unit, '("parties ",I0,"  positions ",I0)') g, total
          flush(output_unit)
          flush(u)
       end if
    end do
    close(u)
  end subroutine datagen

end module sybil_datagen
