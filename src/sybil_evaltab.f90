! =====================================================================
!  SYBIL Fortran — tables pièce-case (matériel inclus) pour la mise à
!  jour incrémentale, construites à partir des paramètres.
!  pst_mg / pst_eg : positif pour les Blancs, négatif pour les Noirs.
! =====================================================================
module sybil_evaltab
  use sybil_types
  use sybil_params
  implicit none
  private
  public :: evaltab_init, pst_mg, pst_eg, PHASE_INC, pst_index

  integer, save :: pst_mg(0:11, 0:63), pst_eg(0:11, 0:63)
  integer, parameter :: PHASE_INC(0:5) = [0, 1, 1, 2, 4, 0]

contains

  ! Indice (1..64, rangée 8 en premier) de la case sq vue par la couleur c
  elemental integer function pst_index(c, sq)
    integer, intent(in) :: c, sq
    if (c == WHITE) then
       pst_index = (7 - sq/8)*8 + mod(sq, 8) + 1
    else
       pst_index = sq + 1
    end if
  end function pst_index

  subroutine evaltab_init()
    integer :: pt, sq
    call params_init()
    do pt = 0, 5
       do sq = 0, 63
          pst_mg(pt, sq) = Pmg(P_PST + pt*64 + pst_index(WHITE, sq) - 1)
          pst_eg(pt, sq) = Peg(P_PST + pt*64 + pst_index(WHITE, sq) - 1)
          pst_mg(pt + 6, sq) = -Pmg(P_PST + pt*64 + pst_index(BLACK, sq) - 1)
          pst_eg(pt + 6, sq) = -Peg(P_PST + pt*64 + pst_index(BLACK, sq) - 1)
       end do
    end do
  end subroutine evaltab_init

end module sybil_evaltab
