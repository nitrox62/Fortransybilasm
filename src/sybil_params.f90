! =====================================================================
!  SYBIL Fortran — vecteur des paramètres d'évaluation
!  Chaque terme a une valeur milieu de jeu (Pmg) et finale (Peg).
!  Les valeurs viennent de sybil_weights.inc (initiales, puis réglées
!  par la méthode de Texel avec l'outil sybil_tune).
! =====================================================================
module sybil_params
  implicit none
  public

  integer, parameter :: NP = 493
  ! Tables pièce-case (matériel inclus) : PST(type, i), i = 1..64 rangée 8 en premier
  integer, parameter :: P_PST = 1
  integer, parameter :: P_MOBN = 385, P_MOBB = 394, P_MOBR = 408, P_MOBQ = 423
  integer, parameter :: P_PASS = 451, P_PASSFREE = 459
  integer, parameter :: P_PASS_KOWN = 467, P_PASS_KENEMY = 468
  integer, parameter :: P_DOUBLED = 469, P_ISOLATED = 470, P_CONNECTED = 471
  integer, parameter :: P_ROOK_OPEN = 479, P_ROOK_SEMI = 480, P_ROOK7 = 481
  integer, parameter :: P_OUTPOST_N = 482, P_OUTPOST_B = 483
  integer, parameter :: P_THREAT_PAWN = 484, P_THREAT_MINOR = 485
  integer, parameter :: P_SHIELD = 486, P_KING_SEMIOPEN = 487
  integer, parameter :: P_KATT = 488          ! 4 valeurs : cavalier, fou, tour, dame
  integer, parameter :: P_BPAIR = 492, P_TEMPO = 493

  integer, save :: Pmg(NP) = 0, Peg(NP) = 0

contains

  subroutine params_init()
    include 'sybil_weights.inc'
  end subroutine params_init

end module sybil_params
