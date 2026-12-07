# SYBIL Fortran 0.5.1 — accélération par l'assembleur : rapport

Point de départ : SYBIL Fortran 0.5.0 (gfortran 13, `-O3 -flto`). Machine de test : Xeon
(BMI2, AVX2), 2 cœurs, Linux. Toutes les versions trouvent exactement les mêmes résultats de
perft ; la vitesse est mesurée à profondeur fixe (médiane de 5 à 9 mesures alternées).

## 1. Ce qui a été essayé

| Essai | Description | Vitesse du moteur |
|---|---|---|
| PGO | compilation guidée par profil (gfortran), avec et sans LTO | +0 à +3 % (dans le bruit) |
| `-march=native` | instructions du processeur exact | +0,1 % |
| **PEXT** | attaques des tours et fous par l'instruction PEXT, en assembleur (`sybil_pext.S`) | **+3,6 à +4,1 %** |
| **PEXT + génération des coups en assembleur** | `sybil_gen.asm` (NASM) remplace `gen_moves` du Fortran | **+4,7 %** |

## 2. Transcription du noyau en assembleur

`sybil_core.asm` : génération des coups, jouer un coup, détection d'attaque et perft, écrits à
la main (environ 550 lignes NASM). Pour une comparaison loyale, le même algorithme (copie de la
position à chaque coup, sans hachage ni évaluation) a été écrit aussi en Fortran
(`sybil_lite.f90`).

Perft sur les 6 positions de référence (729 millions de nœuds, identiques pour les trois) :

| Version | Temps | Vitesse |
|---|---|---|
| Fortran du moteur (jouer/annuler avec hachage et évaluation incrémentale) | 18,65 s | 39,1 M nœuds/s |
| Fortran « lite » (même algorithme que l'assembleur) | 9,51 s | 76,6 M nœuds/s |
| **Assembleur écrit à la main** | **7,71 s** | **94,6 M nœuds/s (+23 % sur le Fortran équivalent)** |

## 3. Pourquoi +23 % sur le noyau ne donne que +4,7 % sur le moteur

Dans la recherche, la génération des coups et les attaques ne pèsent qu'une partie du temps.
Le reste se répartit entre l'évaluation, la table de transposition (dominée par l'attente
mémoire, que l'assembleur ne réduit pas), le tri des coups et la logique de recherche. Une
transcription intégrale à la manière d'asmFish pourrait viser +15 à +25 % de vitesse, soit de
l'ordre de 10 à 20 Elo, au prix de plusieurs milliers de lignes d'assembleur à maintenir.

## 4. Vérifications

- Suite perft de référence : conforme. Perft différentiel contre python-chess : 382 positions, 0 écart.
- Génération des coups assembleur contre Fortran : 1 000 558 listes comparées (coups complets et
  tactiques), 0 différence.
- Tests de règles : 13/13.
- Au démarrage, le moteur vérifie que le processeur a BMI1/BMI2 et que l'organisation mémoire de
  la position correspond à celle attendue par l'assembleur ; sinon la génération Fortran est utilisée.

## 5. Match : version assembleur contre version Fortran

600 parties (2 × 300), 2 s + 0,02 s, paires d'ouvertures à couleurs inversées :

| Match | Résultat | Elo | IC 95 % |
|---|---|---|---|
| 1re série | +92 =138 −70 | +25,5 | −1,6 ; +53,0 |
| 2e série | +83 =141 −76 | +8,1 | −17,9 ; +34,2 |
| **Total** | **+175 =279 −146** | **+16,8** | **−3,5 ; +37,2** |

Lecture : un gain probable mais non prouvé. Les 4,7 % de vitesse en plus valent en théorie
3 à 5 Elo ; l'écart mesuré est compatible avec cette valeur.

## 6. Exécutables

- `bin/sybil-asm.exe` (Windows) et `bin/sybil-asm` (Linux) : nécessitent un processeur avec
  AVX2/BMI2 (Intel Haswell 2013 ou plus récent, AMD Zen 3 2020 ou plus récent). Sur AMD Zen 1
  et Zen 2, PEXT est très lent : utiliser la version Fortran.
- La version Fortran (`sybil.exe` de la 0.5.0) reste la version de référence, compatible avec
  tous les processeurs 64 bits.
- `bin/perft_compare` : banc d'essai des trois noyaux.

## 7. Recompiler

`sh build_asm.sh` (Linux, avec nasm, gcc, gfortran et mingw-w64 pour la version Windows).
