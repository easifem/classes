! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Shion Shimizu
! date: 2026-11-27
! summary: Stress update of AdditiveMohrCoulombModel_
!
! The return works with the principal stresses from `VoigtSymEigen`. The
! private helpers do the edge and apex returns and the spectral tangent.

SUBMODULE(AdditiveMohrCoulombModel_Class) UpdateMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE VoigtUtility, ONLY: VoigtOuter
USE VoigtUtility, ONLY: VoigtSymEigen
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Update
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Update
REAL(DFP) :: sigTr(6), sTr(3), vecs(3, 3), s(3), sphi, cphi, spsi, cn, &
             K, G, dd, h, scale, tol, phiA, dga, CeNa(3), gradA(3), &
             ghat(3, 3), dEps, de(6), Ce(6, 6), phi, psi, hh, invCe(6, 6)
LOGICAL(LGT) :: isValid
INTEGER(I4B) :: ne

! the elastic model: the return needs isotropic constant moduli
ne = obj%GetElasticPropsSize()
CALL obj%GetReferenceElasticParam(props=props, bulkModulus=K, &
                                  shearModulus=G)
CALL obj%GetElasticTangent(props=props, Ce=Ce)
phi = props(ne + MC_PHI) * deg2rad
psi = props(ne + MC_PSI) * deg2rad
hh = props(ne + MC_H)

internal(1:MC_TOTAL_INTERNAL) = internal0(1:MC_TOTAL_INTERNAL)
plasticStrain(1:6) = plasticStrain0(1:6)
de = strain - strain0
sigTr = stress0 + MATMUL(Ce, de)

sphi = SIN(phi)
cphi = COS(phi)
spsi = SIN(psi)
cn = props(ne + MC_C) + hh * internal0(1)

CALL VoigtSymEigen(sigTr, sTr, vecs)
scale = MAX(MAXVAL(ABS(sTr)), math%two * cn * cphi, TINY(math%one))
tol = TypeInfinitesimalStrainModelOpt%yieldTolerance * scale

gradA = [math%one + sphi, math%zero, -(math%one - sphi)]
phiA = DOT_PRODUCT(gradA, sTr) - math%two * cn * cphi

IF (phiA .LE. tol) THEN
  stress = sigTr
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%elastic
  RETURN
END IF

dd = (math%two * K - 4.0_DFP * G / math%three) * spsi
h = 4.0_DFP * hh * cphi**2
! Ce N of the main plane (principal space)
CeNa = [math%two * G * (math%one + spsi) + dd, dd, &
        -math%two * G * (math%one - spsi) + dd]

! main plane
dga = phiA / (DOT_PRODUCT(gradA, CeNa) + h)
s = sTr - dga * CeNa
isValid = s(1) .GE. s(2) - tol .AND. s(2) .GE. s(3) - tol
info = TypeInfinitesimalStrainModelOpt%plastic

IF (isValid) THEN
  ghat = Identity3() - Outer3(CeNa, gradA) / (DOT_PRODUCT(gradA, CeNa) + h)
  dEps = math%two * cphi * dga
ELSE
  CALL CornerReturn(sTr=sTr, gradA=gradA, CeNa=CeNa, phiA=phiA, h=h, &
                    G=G, K=K, dd=dd, sphi=sphi, cphi=cphi, spsi=spsi, &
                    cn=cn, hh=hh, tol=tol, s=s, ghat=ghat, dEps=dEps, &
                    info=info)
END IF

IF (info .EQ. TypeInfinitesimalStrainModelOpt%failure) THEN
  stress = stress0
  RETURN
END IF

stress = SpectralSum(s, vecs)

internal(1) = internal0(1) + dEps
CALL obj%GetElasticCompliance(props=props, invCe=invCe)
plasticStrain(1:6) = plasticStrain0(1:6) + de - &
                     MATMUL(invCe, stress - stress0)

IF (PRESENT(D)) D = MATMUL(SpectralTangent(sTr, s, vecs, ghat, scale), Ce)
END PROCEDURE obj_Update

!----------------------------------------------------------------------------
!                                                                CornerReturn
!----------------------------------------------------------------------------

!> Return to the right edge (`s_1 = s_2`) or the left edge (`s_2 = s_3`)
! with two planes, else to the apex; `s` is the main plane return on
! entry. `info` becomes apex or failure for the apex. The arguments are
! the quantities of the return in principal stresses.
! allow(too-many-arguments)
PURE SUBROUTINE CornerReturn(sTr, gradA, CeNa, phiA, h, G, K, dd, sphi, &
                             cphi, spsi, cn, hh, tol, s, ghat, dEps, info)
  REAL(DFP), INTENT(IN) :: sTr(3)
  REAL(DFP), INTENT(IN) :: gradA(3)
  REAL(DFP), INTENT(IN) :: CeNa(3)
  REAL(DFP), INTENT(IN) :: phiA
  REAL(DFP), INTENT(IN) :: h
  REAL(DFP), INTENT(IN) :: G
  REAL(DFP), INTENT(IN) :: K
  REAL(DFP), INTENT(IN) :: dd
  REAL(DFP), INTENT(IN) :: sphi
  REAL(DFP), INTENT(IN) :: cphi
  REAL(DFP), INTENT(IN) :: spsi
  REAL(DFP), INTENT(IN) :: cn
  REAL(DFP), INTENT(IN) :: hh
  REAL(DFP), INTENT(IN) :: tol
  REAL(DFP), INTENT(INOUT) :: s(3)
  REAL(DFP), INTENT(OUT) :: ghat(3, 3)
  REAL(DFP), INTENT(OUT) :: dEps
  INTEGER(I4B), INTENT(INOUT) :: info

  REAL(DFP) :: gradB(3), CeNb(3), phiB, A(2, 2), Ainv(2, 2), det, dga, dgb
  LOGICAL(LGT) :: isValid

  IF (s(2) .GT. s(1)) THEN
    ! right edge (sigma_1 = sigma_2): second plane (sigma_2 - sigma_3)
    gradB = [math%zero, math%one + sphi, -(math%one - sphi)]
    CeNb = [dd, math%two * G * (math%one + spsi) + dd, &
            -math%two * G * (math%one - spsi) + dd]
  ELSE
    ! left edge (sigma_2 = sigma_3): second plane (sigma_1 - sigma_2)
    gradB = [math%one + sphi, -(math%one - sphi), math%zero]
    CeNb = [math%two * G * (math%one + spsi) + dd, &
            -math%two * G * (math%one - spsi) + dd, dd]
  END IF

  phiB = DOT_PRODUCT(gradB, sTr) - math%two * cn * cphi
  A(1, 1) = DOT_PRODUCT(gradA, CeNa) + h
  A(1, 2) = DOT_PRODUCT(gradA, CeNb) + h
  A(2, 1) = DOT_PRODUCT(gradB, CeNa) + h
  A(2, 2) = DOT_PRODUCT(gradB, CeNb) + h
  det = A(1, 1) * A(2, 2) - A(1, 2) * A(2, 1)
  Ainv(1, 1) = A(2, 2) / det
  Ainv(2, 2) = A(1, 1) / det
  Ainv(1, 2) = -A(1, 2) / det
  Ainv(2, 1) = -A(2, 1) / det
  dga = Ainv(1, 1) * phiA + Ainv(1, 2) * phiB
  dgb = Ainv(2, 1) * phiA + Ainv(2, 2) * phiB
  s = sTr - dga * CeNa - dgb * CeNb
  isValid = dga .GE. math%zero .AND. dgb .GE. math%zero
  isValid = isValid .AND. s(1) .GE. s(2) - tol .AND. s(2) .GE. s(3) - tol

  IF (isValid) THEN
    ghat = Identity3() - &
           MATMUL(Cols(CeNa, CeNb), MATMUL(Ainv, Rows(gradA, gradB)))
    dEps = math%two * cphi * (dga + dgb)
  ELSE
    CALL ApexReturn(sTr=sTr, K=K, sphi=sphi, cphi=cphi, spsi=spsi, cn=cn, &
                    hh=hh, s=s, ghat=ghat, dEps=dEps, info=info)
  END IF
END SUBROUTINE CornerReturn

!----------------------------------------------------------------------------
!                                                                  ApexReturn
!----------------------------------------------------------------------------

!> Return to the apex; `info` is apex, or failure (and the other outputs
! are zero) if the friction or the dilatancy angle is zero
! allow(too-many-arguments)
PURE SUBROUTINE ApexReturn(sTr, K, sphi, cphi, spsi, cn, hh, s, ghat, &
                           dEps, info)
  REAL(DFP), INTENT(IN) :: sTr(3)
  REAL(DFP), INTENT(IN) :: K
  REAL(DFP), INTENT(IN) :: sphi
  REAL(DFP), INTENT(IN) :: cphi
  REAL(DFP), INTENT(IN) :: spsi
  REAL(DFP), INTENT(IN) :: cn
  REAL(DFP), INTENT(IN) :: hh
  REAL(DFP), INTENT(INOUT) :: s(3)
  REAL(DFP), INTENT(OUT) :: ghat(3, 3)
  REAL(DFP), INTENT(OUT) :: dEps
  INTEGER(I4B), INTENT(OUT) :: info

  REAL(DFP) :: cot, Hc, ptr, dev, p

  IF (sphi .LE. math%zero .OR. spsi .LE. math%zero) THEN
    ghat = math%zero
    dEps = math%zero
    info = TypeInfinitesimalStrainModelOpt%failure
    RETURN
  END IF

  cot = cphi / sphi
  Hc = hh * cphi * cot / spsi
  ptr = SUM(sTr) / math%three
  dev = (ptr - cn * cot) / (K + Hc)
  p = ptr - K * dev
  s = p
  ghat = (math%one - K / (K + Hc)) / math%three
  dEps = cphi / spsi * dev
  info = TypeInfinitesimalStrainModelOpt%apex
END SUBROUTINE ApexReturn

!----------------------------------------------------------------------------
!                                                                   Identity3
!----------------------------------------------------------------------------

!> 3 x 3 identity

PURE FUNCTION Identity3() RESULT(ans)
  REAL(DFP) :: ans(3, 3)

  ans = math%zero
  ans(1, 1) = math%one
  ans(2, 2) = math%one
  ans(3, 3) = math%one
END FUNCTION Identity3

!----------------------------------------------------------------------------
!                                                                      Outer3
!----------------------------------------------------------------------------

!> 3 x 3 outer product `a x b`

PURE FUNCTION Outer3(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3)
  REAL(DFP), INTENT(IN) :: b(3)
  REAL(DFP) :: ans(3, 3)

  INTEGER(I4B) :: jj

  DO jj = 1, 3
    ans(:, jj) = a * b(jj)
  END DO
END FUNCTION Outer3

!----------------------------------------------------------------------------
!                                                                        Cols
!----------------------------------------------------------------------------

!> 3 x 2 matrix with columns `a` and `b`

PURE FUNCTION Cols(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3)
  REAL(DFP), INTENT(IN) :: b(3)
  REAL(DFP) :: ans(3, 2)

  ans(:, 1) = a
  ans(:, 2) = b
END FUNCTION Cols

!----------------------------------------------------------------------------
!                                                                        Rows
!----------------------------------------------------------------------------

!> 2 x 3 matrix with rows `a` and `b`

PURE FUNCTION Rows(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3)
  REAL(DFP), INTENT(IN) :: b(3)
  REAL(DFP) :: ans(2, 3)

  ans(1, :) = a
  ans(2, :) = b
END FUNCTION Rows

!----------------------------------------------------------------------------
!                                                                     EigProj
!----------------------------------------------------------------------------

!> Voigt form (tensor components) of `n x n`

PURE FUNCTION EigProj(n) RESULT(ans)
  REAL(DFP), INTENT(IN) :: n(3)
  REAL(DFP) :: ans(6)

  ans = [n(1)**2, n(2)**2, n(3)**2, n(1) * n(2), n(2) * n(3), n(1) * n(3)]
END FUNCTION EigProj

!----------------------------------------------------------------------------
!                                                                 SpectralSum
!----------------------------------------------------------------------------

!> Voigt form of `sum_i s_i n_i x n_i`

PURE FUNCTION SpectralSum(s, vecs) RESULT(ans)
  REAL(DFP), INTENT(IN) :: s(3)
  REAL(DFP), INTENT(IN) :: vecs(3, 3)
  REAL(DFP) :: ans(6)

  INTEGER(I4B) :: ii

  ans = math%zero
  DO ii = 1, 3
    ans = ans + s(ii) * EigProj(vecs(:, ii))
  END DO
END FUNCTION SpectralSum

!----------------------------------------------------------------------------
!                                                                     SymProd
!----------------------------------------------------------------------------

!> Voigt form (tensor components) of `sym(a x b)`

PURE FUNCTION SymProd(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3)
  REAL(DFP), INTENT(IN) :: b(3)
  REAL(DFP) :: ans(6)

  ans(1) = a(1) * b(1)
  ans(2) = a(2) * b(2)
  ans(3) = a(3) * b(3)
  ans(4) = math%half * (a(1) * b(2) + b(1) * a(2))
  ans(5) = math%half * (a(2) * b(3) + b(2) * a(3))
  ans(6) = math%half * (a(1) * b(3) + b(1) * a(3))
END FUNCTION SymProd

!----------------------------------------------------------------------------
!                                                                      Mandel
!----------------------------------------------------------------------------

!> `A : x` for a stress-like `x` is (A with doubled shear) `. x`

PURE FUNCTION Mandel(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(6)
  REAL(DFP) :: ans(6)

  ans(1:3) = a(1:3)
  ans(4:6) = math%two * a(4:6)
END FUNCTION Mandel

!----------------------------------------------------------------------------
!                                                             SpectralTangent
!----------------------------------------------------------------------------

!> `d sigma / d sigma_tr` of an isotropic function with principal values
! `s = g(sTr)` and `dg / dsTr = ghat` (Voigt, maps stress to stress)

PURE FUNCTION SpectralTangent(sTr, s, vecs, ghat, scale) RESULT(ans)
  REAL(DFP), INTENT(IN) :: sTr(3)
  REAL(DFP), INTENT(IN) :: s(3)
  REAL(DFP), INTENT(IN) :: vecs(3, 3)
  REAL(DFP), INTENT(IN) :: ghat(3, 3)
  REAL(DFP), INTENT(IN) :: scale
  REAL(DFP) :: ans(6, 6)

  REAL(DFP) :: Ei(6, 3), mij(6), ratio
  INTEGER(I4B) :: ii, jj

  DO ii = 1, 3
    Ei(:, ii) = EigProj(vecs(:, ii))
  END DO

  ans = math%zero
  loop_ii: DO ii = 1, 3
    DO jj = 1, 3
      ans = ans + ghat(ii, jj) * VoigtOuter(Ei(:, ii), Mandel(Ei(:, jj)))
    END DO
  END DO loop_ii

  loop_pair: DO ii = 1, 2
    DO jj = ii + 1, 3
      IF (ABS(sTr(ii) - sTr(jj)) .GT. 1.0E-10_DFP * scale) THEN
        ratio = (s(ii) - s(jj)) / (sTr(ii) - sTr(jj))
      ELSE
        ratio = math%half * (ghat(ii, ii) - ghat(ii, jj) - ghat(jj, ii) + &
                             ghat(jj, jj))
      END IF

      mij = SymProd(vecs(:, ii), vecs(:, jj))
      ans = ans + math%two * ratio * VoigtOuter(mij, Mandel(mij))
    END DO
  END DO loop_pair
END FUNCTION SpectralTangent

END SUBMODULE UpdateMethods
