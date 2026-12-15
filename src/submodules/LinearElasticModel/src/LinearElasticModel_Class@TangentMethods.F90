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
! date: 2026-11-26
! summary: Elastic tangent, compliance and moduli of each elastic symmetry
!
! The orthotropic constants `cons` are
! `[E_x, E_y, E_z, nu_xy, nu_xz, nu_yz, G_xy, G_xz, G_yz]`. A transversely
! isotropic material uses the orthotropic constants of its axis. The
! Voigt order is xx, yy, zz, xy, yz, xz.
!
! Changes:
!   - 2026-11-26: `GetReferenceElasticParam`, `GetElasticTangent` and
!     `GetElasticCompliance` moved here from `@GetMethods`. The isotropic
!     tangent and compliance moved here from `@ElasticMethods`, which this
!     submodule replaces. They are private helpers now.

SUBMODULE(LinearElasticModel_Class) TangentMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModelValidateProps
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE MaterialJacobian_Method, ONLY: Rank4DeviatoricProjector
USE MaterialJacobian_Method, ONLY: Rank4IdentityOtimesIdentity
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                    GetReferenceElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetReferenceElasticParam
REAL(DFP) :: Ce(6, 6), diag, offDiag, shear

IF (obj%elasticityType .EQ. TypeElasticityOpt%isotropic) THEN
  bulkModulus = props(TypeElasticityOpt%indxBulkModulus)
  shearModulus = props(TypeElasticityOpt%indxShearModulus)
ELSE
  ! Voigt averages of the tangent
  CALL obj%GetElasticTangent(props=props, Ce=Ce)
  diag = Ce(1, 1) + Ce(2, 2) + Ce(3, 3)
  offDiag = Ce(1, 2) + Ce(2, 3) + Ce(1, 3)
  shear = Ce(4, 4) + Ce(5, 5) + Ce(6, 6)
  bulkModulus = (diag + math%two * offDiag) / math%nine
  shearModulus = (diag - offDiag + math%three * shear) / 15.0_DFP
END IF
END PROCEDURE obj_GetReferenceElasticParam

!----------------------------------------------------------------------------
!                                                           GetElasticTangent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangent
SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  Ce = IsotropicTangent( &
       bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
       shearModulus=props(TypeElasticityOpt%indxShearModulus))
CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  Ce = OrthotropicTangent(OrthotropicConstants(obj, props))
CASE (TypeElasticityOpt%anisotropic)
  Ce = AnisotropicTangent(props(1:TypeElasticityOpt%nAnisotropicProps))
CASE DEFAULT
  Ce = math%zero
END SELECT
END PROCEDURE obj_GetElasticTangent

!----------------------------------------------------------------------------
!                                                        GetElasticCompliance
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticCompliance
SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  invCe = IsotropicCompliance( &
          bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
          shearModulus=props(TypeElasticityOpt%indxShearModulus))
CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  invCe = OrthotropicCompliance(OrthotropicConstants(obj, props))
CASE (TypeElasticityOpt%anisotropic)
  invCe = InverseByCholesky( &
          AnisotropicTangent(props(1:TypeElasticityOpt%nAnisotropicProps)))
CASE DEFAULT
  invCe = math%zero
END SELECT
END PROCEDURE obj_GetElasticCompliance

!----------------------------------------------------------------------------
!                                                               ValidateProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateProps
REAL(DFP) :: L(6, 6)
CHARACTER(:), ALLOCATABLE :: reason

reason = ""

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  CALL AbstractInfinitesimalStrainModelValidateProps(obj=obj, &
                                                     props=props, &
                                                     isok=isok, msg=reason)
CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  CALL ValidateOrthotropic(cons=OrthotropicConstants(obj, props), &
                           isok=isok, reason=reason)
CASE (TypeElasticityOpt%anisotropic)
  CALL CholeskyFactor( &
    A=AnisotropicTangent(props(1:TypeElasticityOpt%nAnisotropicProps)), &
    L=L, isok=isok)
  IF (.NOT. isok) reason = "the stiffness is not positive definite"
CASE DEFAULT
  isok = math%no
  reason = "the elasticity type is not known"
END SELECT

IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_ValidateProps

!----------------------------------------------------------------------------
!                                                            IsotropicTangent
!----------------------------------------------------------------------------

!> Isotropic tangent $C = K \, I \otimes I + 2 G \, P_{dev}$ (engineering
! shear strain)

PURE FUNCTION IsotropicTangent(bulkModulus, shearModulus) RESULT(ans)
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP) :: ans(6, 6)

  ans = bulkModulus * Rank4IdentityOtimesIdentity() + &
        math%two * shearModulus * Rank4DeviatoricProjector()
END FUNCTION IsotropicTangent

!----------------------------------------------------------------------------
!                                                         IsotropicCompliance
!----------------------------------------------------------------------------

!> Isotropic compliance, the inverse of [[IsotropicTangent]]:
! `eps = tr(sigma) / (9 K) I + dev(sigma) / (2 G)` (engineering shear)

PURE FUNCTION IsotropicCompliance(bulkModulus, shearModulus) RESULT(ans)
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP) :: ans(6, 6)

  INTEGER(I4B) :: ii
  REAL(DFP) :: a

  a = math%one / (math%nine * bulkModulus) - &
      math%one / (math%six * shearModulus)
  ans = math%zero
  ans(1:3, 1:3) = a
  DO ii = 1, 3
    ans(ii, ii) = a + math%one / (math%two * shearModulus)
    ans(ii + 3, ii + 3) = math%one / shearModulus
  END DO
END FUNCTION IsotropicCompliance

!----------------------------------------------------------------------------
!                                                            ReciprocalRatios
!----------------------------------------------------------------------------

!> Poisson's ratios `[nu_yx, nu_zx, nu_zy]` of the orthotropic constants
! `cons`, from `nu_ji = nu_ij E_j / E_i`

PURE FUNCTION ReciprocalRatios(cons) RESULT(ans)
  REAL(DFP), INTENT(IN) :: cons(9)
  REAL(DFP) :: ans(3)

  ans(1) = cons(4) * cons(2) / cons(1)
  ans(2) = cons(5) * cons(3) / cons(1)
  ans(3) = cons(6) * cons(3) / cons(2)
END FUNCTION ReciprocalRatios

!----------------------------------------------------------------------------
!                                                            OrthotropicDelta
!----------------------------------------------------------------------------

!> Denominator `Delta` of the orthotropic tangent of the constants `cons`,
! see [[obj_GetElasticTangent]]

PURE FUNCTION OrthotropicDelta(cons) RESULT(ans)
  REAL(DFP), INTENT(IN) :: cons(9)
  REAL(DFP) :: ans

  REAL(DFP) :: nuT(3)

  nuT = ReciprocalRatios(cons)
  ans = math%one - cons(4) * nuT(1) - cons(6) * nuT(3) - &
        nuT(2) * cons(5) - math%two * nuT(1) * nuT(3) * cons(5)
END FUNCTION OrthotropicDelta

!----------------------------------------------------------------------------
!                                                          OrthotropicTangent
!----------------------------------------------------------------------------

!> Tangent of the orthotropic constants `cons` in closed form

PURE FUNCTION OrthotropicTangent(cons) RESULT(ans)
  REAL(DFP), INTENT(IN) :: cons(9)
  REAL(DFP) :: ans(6, 6)

  REAL(DFP) :: nuT(3), delta

  ! nuT = [nu_yx, nu_zx, nu_zy]
  nuT = ReciprocalRatios(cons)
  delta = OrthotropicDelta(cons)

  ans = math%zero
  ans(1, 1) = (math%one - cons(6) * nuT(3)) * cons(1) / delta
  ans(2, 2) = (math%one - cons(5) * nuT(2)) * cons(2) / delta
  ans(3, 3) = (math%one - cons(4) * nuT(1)) * cons(3) / delta
  ans(1, 2) = (nuT(1) + nuT(2) * cons(6)) * cons(1) / delta
  ans(1, 3) = (nuT(2) + nuT(1) * nuT(3)) * cons(1) / delta
  ans(2, 3) = (nuT(3) + cons(4) * nuT(2)) * cons(2) / delta
  ans(2, 1) = ans(1, 2)
  ans(3, 1) = ans(1, 3)
  ans(3, 2) = ans(2, 3)

  ! shear: xy, yz, xz
  ans(4, 4) = cons(7)
  ans(5, 5) = cons(9)
  ans(6, 6) = cons(8)
END FUNCTION OrthotropicTangent

!----------------------------------------------------------------------------
!                                                       OrthotropicCompliance
!----------------------------------------------------------------------------

!> Compliance of the orthotropic constants `cons`

PURE FUNCTION OrthotropicCompliance(cons) RESULT(ans)
  REAL(DFP), INTENT(IN) :: cons(9)
  REAL(DFP) :: ans(6, 6)

  ans = math%zero
  ans(1, 1) = math%one / cons(1)
  ans(2, 2) = math%one / cons(2)
  ans(3, 3) = math%one / cons(3)
  ans(1, 2) = -cons(4) / cons(1)
  ans(1, 3) = -cons(5) / cons(1)
  ans(2, 3) = -cons(6) / cons(2)
  ans(2, 1) = ans(1, 2)
  ans(3, 1) = ans(1, 3)
  ans(3, 2) = ans(2, 3)

  ! shear: xy, yz, xz
  ans(4, 4) = math%one / cons(7)
  ans(5, 5) = math%one / cons(9)
  ans(6, 6) = math%one / cons(8)
END FUNCTION OrthotropicCompliance

!----------------------------------------------------------------------------
!                                                        OrthotropicConstants
!----------------------------------------------------------------------------

!> Orthotropic constants `cons` (see the top of this submodule) of an
! orthotropic or transversely isotropic model: `props` itself, or
! [[TransIsotropicConstants]] of the axis of symmetry

PURE FUNCTION OrthotropicConstants(obj, props) RESULT(ans)
  CLASS(LinearElasticModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP) :: ans(9)

  IF (obj%elasticityType .EQ. TypeElasticityOpt%transIsotropic) THEN
    ans = TransIsotropicConstants( &
          props(1:TypeElasticityOpt%nTransIsotropicProps), obj%symmetryAxis)
  ELSE
    ans = props(1:TypeElasticityOpt%nOrthotropicProps)
  END IF
END FUNCTION OrthotropicConstants

!----------------------------------------------------------------------------
!                                                     TransIsotropicConstants
!----------------------------------------------------------------------------

!> Orthotropic constants of the transversely isotropic parameters
! `tprops = [E_p, E_n, nu_p, nu_pn, G_pn]` with the normal `axis` (1 x,
! 2 y, 3 z); zero for another axis. The shear modulus in the plane is
! `G_p = E_p / (2 (1 + nu_p))`, and `nu_np = nu_pn E_n / E_p`.

PURE FUNCTION TransIsotropicConstants(tprops, axis) RESULT(ans)
  REAL(DFP), INTENT(IN) :: tprops(5)
  INTEGER(I4B), INTENT(IN) :: axis
  REAL(DFP) :: ans(9)

  REAL(DFP) :: Ep, En, nup, nupn, nunp, Gp, Gpn

  Ep = tprops(1)
  En = tprops(2)
  nup = tprops(3)
  nupn = tprops(4)
  Gpn = tprops(5)
  Gp = Ep / (math%two * (math%one + nup))
  nunp = nupn * En / Ep

  SELECT CASE (axis)
  CASE (1)
    ! plane yz
    ans = [En, Ep, Ep, nunp, nunp, nup, Gpn, Gpn, Gp]
  CASE (2)
    ! plane xz
    ans = [Ep, En, Ep, nupn, nup, nunp, Gpn, Gp, Gpn]
  CASE (3)
    ! plane xy
    ans = [Ep, Ep, En, nup, nupn, nupn, Gp, Gpn, Gpn]
  CASE DEFAULT
    ans = math%zero
  END SELECT
END FUNCTION TransIsotropicConstants

!----------------------------------------------------------------------------
!                                                         ValidateOrthotropic
!----------------------------------------------------------------------------

!> Check the orthotropic constants `cons`: positive moduli and a positive
! definite compliance

PURE SUBROUTINE ValidateOrthotropic(cons, isok, reason)
  REAL(DFP), INTENT(IN) :: cons(9)
  LOGICAL(LGT), INTENT(OUT) :: isok
  CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: reason

  REAL(DFP) :: nuT(3)

  isok = ALL(cons(1:3) .GT. math%zero) .AND. ALL(cons(7:9) .GT. math%zero)
  IF (.NOT. isok) THEN
    reason = "a Young's modulus or a shear modulus is not positive"
    RETURN
  END IF

  ! pairs xy, xz, yz, then the determinant
  nuT = ReciprocalRatios(cons)
  isok = ALL(math%one - cons(4:6) * nuT .GT. math%zero)
  IF (isok) isok = OrthotropicDelta(cons) .GT. math%zero
  IF (.NOT. isok) THEN
    reason = "the Poisson's ratios do not give a positive definite "// &
             "compliance"
  END IF
END SUBROUTINE ValidateOrthotropic

!----------------------------------------------------------------------------
!                                                          AnisotropicTangent
!----------------------------------------------------------------------------

!> Symmetric tangent of the anisotropic parameters, its upper triangle
! row by row

PURE FUNCTION AnisotropicTangent(props) RESULT(ans)
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP) :: ans(6, 6)

  INTEGER(I4B) :: kk

  DO kk = 1, SIZE(anisoRow)
    ans(anisoRow(kk), anisoCol(kk)) = props(kk)
    ans(anisoCol(kk), anisoRow(kk)) = props(kk)
  END DO
END FUNCTION AnisotropicTangent

!----------------------------------------------------------------------------
!                                                              CholeskyFactor
!----------------------------------------------------------------------------

!> Lower Cholesky factor `L` of the symmetric matrix `A`, `A = L L^T`;
! `isok` is false if `A` is not positive definite

PURE SUBROUTINE CholeskyFactor(A, L, isok)
  REAL(DFP), INTENT(IN) :: A(6, 6)
  REAL(DFP), INTENT(OUT) :: L(6, 6)
  LOGICAL(LGT), INTENT(OUT) :: isok

  INTEGER(I4B) :: ii, jj
  REAL(DFP) :: pivot

  L = math%zero
  isok = math%yes

  jj_loop: DO jj = 1, 6
    pivot = A(jj, jj) - DOT_PRODUCT(L(jj, 1:jj - 1), L(jj, 1:jj - 1))
    isok = pivot .GT. math%zero
    IF (.NOT. isok) RETURN

    L(jj, jj) = SQRT(pivot)
    DO ii = jj + 1, 6
      L(ii, jj) = (A(ii, jj) - DOT_PRODUCT(L(ii, 1:jj - 1), &
                                           L(jj, 1:jj - 1))) / L(jj, jj)
    END DO
  END DO jj_loop
END SUBROUTINE CholeskyFactor

!----------------------------------------------------------------------------
!                                                           InverseByCholesky
!----------------------------------------------------------------------------

!> Inverse of the symmetric positive definite matrix `A` by its Cholesky
! factor, zero if `A` is not positive definite. Column `kk` solves
! `L y = e_kk`, then `L^T x = y`. Unlike `Inv` of easifem base it has no
! absolute threshold of the determinant.

PURE FUNCTION InverseByCholesky(A) RESULT(ans)
  REAL(DFP), INTENT(IN) :: A(6, 6)
  REAL(DFP) :: ans(6, 6)

  REAL(DFP) :: L(6, 6), y(6)
  INTEGER(I4B) :: ii, kk
  LOGICAL(LGT) :: isok

  ans = math%zero
  CALL CholeskyFactor(A=A, L=L, isok=isok)
  IF (.NOT. isok) RETURN

  kk_loop: DO kk = 1, 6
    DO ii = 1, 6
      y(ii) = (MERGE(math%one, math%zero, ii .EQ. kk) - &
               DOT_PRODUCT(L(ii, 1:ii - 1), y(1:ii - 1))) / L(ii, ii)
    END DO

    DO ii = 6, 1, -1
      ans(ii, kk) = (y(ii) - DOT_PRODUCT(L(ii + 1:6, ii), &
                                         ans(ii + 1:6, kk))) / L(ii, ii)
    END DO
  END DO kk_loop
END FUNCTION InverseByCholesky

END SUBMODULE TangentMethods
