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
! date: 2026-11-23
! summary: Isotropic linear elasticity: free functions
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_Class@ElasticMethods`.

SUBMODULE(LinearElasticModel_Class) ElasticMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE MaterialJacobian_Method, ONLY: Rank4DeviatoricProjector
USE MaterialJacobian_Method, ONLY: Rank4IdentityOtimesIdentity
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                          BulkShearFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE BulkShearFromInput
INTEGER(I4B) :: ii, jj, ngiven
INTEGER(I4B) :: idx(2)

bulkModulus = math%zero
shearModulus = math%zero
isok = .FALSE.

ngiven = 0
idx = 0
ii_loop: DO ii = 1, TypeElasticityOpt%nIsotropicInput
  IF (.NOT. isGiven(ii)) CYCLE ii_loop
  ngiven = ngiven + 1
  IF (ngiven .LE. 2) idx(ngiven) = ii
END DO ii_loop

! the first two given constants are used
IF (ngiven .LT. 2) RETURN

ii = idx(1)
jj = idx(2)
IF (ii .EQ. 1) THEN
  CALL FromYoungsModulus(vals(1), jj, vals(jj), bulkModulus, shearModulus)
ELSE
  CALL FromOtherPair(vals, ii, jj, bulkModulus, shearModulus)
END IF

isok = bulkModulus .GT. math%zero .AND. shearModulus .GT. math%zero
END PROCEDURE BulkShearFromInput

!----------------------------------------------------------------------------
!                                                     IsotropicElasticTangent
!----------------------------------------------------------------------------

MODULE PROCEDURE IsotropicElasticTangent
ans = bulkModulus * Rank4IdentityOtimesIdentity() + &
      math%two * shearModulus * Rank4DeviatoricProjector()
END PROCEDURE IsotropicElasticTangent

!----------------------------------------------------------------------------
!                                                  IsotropicElasticCompliance
!----------------------------------------------------------------------------

MODULE PROCEDURE IsotropicElasticCompliance
INTEGER(I4B) :: ii
REAL(DFP) :: a

! eps = tr(sigma) / (9 K) I + dev(sigma) / (2 G), engineering shear
a = math%one / (9.0_DFP * bulkModulus) - &
    math%one / (6.0_DFP * shearModulus)
ans = math%zero
ans(1:3, 1:3) = a
DO ii = 1, 3
  ans(ii, ii) = a + math%one / (math%two * shearModulus)
  ans(ii + 3, ii + 3) = math%one / shearModulus
END DO
END PROCEDURE IsotropicElasticCompliance

!----------------------------------------------------------------------------
!                                                           FromYoungsModulus
!----------------------------------------------------------------------------

!> Bulk and shear modulus from Young's modulus `EE` and the input `jj` of
! [[LinearElasticModel_:GetInputName]]: 2 `poissonRatio`, 3 `bulkModulus`,
! 4 `shearModulus`, 5 `lambda`

PURE SUBROUTINE FromYoungsModulus(EE, jj, vj, KK, GG)
  REAL(DFP), INTENT(IN) :: EE
  INTEGER(I4B), INTENT(IN) :: jj
  REAL(DFP), INTENT(IN) :: vj
  REAL(DFP), INTENT(OUT) :: KK, GG
  REAL(DFP) :: rr

  SELECT CASE (jj)
  CASE (2)
    ! poissonRatio
    GG = EE / (math%two * (math%one + vj))
    KK = EE / (math%three * (math%one - math%two * vj))
  CASE (3)
    KK = vj
    GG = math%three * KK * EE / (9.0_DFP * KK - EE)
  CASE (4)
    GG = vj
    KK = EE * GG / (math%three * (math%three * GG - EE))
  CASE (5)
    rr = SQRT(EE**2 + 9.0_DFP * vj**2 + math%two * EE * vj)
    KK = (EE + math%three * vj + rr) / 6.0_DFP
    GG = (EE - math%three * vj + rr) / 4.0_DFP
  CASE DEFAULT
    KK = math%zero
    GG = math%zero
  END SELECT
END SUBROUTINE FromYoungsModulus

!----------------------------------------------------------------------------
!                                                               FromOtherPair
!----------------------------------------------------------------------------

!> Bulk and shear modulus from the inputs `ii` < `jj` of
! [[LinearElasticModel_:GetInputName]]: 2 `poissonRatio`, 3 `bulkModulus`,
! 4 `shearModulus`, 5 `lambda`; `vals` are their values

PURE SUBROUTINE FromOtherPair(vals, ii, jj, KK, GG)
  REAL(DFP), INTENT(IN) :: vals(:)
  INTEGER(I4B), INTENT(IN) :: ii, jj
  REAL(DFP), INTENT(OUT) :: KK, GG
  REAL(DFP) :: vi, vj

  vi = vals(ii)
  vj = vals(jj)
  KK = math%zero
  GG = math%zero

  SELECT CASE (10 * ii + jj)
  CASE (23)
    ! poissonRatio, bulkModulus
    KK = vj
    GG = math%three * KK * (math%one - math%two * vi) / &
         (math%two * (math%one + vi))
  CASE (24)
    ! poissonRatio, shearModulus
    GG = vj
    KK = math%two * GG * (math%one + vi) / &
         (math%three * (math%one - math%two * vi))
  CASE (25)
    ! poissonRatio, lambda
    GG = vj * (math%one - math%two * vi) / (math%two * vi)
    KK = vj * (math%one + vi) / (math%three * vi)
  CASE (34)
    ! bulkModulus, shearModulus
    KK = vi
    GG = vj
  CASE (35)
    ! bulkModulus, lambda
    KK = vi
    GG = 1.5_DFP * (vi - vj)
  CASE (45)
    ! shearModulus, lambda
    GG = vi
    KK = vj + math%two * vi / math%three
  CASE DEFAULT
    KK = math%zero
  END SELECT
END SUBROUTINE FromOtherPair

END SUBMODULE ElasticMethods
