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
! summary: Stress update of AdditiveDruckerPragerModel_

SUBMODULE(AdditiveDruckerPragerModel_Class) UpdateMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE MaterialJacobian_Method, ONLY: Rank4DeviatoricProjector
USE MaterialJacobian_Method, ONLY: Rank4IdentityOtimesIdentity
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtIdentity
USE VoigtUtility, ONLY: VoigtOuter
USE VoigtUtility, ONLY: VoigtStressNorm
USE VoigtUtility, ONLY: VoigtTrace
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Update
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Update
REAL(DFP) :: deps(6), sigTr(6), sTr(6), N(6), pTr, sqrtJ2Tr, normSTr, &
             epsBar0, coh, phiTr, G, K, H, AA, dgamma, factor, pp, &
             alpha, beta, depsv, tol, Ce(6, 6), c0, eta, etaBar, xi, &
             invCe(6, 6)
INTEGER(I4B) :: ne

! the elastic model: the returns need isotropic constant moduli
ne = obj%GetElasticPropsSize()
CALL obj%GetReferenceElasticParam(props=props, bulkModulus=K, &
                                  shearModulus=G)
CALL obj%GetElasticTangent(props=props, Ce=Ce)
CALL GetConeParam(obj%matchType, props(ne + 1:), eta, etaBar, xi)
c0 = props(ne + DP_C)

H = props(ne + DP_H)

internal(1:DP_TOTAL_INTERNAL) = internal0(1:DP_TOTAL_INTERNAL)
plasticStrain(1:6) = plasticStrain0(1:6)
epsBar0 = internal0(1)
coh = c0 + H * epsBar0

! trial state
deps = strain - strain0
sigTr = stress0 + MATMUL(Ce, deps)
pTr = VoigtTrace(sigTr) / math%three
sTr = VoigtDev(sigTr)
normSTr = VoigtStressNorm(sTr)
sqrtJ2Tr = normSTr / math%sqrt_two

phiTr = sqrtJ2Tr + eta * pTr - xi * coh
tol = TypeInfinitesimalStrainModelOpt%yieldTolerance * &
      MAX(xi * c0, sqrtJ2Tr, ABS(pTr), TINY(math%one))

IF (phiTr .LE. tol) THEN
  stress = sigTr
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%elastic
  RETURN
END IF

! return to the smooth part of the cone
AA = math%one / (G + K * eta * etaBar + xi * xi * H)
dgamma = phiTr * AA

IF (sqrtJ2Tr - G * dgamma .GE. math%zero) THEN

  factor = math%one - G * dgamma / sqrtJ2Tr
  pp = pTr - K * etaBar * dgamma
  stress = factor * sTr + pp * VoigtIdentity()
  internal(1) = epsBar0 + xi * dgamma
  CALL obj%GetElasticCompliance(props=props, invCe=invCe)
  plasticStrain(1:6) = plasticStrain0(1:6) + deps - &
                       MATMUL(invCe, stress - stress0)
  info = TypeInfinitesimalStrainModelOpt%plastic

  IF (PRESENT(D)) THEN
    N = sTr / normSTr
    D = math%two * G * factor * Rank4DeviatoricProjector() &
        + math%two * G * (G * dgamma / sqrtJ2Tr - G * AA) * VoigtOuter(N, N) &
        - math%sqrt_two * G * AA * K &
        * (eta * VoigtOuter(N, VoigtIdentity()) + &
           etaBar * VoigtOuter(VoigtIdentity(), N)) &
        + K * (math%one - K * eta * etaBar * AA) &
        * Rank4IdentityOtimesIdentity()
  END IF

  RETURN
END IF

! return to the apex
IF (eta .LE. math%zero .OR. etaBar .LE. math%zero) THEN
  ! apex return is not defined (zero friction or zero dilatancy)
  stress = sigTr
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%failure
  RETURN
END IF

alpha = xi / etaBar
beta = xi / eta

depsv = (pTr - beta * coh) / (K + alpha * beta * H)
pp = pTr - K * depsv
stress = pp * VoigtIdentity()
internal(1) = epsBar0 + alpha * depsv
CALL obj%GetElasticCompliance(props=props, invCe=invCe)
plasticStrain(1:6) = plasticStrain0(1:6) + deps - &
                     MATMUL(invCe, stress - stress0)
info = TypeInfinitesimalStrainModelOpt%apex

IF (PRESENT(D)) THEN
  D = K * (math%one - K / (K + alpha * beta * H)) * &
      Rank4IdentityOtimesIdentity()
END IF
END PROCEDURE obj_Update

END SUBMODULE UpdateMethods
