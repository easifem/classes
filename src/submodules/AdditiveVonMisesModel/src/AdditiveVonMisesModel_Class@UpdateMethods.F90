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
! summary: Stress update and yield function of AdditiveVonMisesModel_

SUBMODULE(AdditiveVonMisesModel_Class) UpdateMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE MaterialJacobian_Method, ONLY: Rank4DeviatoricProjector
USE MaterialJacobian_Method, ONLY: Rank4IdentityOtimesIdentity
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtOuter
USE VoigtUtility, ONLY: VoigtStressNorm
IMPLICIT NONE

REAL(DFP), PARAMETER :: sqrt23 = 0.816496580927726032732428024901964_DFP
!! sqrt(2/3)

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Update
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Update
REAL(DFP) :: sigTr(6), xi(6), N(6), normXi, radius, ftr, dgamma, G, &
             hsum, theta, thetaBar, alpha0, Ce(6, 6), sy, hiso, hkin, K
INTEGER(I4B) :: ne

! the elastic model: radial return needs isotropic constant moduli
ne = obj%GetElasticPropsSize()
CALL obj%GetReferenceElasticParam(props=props, bulkModulus=K, &
                                  shearModulus=G)
CALL obj%GetElasticTangent(props=props, Ce=Ce)
sy = props(ne + VM_SY)
hiso = props(ne + VM_HISO)
hkin = props(ne + VM_HKIN)

hsum = hiso + hkin

internal(1:VONMISES_TOTAL_INTERNAL) = internal0(1:VONMISES_TOTAL_INTERNAL)
plasticStrain(1:6) = plasticStrain0(1:6)
alpha0 = internal0(1)

! trial state
sigTr = stress0 + MATMUL(Ce, strain - strain0)
xi = VoigtDev(sigTr) - internal0(2:7)
normXi = VoigtStressNorm(xi)
radius = sqrt23 * (sy + hiso * alpha0)
ftr = normXi - radius

IF (ftr .LE. &
    TypeInfinitesimalStrainModelOpt%yieldTolerance * sqrt23 * sy) THEN
  stress = sigTr
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%elastic
  RETURN
END IF

! plastic correction (radial return)
dgamma = ftr / (math%two * G + math%two / math%three * hsum)
N = xi / normXi

stress = sigTr - math%two * G * dgamma * N

internal(1) = alpha0 + sqrt23 * dgamma
plasticStrain(1:3) = plasticStrain0(1:3) + dgamma * N(1:3)
plasticStrain(4:6) = plasticStrain0(4:6) + math%two * dgamma * N(4:6)
internal(2:7) = internal0(2:7) + &
                math%two / math%three * hkin * dgamma * N

info = TypeInfinitesimalStrainModelOpt%plastic

IF (.NOT. PRESENT(D)) RETURN

theta = math%one - math%two * G * dgamma / normXi
thetaBar = math%one / (math%one + hsum / (math%three * G)) - &
           (math%one - theta)

D = K * Rank4IdentityOtimesIdentity() + &
    math%two * G * theta * Rank4DeviatoricProjector() - &
    math%two * G * thetaBar * VoigtOuter(N, N)
END PROCEDURE obj_Update

!----------------------------------------------------------------------------
!                                                           GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
REAL(DFP) :: xi(6)
INTEGER(I4B) :: ne

ne = obj%GetElasticPropsSize()
xi = VoigtDev(stress) - internal(2:7)
ans = VoigtStressNorm(xi) - sqrt23 * (props(ne + VM_SY) + &
                                      props(ne + VM_HISO) * internal(1))
END PROCEDURE obj_GetYieldFunction

END SUBMODULE UpdateMethods
