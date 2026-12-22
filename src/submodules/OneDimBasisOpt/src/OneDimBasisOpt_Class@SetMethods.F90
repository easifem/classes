! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(OneDimBasisOpt_Class) SetMethods
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "OneDimBasisOpt_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! The coefficients of the Lagrange polynomials depend on these options.
! The argument firstCall is read below, so it overrides this value.
isok = PRESENT(order) .OR. PRESENT(ipType) .OR. PRESENT(basisType) .OR. &
       PRESENT(alpha) .OR. PRESENT(beta) .OR. PRESENT(lambda)
IF (isok) obj%firstCall = .TRUE.

IF (PRESENT(order)) THEN
  obj%order = order
  obj%tdof = order + 1
END IF

IF (PRESENT(feType)) obj%feType = feType
IF (PRESENT(ipType)) obj%ipType = ipType
#ifdef DEBUG_VER
IF (PRESENT(baseInterpolation)) THEN
  isok = LEN(baseInterpolation) .GE. 4
  CALL AssertError1(isok, myName, &
                    "baseInterpolation should have 4 letters or more, "// &
                    "but it is "//baseInterpolation)
END IF
IF (PRESENT(baseContinuity)) THEN
  isok = LEN(baseContinuity) .GE. 2
  CALL AssertError1(isok, myName, &
                    "baseContinuity should have 2 letters or more, "// &
                    "but it is "//baseContinuity)
END IF
#endif

IF (PRESENT(baseContinuity)) obj%baseContinuity = &
  UpperCase(baseContinuity(1:2))
IF (PRESENT(baseInterpolation)) obj%baseInterpolation = &
  UpperCase(baseInterpolation(1:4))
IF (PRESENT(refElemDomain)) obj%refElemDomain = &
  UpperCase(refElemDomain(1:1))
IF (PRESENT(basisType)) obj%basisType = basisType
IF (PRESENT(alpha)) obj%alpha = alpha
IF (PRESENT(beta)) obj%beta = beta
IF (PRESENT(lambda)) obj%lambda = lambda
IF (PRESENT(firstCall)) obj%firstCall = firstCall
IF (PRESENT(dofType)) obj%dofType = dofType
IF (PRESENT(transformType)) obj%transformType = transformType
IF (PRESENT(isSpectral)) obj%isSpectral = isSpectral

CALL obj%quadOpt%SetParam( &
  quadratureType=quadratureType, order=quadratureOrder, &
  nips=quadratureNips, alpha=quadratureAlpha, beta=quadratureBeta, &
  lambda=quadratureLambda)

! A spectral object has one quadrature point per degree of freedom
isok = PRESENT(order) .AND. obj%isSpectral .AND. &
       (obj%baseInterpolation .EQ. "LAGR")
IF (isok) CALL obj%quadOpt%SetNips(nips=obj%tdof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetParam

!----------------------------------------------------------------------------
!                                                              SetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOrder()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%order = order
obj%tdof = order + 1
obj%firstCall = .TRUE.

! A spectral object has one quadrature point per degree of freedom
isok = obj%isSpectral .AND. (obj%baseInterpolation .EQ. "LAGR")
IF (isok) CALL obj%quadOpt%SetNips(nips=obj%tdof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetOrder

!----------------------------------------------------------------------------
!                                                              SetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureOrder()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = obj%isSpectral .AND. (obj%baseInterpolation .EQ. "LAGR")

IF (isok) THEN
  CALL obj%quadOpt%SetNips(nips=obj%tdof)
ELSE
  CALL obj%quadOpt%SetOrder(order=order)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                                           SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureType()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = obj%isSpectral .AND. (obj%baseInterpolation .EQ. "LAGR")

IF (isok) THEN
  CALL obj%quadOpt%SetQuadratureType( &
    quadratureType=obj%ipType, alpha=alpha, beta=beta, lambda=lambda)
ELSE
  CALL obj%quadOpt%SetQuadratureType( &
    quadratureType=quadratureType, alpha=alpha, beta=beta, lambda=lambda)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetQuadratureType

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
