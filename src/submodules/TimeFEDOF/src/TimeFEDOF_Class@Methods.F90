! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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
!

SUBMODULE(TimeFEDOF_Class) Methods
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ElemShapeData_Method, ONLY: ElemShapeDataDeallocate => DEALLOCATE
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE QuadraturePoint_Method, ONLY: QuadraturePointDeallocate => DEALLOCATE
USE ReallocateUtility, ONLY: Reallocate
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TimeFEDOF_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

obj%isInit = .TRUE.

#ifdef DEBUG_VER
isok = LEN(baseInterpolation) .GE. 4
CALL AssertError1(isok, myName, &
                  "baseInterpolation should have 4 letters or more, "// &
                  "but it is "//baseInterpolation)

isok = LEN(baseContinuity) .GE. 2
CALL AssertError1(isok, myName, &
                  "baseContinuity should have 2 letters or more, "// &
                  "but it is "//baseContinuity)
#endif

obj%baseInterpolation = UpperCase(baseInterpolation(1:4))
IF (obj%baseInterpolation == "LAGR") obj%isLagr = .TRUE.

#ifdef DEBUG_VER
IF (obj%isLagr) THEN
  isok = PRESENT(ipType)
  CALL AssertError1(isok, myName, "ipType should be present")
END IF
#endif

obj%baseContinuity = UpperCase(baseContinuity(1:2))

obj%fe => OneDimFEFactory(baseInterpolation=obj%baseInterpolation)

#ifdef DEBUG_VER
isok = ASSOCIATED(obj%fe)
CALL AssertError1(isok, myName, "obj%fe is not associated")
#endif

CALL obj%fe%Initiate( &
  baseContinuity=obj%baseContinuity, order=order, &
  baseInterpolation=obj%baseInterpolation, ipType=ipType, &
  basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, &
  feType=feType, dofType=dofType, transformType=transformType, &
  quadratureType=quadratureType, quadratureOrder=quadratureOrder, &
  quadratureIsOrder=quadratureIsOrder, quadratureNips=quadratureNips, &
  quadratureIsNips=quadratureIsNips, quadratureAlpha=quadratureAlpha, &
  quadratureBeta=quadratureBeta, quadratureLambda=quadratureLambda)

obj%cellOrder = INT(order, kind=INT8)
obj%tdof = order + 1

isok = PRESENT(scaleForQuadOrder)
IF (isok) obj%scaleForQuadOrder = INT(scaleForQuadOrder, kind=INT8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = .FALSE.
obj%isLagr = .FALSE.
obj%isMaxConSet = .FALSE.
obj%isMaxQuadPointSet = .FALSE.
obj%tdof = 0
obj%maxCon = 0
obj%maxQuadPoint = 0
obj%baseContinuity = "H1"
obj%baseInterpolation = "LAGR"
obj%scaleForQuadOrder = 2_INT8
obj%cellOrder = 0

isok = ASSOCIATED(obj%fe)
IF (isok) THEN
  CALL obj%fe%DEALLOCATE()
  DEALLOCATE (obj%fe)
END IF
obj%fe => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Copy
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Copy
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Copy()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! In obj = obj both objects have the same element: keep it
isok = ASSOCIATED(obj%fe, obj2%fe)
IF (.NOT. isok) THEN
  CALL obj%DEALLOCATE()
  isok = ASSOCIATED(obj2%fe)
  IF (isok) ALLOCATE (obj%fe, SOURCE=obj2%fe)
END IF

obj%isInit = obj2%isInit
obj%isLagr = obj2%isLagr
obj%isMaxConSet = obj2%isMaxConSet
obj%isMaxQuadPointSet = obj2%isMaxQuadPointSet
obj%tdof = obj2%tdof
obj%maxCon = obj2%maxCon
obj%maxQuadPoint = obj2%maxQuadPoint
obj%baseContinuity = obj2%baseContinuity
obj%baseInterpolation = obj2%baseInterpolation
obj%scaleForQuadOrder = obj2%scaleForQuadOrder
obj%cellOrder = obj2%cellOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Copy

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)
CALL Display(obj%isInit, "isInitiated: ", unitno=unitno)
IF (.NOT. obj%isInit) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Display(obj%isLagr, "isLagrange: ", unitno=unitno)
CALL Display(obj%isMaxConSet, "isMaxConSet: ", unitno=unitno)
CALL Display(obj%isMaxQuadPointSet, "isMaxQuadPointSet: ", unitno=unitno)
CALL Display(obj%tdof, "tdof: ", unitno=unitno)
CALL Display(obj%maxCon, "maxCon: ", unitno=unitno)
CALL Display(obj%maxQuadPoint, "maxQuadPoint: ", unitno=unitno)
CALL Display(obj%baseContinuity, "baseContinuity: ", unitno=unitno)
CALL Display(obj%baseInterpolation, "baseInterpolation: ", unitno=unitno)
CALL Display(obj%scaleForQuadOrder, "scaleForQuadOrder: ", unitno=unitno)
CALL Display(obj%cellOrder, "cellOrder: ", unitno=unitno)

isok = ASSOCIATED(obj%fe)
CALL Display(isok, "fe ASSOCIATED: ", unitno=unitno)
IF (isok) THEN
  CALL Display(" ", unitno=unitno)
  CALL obj%fe%Display(msg="fe: ", unitno=unitno)
  CALL Display(" ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                               IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsInitiated()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isInit

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                               GetCaseName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCaseName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCaseName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%baseContinuity//obj%baseInterpolation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCaseName

!----------------------------------------------------------------------------
!                                                                GetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalDOF()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalDOF

!----------------------------------------------------------------------------
!                                                       GetBaseInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBaseInterpolation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBaseInterpolation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%baseInterpolation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBaseInterpolation

!----------------------------------------------------------------------------
!                                                                 IsLagrange
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsLagrange
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsLagrange()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isLagr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsLagrange

!----------------------------------------------------------------------------
!                                                           GetBaseContinuity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBaseContinuity
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBaseContinuity()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%baseContinuity

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBaseContinuity

!----------------------------------------------------------------------------
!                                                               GetCellOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCellOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%cellOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetCellOrder

!----------------------------------------------------------------------------
!                                                              GetFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFEPointer
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFEPointer()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => obj%fe

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFEPointer

!----------------------------------------------------------------------------
!                                                    GetMaxTotalConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxTotalConnectivity
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMaxTotalConnectivity()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (.NOT. obj%isMaxConSet) THEN
  obj%maxCon = obj%tdof
  obj%isMaxConSet = .TRUE.
END IF

ans = obj%maxCon

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMaxTotalConnectivity

!----------------------------------------------------------------------------
!                                                GetMaxTotalQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxTotalQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMaxTotalQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: cellOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ASSOCIATED(obj%fe)
CALL AssertError1(isok, myName, &
                  "obj%fe is not associated, Initiate obj first")
#endif

IF (.NOT. obj%isMaxQuadPointSet) THEN
  cellOrder = obj%cellOrder * obj%scaleForQuadOrder
  CALL obj%fe%SetQuadratureOrder(order=cellOrder)
  obj%maxQuadPoint = obj%fe%GetTotalQuadraturePoints()
  obj%isMaxQuadPointSet = .TRUE.
END IF

ans = obj%maxQuadPoint

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMaxTotalQuadraturePoints

!----------------------------------------------------------------------------
!                                                             GetTimeWeights
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTimeWeights
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTimeWeights()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: tVertices = 2
TYPE(ElemShapeData_) :: elemsd, geoElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: massMat(:, :), funcValue(:)
INTEGER(I4B), ALLOCATABLE :: ipiv(:)
INTEGER(I4B) :: ii, nips, tsize, tEnds
LOGICAL(LGT) :: isHierarchical, isBubble

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isHierarchical = obj%baseInterpolation .EQ. "HIER" .OR. &
                 obj%baseInterpolation .EQ. "HEIR"

! number of DOFs that are values of the function
tEnds = obj%tdof
IF (isHierarchical) tEnds = tVertices

#ifdef DEBUG_VER
isok = obj%isLagr .OR. isHierarchical
CALL AssertError1(isok, myName, &
                  "Only Lagrange and hierarchical interpolation are "// &
                  "supported; baseInterpolation is "// &
                  obj%baseInterpolation)

IF (PRESENT(times)) THEN
  isok = SIZE(times) .EQ. tEnds
  CALL AssertError1(isok, myName, &
                    "Size of times should be "//ToString(tEnds))

  DO ii = 1, SIZE(times) - 1
    isok = ALL(ABS(times(ii + 1:) - times(ii)) .GT. math%zero)
    CALL AssertError1(isok, myName, &
                      "times should be distinct; times("// &
                      ToString(ii)//") is repeated.")
  END DO
END IF
#endif

IF (PRESENT(times)) THEN
  ! order 1 has no DOFs other than the two ends
  isBubble = isHierarchical .AND. obj%tdof .GT. tVertices
  nips = 0
  IF (isBubble) THEN
    CALL obj%SetFE()
    CALL obj%fe%GetGlobalTimeElemShapeData( &
      elemsd=elemsd, times=times, geoElemsd=geoElemsd, quad=quad)
    nips = elemsd%nips
  END IF

  CALL Reallocate(sampleTimes, tEnds + nips)
  CALL Reallocate(weights, obj%tdof, tEnds + nips)
  sampleTimes(1:tEnds) = times(1:tEnds)
  weights = math%zero
  DO ii = 1, tEnds
    weights(ii, ii) = math%one
  END DO

  IF (isBubble) THEN
    sampleTimes(tEnds + 1:) = elemsd%coord(1, 1:nips)

    CALL Reallocate(massMat, obj%tdof, obj%tdof)
    CALL Reallocate(ipiv, obj%tdof)
    CALL Reallocate(funcValue, nips)

    ! Column ii: projection of the values at the quadrature points when the
    ! function is 1 at sampleTimes(ii) and 0 at the other sample times
    DO ii = 1, tEnds + nips
      IF (ii .LE. tEnds) THEN
        funcValue(1:nips) = -elemsd%N(ii, 1:nips)
      ELSE
        funcValue = math%zero
        funcValue(ii - tEnds) = math%one
      END IF

      CALL GetL2ProjectionDOFValueFromQuadrature( &
        elemsd=elemsd, func=funcValue, ans=weights(tEnds + 1:, ii), &
        tsize=tsize, massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
        tVertices=tVertices)
    END DO

    DEALLOCATE (massMat, ipiv, funcValue)
    CALL ElemShapeDataDeallocate(elemsd)
    CALL ElemShapeDataDeallocate(geoElemsd)
    CALL QuadraturePointDeallocate(quad)
  END IF

ELSE
  CALL Reallocate(sampleTimes, 1)
  CALL Reallocate(weights, obj%tdof, 1)
  sampleTimes = math%zero
  weights = math%zero
  weights(1:tEnds, 1) = math%one
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTimeWeights

!----------------------------------------------------------------------------
!                                                                      SetFE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFE
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetFE()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: cellOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ASSOCIATED(obj%fe)
CALL AssertError1(isok, myName, &
                  "obj%fe is not associated, Initiate obj first")
#endif

cellOrder = obj%cellOrder
CALL obj%fe%SetOrder(order=cellOrder)
! CALL obj%fe%SetOrientation(cellOrient=cellOrient)
cellOrder = cellOrder * obj%scaleForQuadOrder
CALL obj%fe%SetQuadratureOrder(order=cellOrder)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetFE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
