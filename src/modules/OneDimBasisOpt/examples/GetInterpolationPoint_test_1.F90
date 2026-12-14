!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetInterpolationPoint returns one interpolation point

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! The interpolation points are made by Lagrange_GetLocalElemShapeData.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=3_I4B, &
                  quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! Test 1: indx 1 and 2 are the end points
BLOCK
  CALL OK(ABS(obj%GetInterpolationPoint(1_I4B) + 1.0_DFP) .LT. tol, &
          "indx 1 is -1")
  CALL OK(ABS(obj%GetInterpolationPoint(2_I4B) - 1.0_DFP) .LT. tol, &
          "indx 2 is 1")
END BLOCK

! Test 2: indx 3 and 4 are the internal points -1/3 and 1/3
BLOCK
  REAL(DFP) :: third
  third = 1.0_DFP / 3.0_DFP
  CALL OK(ABS(obj%GetInterpolationPoint(3_I4B) + third) .LT. tol, &
          "indx 3 is -1/3")
  CALL OK(ABS(obj%GetInterpolationPoint(4_I4B) - third) .LT. tol, &
          "indx 4 is 1/3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
