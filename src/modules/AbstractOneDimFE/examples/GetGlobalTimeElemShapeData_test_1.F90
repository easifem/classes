!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shape data of the time element [0, 2]

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, geoelemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetGlobalTimeElemShapeData(elemsd=elemsd, &
       times=[0.0_DFP, 2.0_DFP], geoelemsd=geoelemsd, quad=quad)

! Test 1: sizes
BLOCK
  CALL OK(elemsd%nns .EQ. 3_I4B, "elemsd has 3 functions")
  CALL OK(geoelemsd%nns .EQ. 2_I4B, "geometry is linear")
  CALL OK(elemsd%nips .EQ. 3_I4B, "3 quadrature points")
END BLOCK

! Test 2: Jacobian and length of the time element
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ALL(ABS(elemsd%js(1:nips) - 1.0_DFP) .LT. tol), "js is 1")
  CALL OK(ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) - 2.0_DFP) &
          .LT. tol, "length is 2")
END BLOCK

! Test 3: the time points are the mapped quadrature points
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ALL(ABS(elemsd%coord(1, 1:nips) - &
                  (quad%points(1, 1:nips) + 1.0_DFP)) .LT. tol), &
          "t = xi + 1")
END BLOCK

! Test 4: the order of the element is kept
BLOCK
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is still 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
