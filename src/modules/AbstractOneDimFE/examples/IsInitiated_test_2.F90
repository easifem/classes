!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Call the query methods on an INTENT(IN) element

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(OneDimLagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=ipopt%Equidistance, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)

! The element stores its interpolation points when it builds the shape data
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)

CALL CheckQueries(obj)

CALL obj%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                              CheckQueries
!----------------------------------------------------------------------------

SUBROUTINE CheckQueries(fe)
  CLASS(AbstractOneDimFE_), INTENT(IN) :: fe
  !! The element, which this routine can only read

  ! Test 1: IsInitiated
  BLOCK
    CALL OK(fe%IsInitiated(), "element is initiated")
  END BLOCK

  ! Test 2: GetQuadratureOrder
  BLOCK
    CALL OK(fe%GetQuadratureOrder() .EQ. 4_I4B, "quadrature order is 4")
  END BLOCK

  ! Test 3: GetQuadraturePoints
  BLOCK
    TYPE(QuadraturePoint_) :: quad0
    CALL fe%GetQuadraturePoints(quad=quad0)
    CALL OK(GetTotalQuadraturePoints(obj=quad0) .EQ. 3_I4B, "3 points")
  END BLOCK

  ! Test 4: GetInterpolationPoints
  BLOCK
    REAL(DFP) :: xij(3, 10)
    INTEGER(I4B) :: nrow, ncol
    xij = 0.0_DFP
    CALL fe%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
    CALL OK(ncol .EQ. 3_I4B, "ncol is 3")
    CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "point 1 is -1")
  END BLOCK
END SUBROUTINE CheckQueries

END PROGRAM main
