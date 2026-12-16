!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Call the getters on an object that is INTENT(IN)

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=2_I4B, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! Test 1: the getters take an INTENT(IN) object
BLOCK
  CALL CheckGetters(obj)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE CheckGetters(opt)
  TYPE(OneDimBasisOpt_), INTENT(IN) :: opt

  TYPE(QuadraturePoint_) :: quad0
  REAL(DFP) :: xij(1, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL opt%GetQuadraturePoints(quad=quad0)
  CALL OK(ANY(ABS(quad0%points(1, 1:3)) .LT. tol), &
          "GetQuadraturePoints: 3 points with one at 0")

  CALL OK(opt%GetQuadratureOrder() .EQ. 4_I4B, "GetQuadratureOrder")

  CALL OK(ABS(opt%GetInterpolationPoint(1_I4B) + 1.0_DFP) .LT. tol, &
          "GetInterpolationPoint")

  CALL opt%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1_I4B .AND. ncol .EQ. 3_I4B, &
          "GetInterpolationPoints")
END SUBROUTINE CheckGetters

END PROGRAM main
