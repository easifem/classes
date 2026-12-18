!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: MakeZeros of TDGAlgorithm1_
!
! MakeZeros sets each zero flag to true where the matching coefficient
! is zero, and to false elsewhere. It does not change the coefficients.
!
! The test initiates the object with a linear time element on [0, 1].
! Then dis = [0, 0, 0, 1], initialGuess = [1, 0, 0, 0] and
! rhs_m_v1 = [0, 0]. It changes some
! coefficients by hand and calls MakeZeros again.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)

! Test 1: flags after Initiate
BLOCK
  CALL OK(ALL(obj%dis_zero .EQV. [.TRUE., .TRUE., .TRUE., .FALSE.]), &
          "after Initiate: dis_zero")
  CALL OK(ALL(obj%rhs_m_v1_zero), "after Initiate: rhs_m_v1_zero")
  CALL OK(ALL(obj%rhs_m_u1_zero .EQV. [.FALSE., .TRUE.]), &
          "after Initiate: rhs_m_u1_zero")
END BLOCK

! Test 2: flags follow coefficients changed by hand
BLOCK
  obj%dis(1) = 1.0_DFP
  obj%dis(4) = 0.0_DFP
  obj%rhs_m_v1(2) = -2.0_DFP
  obj%initialGuess(3) = 0.5_DFP
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%dis_zero .EQV. [.FALSE., .TRUE., .TRUE., .TRUE.]), &
          "after change: dis_zero")
  CALL OK(ALL(obj%rhs_m_v1_zero .EQV. [.TRUE., .FALSE.]), &
          "after change: rhs_m_v1_zero")
  CALL OK(ALL(obj%initialGuess_zero .EQV. &
              [.FALSE., .TRUE., .FALSE., .TRUE.]), &
          "after change: initialGuess_zero")
END BLOCK

! Test 3: MakeZeros does not change the coefficients
BLOCK
  CALL OK(ALL(ABS(obj%dis - [1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]) &
              .LT. tol), "coefficients unchanged: dis")
  CALL OK(ALL(ABS(obj%rhs_m_v1 - [0.0_DFP, -2.0_DFP]) .LT. tol), &
          "coefficients unchanged: rhs_m_v1")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Shape data of a Lagrange time element on times and of its facets
SUBROUTINE GetTimeShapeData(order, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(OneDimLagrangeFE_) :: fe
  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
  CALL fe%DEALLOCATE()
END SUBROUTINE GetTimeShapeData

END PROGRAM main
