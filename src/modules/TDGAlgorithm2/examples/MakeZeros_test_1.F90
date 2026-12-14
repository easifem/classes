!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: MakeZeros of TDGAlgorithm2_
!
! MakeZeros sets each zero flag where the matching coefficient is zero
! within a relative tolerance of 1.0E-12.
!
!- In dis, vel, acc, jumpDis, jumpVel and initialGuess the first three
!  entries are compared with 1. The other entries are compared with the
!  largest of them.
!- The rhs arrays are compared with their largest entry.
!
! The object is initiated with an order 1 Lagrange element in time, then
! the coefficients are set by hand and MakeZeros is called.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)

! Test 1: head entries are compared with 1, tail with its largest entry
BLOCK
  obj%dis = [1.0E-13_DFP, 0.5_DFP, 0.0_DFP, 1.0_DFP, 1.0E-13_DFP]
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%dis_zero .EQV. [.TRUE., .FALSE., .TRUE., .FALSE., &
                                  .TRUE.]), "dis_zero, mixed sizes")
END BLOCK

! Test 2: a small tail is not zero when all tail entries are small
BLOCK
  obj%dis = [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0E-13_DFP, 2.0E-13_DFP]
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%dis_zero(1:3)), "dis_zero(1:3), zero head")
  CALL OK(.NOT. ANY(obj%dis_zero(4:5)), &
          "dis_zero(4:5), small tail is not zero")
END BLOCK

! Test 3: a tail of zeros is zero
BLOCK
  obj%vel = 0.0_DFP
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%vel_zero), "vel_zero, all zero")
END BLOCK

! Test 4: rhs arrays are compared with their largest entry
BLOCK
  obj%rhs_k_u1 = [1.0_DFP, 1.0E-14_DFP]
  obj%rhs_m_v1 = [1.0E-14_DFP, 2.0E-14_DFP]
  CALL obj%MakeZeros()
  CALL OK(ALL(obj%rhs_k_u1_zero .EQV. [.FALSE., .TRUE.]), &
          "rhs_k_u1_zero")
  CALL OK(.NOT. ANY(obj%rhs_m_v1_zero), "rhs_m_v1_zero, small entries")
END BLOCK

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Lagrange time element on times, its shape data and facet shape data
SUBROUTINE GetTimeShapeData(order, fe, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: fe
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%DEALLOCATE()
  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData

END PROGRAM main
