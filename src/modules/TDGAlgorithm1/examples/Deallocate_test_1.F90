!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Deallocate of TDGAlgorithm1_
!
! Deallocate frees the coefficient arrays, resets the name, nrow and
! ncol, and marks the object as not initiated. The object can be
! initiated again afterwards.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
CALL obj%DEALLOCATE()

! Test 1: the object is reset
CALL Test1()

! Test 2: the coefficient arrays are not allocated
CALL Test2()

! Test 3: Deallocate of a deallocated object does nothing
CALL Test3()

! Test 4: the object can be initiated again with order 2
CALL Test4()

CALL obj%DEALLOCATE()

CONTAINS

! Test 1: the object is reset
SUBROUTINE Test1()
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL OK(obj%name .EQ. "TDG1", "name = TDG1")
  CALL OK(obj%nrow .EQ. 0, "nrow = 0")
  CALL OK(obj%ncol .EQ. 0, "ncol = 0")
END SUBROUTINE Test1

! Test 2: the coefficient arrays are not allocated
SUBROUTINE Test2()
  LOGICAL(LGT) :: isAlloc(16)

  isAlloc = [ALLOCATED(obj%dis), ALLOCATED(obj%vel), &
             ALLOCATED(obj%initialGuess), ALLOCATED(obj%dis_zero), &
             ALLOCATED(obj%vel_zero), ALLOCATED(obj%initialGuess_zero), &
             ALLOCATED(obj%mt), ALLOCATED(obj%kt), &
             ALLOCATED(obj%rhs_m_u1), ALLOCATED(obj%rhs_m_v1), &
             ALLOCATED(obj%rhs_k_u1), ALLOCATED(obj%rhs_k_v1), &
             ALLOCATED(obj%rhs_m_u1_zero), ALLOCATED(obj%rhs_m_v1_zero), &
             ALLOCATED(obj%rhs_k_u1_zero), ALLOCATED(obj%rhs_k_v1_zero)]
  CALL OK(COUNT(isAlloc) .EQ. 0, "no coefficient array is allocated")
END SUBROUTINE Test2

! Test 3: Deallocate of a deallocated object does nothing
SUBROUTINE Test3()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "second Deallocate")
END SUBROUTINE Test3

! Test 4: the object can be initiated again with order 2
SUBROUTINE Test4()
  CALL GetTimeShapeData(2_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%IsInitiated() .AND. obj%nrow .EQ. 3, "initiated again")
  CALL OK(SIZE(obj%dis) .EQ. 5, "dis has nrow + 2 entries")
END SUBROUTINE Test4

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
