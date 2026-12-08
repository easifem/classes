!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Deallocate of TDGAlgorithm2_
!
! Deallocate frees the coefficient arrays. It resets alpha to 1, the
! name to "TDG2", nrow and ncol to zero, and marks the object as not
! initiated. Calling it twice is safe.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm2_Class, ONLY: TDGAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                  alpha=0.5_DFP)
CALL obj%DEALLOCATE()

! Test 1: the object is reset
CALL Test1()

! Test 2: the coefficient arrays are not allocated
CALL Test2()

! Test 3: the object can be initiated again
CALL Test3()

! Test 4: Deallocate of a deallocated object
CALL obj%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%IsInitiated(), "second Deallocate")

CALL obj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Test 1: the object is reset
SUBROUTINE Test1()
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL OK(obj%name .EQ. "TDG2", "name = TDG2")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "alpha = 1")
  CALL OK(obj%nrow .EQ. 0, "nrow = 0")
  CALL OK(obj%ncol .EQ. 0, "ncol = 0")
END SUBROUTINE Test1

! Test 2: the coefficient arrays are not allocated
SUBROUTINE Test2()
  LOGICAL(LGT) :: isAlloc(14)

  isAlloc = [ALLOCATED(obj%dis), ALLOCATED(obj%vel), ALLOCATED(obj%acc), &
             ALLOCATED(obj%jumpDis), ALLOCATED(obj%jumpVel), &
             ALLOCATED(obj%initialGuess), ALLOCATED(obj%dis_zero), &
             ALLOCATED(obj%mt), ALLOCATED(obj%ct), ALLOCATED(obj%kt), &
             ALLOCATED(obj%bt), ALLOCATED(obj%at), &
             ALLOCATED(obj%rhs_k_u1), ALLOCATED(obj%rhs_k_u1_zero)]
  CALL OK(COUNT(isAlloc) .EQ. 0, "no coefficient array is allocated")
END SUBROUTINE Test2

! Test 3: the object can be initiated again
SUBROUTINE Test3()
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
  CALL OK(obj%IsInitiated() .AND. obj%nrow .EQ. 2, "initiated again")
  CALL OK(ABS(obj%dis(1) - 1.0_DFP) .LT. tol, "dis(1) = 1")
END SUBROUTINE Test3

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
