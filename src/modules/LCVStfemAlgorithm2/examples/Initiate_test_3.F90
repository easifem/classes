!> author: Shion Shimizu
! date: 2026-12-19
! summary: Initiate of LCVStfemAlgorithm2_ with wrong input
!
! In a debug build Initiate raises one error and leaves the object not
! initiated if:
!
!- alpha is not in [0, 1]
!- alpha is not 1 and fe is absent; fe is needed to integrate the time
!  shape functions up to the quadrature points
!
! A release build does not check the input, so no error is raised.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL GetTimeShapeData(2_I4B, fe, elemsd, facetElemsd)

! Test 1: alpha = 1.5 is not in [0, 1]
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                  alpha=1.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "alpha = 1.5: one error in debug")
#ifdef DEBUG_VER
CALL OK(.NOT. obj%IsInitiated(), "alpha = 1.5: not initiated")
#endif

! Test 2: alpha = -0.1 is not in [0, 1]
CALL obj%DEALLOCATE()
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                  alpha=-0.1_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "alpha = -0.1: one error in debug")
#ifdef DEBUG_VER
CALL OK(.NOT. obj%IsInitiated(), "alpha = -0.1: not initiated")
#endif

! Test 3: alpha = 0.5 without fe
CALL obj%DEALLOCATE()
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                  alpha=0.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "no fe: one error in debug")
#ifdef DEBUG_VER
CALL OK(.NOT. obj%IsInitiated(), "no fe: not initiated")
#endif

! Test 4: a valid call after the errors initiates the object
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                  alpha=0.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 0, "valid call: no error")
CALL OK(obj%IsInitiated(), "valid call: initiated")

CALL e%SetStopOnError(math%yes)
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
