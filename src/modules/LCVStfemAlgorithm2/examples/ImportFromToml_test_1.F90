!> author: Shion Shimizu
! date: 2026-12-19
! summary: ImportFromToml of LCVStfemAlgorithm2_
!
! ImportFromToml reads scalingOpt (default "M") and alpha (default 1)
! from a table. The kernel then calls Initiate, which uses the stored
! values. In a debug build an alpha outside [0, 1] raises one error and
! alpha is then 1.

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

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! Test 1: scalingOpt and alpha given
CALL obj%ImportFromToml(tomlName="lcv", filename=filename)
CALL OK(obj%scalingOpt .EQ. "K", "lcv: scalingOpt = K")
CALL OK(ABS(obj%alpha - 0.25_DFP) .LT. tol, "lcv: alpha = 0.25")
CALL OK(.NOT. obj%IsInitiated(), "lcv: not initiated")

! Test 2: Initiate uses the imported values
CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
CALL OK(obj%IsInitiated(), "lcv: initiated")
CALL OK(ABS(obj%alpha - 0.25_DFP) .LT. tol, "lcv: Initiate keeps alpha")
CALL OK(obj%scalingOpt .EQ. "K", "lcv: Initiate keeps scalingOpt")

! Test 3: empty table gives the defaults
CALL obj%ImportFromToml(tomlName="default", filename=filename)
CALL OK(obj%scalingOpt .EQ. "M", "default: scalingOpt = M")
CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "default: alpha = 1")
CALL OK(.NOT. obj%IsInitiated(), "default: import resets the object")

! Test 4: alpha = 2 is not in [0, 1]
#ifdef DEBUG_VER
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ImportFromToml(tomlName="wrong", filename=filename)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "wrong: one error")
CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "wrong: alpha = 1")
CALL e%SetStopOnError(math%yes)
#else
nerr = 0
CALL OK(nerr .EQ. 0, "wrong: not checked in release")
#endif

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
