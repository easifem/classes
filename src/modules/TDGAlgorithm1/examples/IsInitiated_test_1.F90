!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: IsInitiated of TDGAlgorithm1_
!
! IsInitiated is false for a new object, true after Initiate, and false
! again after DEALLOCATE or ImportFromToml. Both of these reset the
! object.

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

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object")
END BLOCK

! Test 2: Initiate, then DEALLOCATE
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%IsInitiated(), "after Initiate")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "after DEALLOCATE")
END BLOCK

! Test 3: Initiate, then ImportFromToml
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL obj%ImportFromToml(tomlName="timeIntegration", filename=filename)
  CALL OK(.NOT. obj%IsInitiated(), "after ImportFromToml")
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
