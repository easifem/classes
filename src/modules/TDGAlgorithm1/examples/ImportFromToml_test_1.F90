!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: ImportFromToml of TDGAlgorithm1_
!
! TDGAlgorithm1_ has no parameters to read. ImportFromToml finds the
! table and resets the object. The kernel then calls Initiate with the
! shape data of the time element.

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
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)

! Test 1: ImportFromToml resets an initiated object
BLOCK
  CALL obj%ImportFromToml(tomlName="timeIntegration", filename=filename)
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL OK(obj%name .EQ. "TDG1", "name = TDG1")
  CALL OK(.NOT. ALLOCATED(obj%mt), "mt not allocated")
END BLOCK

! Test 2: Initiate after ImportFromToml
BLOCK
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  CALL OK(obj%IsInitiated() .AND. obj%nrow .EQ. 2, "initiated")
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
