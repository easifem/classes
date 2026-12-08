!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: ImportFromToml of TDGAlgorithm2_
!
! ImportFromToml reads methodName and sets alpha. The first letter of
! methodName selects the method and is stored as the name:
!
!- "UV" (default): alpha = 1
!- "V": alpha = 0
!- "LCV": alpha from the key alpha of the sub table named after
!  methodName, default 1
!
! The kernel then calls Initiate, which uses the stored alpha.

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

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)

! Test 1: methodName = "UV"
BLOCK
  CALL obj%ImportFromToml(tomlName="uv", filename=filename)
  CALL OK(obj%name .EQ. "U", "uv: name = U")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "uv: alpha = 1")
  CALL OK(.NOT. obj%IsInitiated(), "uv: not initiated")
END BLOCK

! Test 2: methodName = "V"
BLOCK
  CALL obj%ImportFromToml(tomlName="v", filename=filename)
  CALL OK(obj%name .EQ. "V", "v: name = V")
  CALL OK(ABS(obj%alpha) .LT. tol, "v: alpha = 0")
END BLOCK

! Test 3: methodName = "LCV" with alpha in the sub table LCV
BLOCK
  CALL obj%ImportFromToml(tomlName="lcv", filename=filename)
  CALL OK(obj%name .EQ. "L", "lcv: name = L")
  CALL OK(ABS(obj%alpha - 0.25_DFP) .LT. tol, "lcv: alpha = 0.25")
END BLOCK

! Test 4: methodName = "LCV" without the sub table gives alpha = 1
BLOCK
  CALL obj%ImportFromToml(tomlName="lcvDefault", filename=filename)
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "lcvDefault: alpha = 1")
END BLOCK

! Test 5: no methodName gives "UV"
BLOCK
  CALL obj%ImportFromToml(tomlName="empty", filename=filename)
  CALL OK(obj%name .EQ. "U", "empty: name = U")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "empty: alpha = 1")
END BLOCK

! Test 6: Initiate uses the imported alpha
BLOCK
  CALL obj%ImportFromToml(tomlName="lcv", filename=filename)
  CALL GetTimeShapeData(1_I4B, fe, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
  CALL OK(obj%IsInitiated(), "lcv: initiated")
  CALL OK(ABS(obj%alpha - 0.25_DFP) .LT. tol, "lcv: Initiate keeps alpha")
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
