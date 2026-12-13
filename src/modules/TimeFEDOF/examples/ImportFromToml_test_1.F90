!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a time FEDOF from a toml file
!
! The file toml/ImportFromToml_test_1.toml has two tables:
!
!- [time]: order 2 Lagrange, scaleForQuadOrder = 3,
!- [time2]: order 1 hierarchical, scaleForQuadOrder not given
!  (default 2).
!
! ImportFromToml(tomlName, filename) reads the table and calls
! ImportFromToml(table).

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/ImportFromToml_test_1.toml"
TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe

CALL e%SetQuietMode(math%yes)

! Test 1: order 2 Lagrange element
BLOCK
  CALL obj%ImportFromToml(tomlName="time", filename=filename)
  CALL OK(obj%IsInitiated(), "time: IsInitiated")
  CALL OK(obj%GetCellOrder() .EQ. 2, "time: GetCellOrder")
  CALL OK(obj%GetTotalDOF() .EQ. 3, "time: GetTotalDOF")
  CALL OK(obj%IsLagrange(), "time: IsLagrange")
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "time: GetCaseName")
  fe => obj%GetFEPointer()
  CALL OK(ASSOCIATED(fe), "time: FE associated")
  CALL OK(fe%GetOrder() .EQ. 2, "time: FE order")
  fe => NULL()
END BLOCK

! Test 2: scaleForQuadOrder = 3 gives quadrature order 6,
! Gauss-Legendre needs 4 points for it
BLOCK
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, &
          "time: GetMaxTotalQuadraturePoints")
END BLOCK

! Test 3: order 1 hierarchical element replaces the first one
BLOCK
  CALL obj%ImportFromToml(tomlName="time2", filename=filename)
  CALL OK(obj%GetCellOrder() .EQ. 1, "time2: GetCellOrder")
  CALL OK(obj%GetTotalDOF() .EQ. 2, "time2: GetTotalDOF")
  CALL OK(.NOT. obj%IsLagrange(), "time2: IsLagrange")
  CALL OK(obj%GetCaseName() .EQ. "H1HIER", "time2: GetCaseName")
END BLOCK

! Test 4: default scaleForQuadOrder = 2 gives quadrature order 2,
! Gauss-Legendre needs 2 points for it
BLOCK
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 2, &
          "time2: GetMaxTotalQuadraturePoints")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
