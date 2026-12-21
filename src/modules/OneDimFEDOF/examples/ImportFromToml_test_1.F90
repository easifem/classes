!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import a one dimensional domain and its FEDOF from toml
!
! The domain [0, 2] has 10 cells of order 1 with a Lagrange basis. The
! table gives scaleForQuadOrder = 2, so a cell has 2 Gauss-Legendre
! points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/ImportFromToml_test_1.toml"
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(tomlName="domain", filename=filename)
CALL obj%ImportFromToml(tomlName="fedof", filename=filename, mesh=dom, &
                        printToml=math%yes)

CALL OK(obj%IsInitiated(), "IsInitiated")
CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "GetCaseName")
CALL OK(obj%GetTotalDOF() .EQ. 11, "GetTotalDOF")
CALL OK(obj%GetCellOrder(globalElement=10) .EQ. 1, "GetCellOrder")
CALL OK(obj%GetMaxTotalConnectivity() .EQ. 2, "GetMaxTotalConnectivity")
CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 2, &
        "GetMaxTotalQuadraturePoints")

CALL obj%Display("obj: ")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
