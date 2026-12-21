!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import cells of different order from toml
!
! The key order of the table is an array with the order of each cell.
! The domain has 4 cells of the orders 3, 1, 2 and 4, so there are
! 5 vertex DOFs and 2 + 0 + 1 + 3 cell DOFs.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/ImportFromToml_test_2.toml"
INTEGER(I4B), PARAMETER :: order(4) = [3, 1, 2, 4]
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: iel

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(tomlName="domain", filename=filename)
CALL obj%ImportFromToml(tomlName="fedof", filename=filename, mesh=dom)

CALL OK(obj%GetCaseName() .EQ. "H1HIER", "GetCaseName")
CALL OK(obj%GetTotalDOF() .EQ. 11, "GetTotalDOF")
DO iel = 1, 4
  CALL OK(obj%GetCellOrder(globalElement=iel) .EQ. order(iel), &
          "cell "//ToString(iel)//": order")
  CALL OK(obj%GetTotalCellDOF(globalElement=iel) .EQ. order(iel) - 1, &
          "cell "//ToString(iel)//": cell DOFs")
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
