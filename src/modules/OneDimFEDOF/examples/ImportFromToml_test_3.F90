!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import orders 1 to 4 from toml as a number or an array
!
! The tables test1 to test4 give the order as a number, and test5 to
! test8 as an array with one entry. The mesh has 3 cells, so order p has
! 4 + 3 (p - 1) DOFs. The same object reads all tables one after the
! other. Each import must reset the stored maximum values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/ImportFromToml_test_3.toml"
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: ii, order
CHARACTER(:), ALLOCATABLE :: tomlName

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(tomlName="domain", filename=filename)

DO ii = 1, 8
  order = MOD(ii - 1, 4) + 1
  tomlName = "test"//ToString(ii)
  CALL obj%ImportFromToml(tomlName=tomlName, filename=filename, mesh=dom)
  CALL OK(obj%GetTotalDOF() .EQ. 4 + 3 * (order - 1), &
          tomlName//": GetTotalDOF")
  CALL OK(obj%GetMaxTotalConnectivity() .EQ. order + 1, &
          tomlName//": GetMaxTotalConnectivity")
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. order + 1, &
          tomlName//": GetMaxTotalQuadraturePoints")
END DO

DEALLOCATE (tomlName)
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
