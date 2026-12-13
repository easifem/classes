!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the module dir from the module name with ReadModuleDir
!
! ReadModuleDir needs only moduleName, so the test sets moduleName
! directly and does not open a file.
!
! The tests check that:
!
! - `Foo_Class` gives `Foo`, and `Bar_Methods` gives `Bar`,
! - a name without an underscore, `BazUtility`, is kept as it is,
! - an empty moduleName leaves moduleDir unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FortranModuleFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: names with a suffix after an underscore
BLOCK
  obj%moduleName = "Foo_Class"
  CALL obj%ReadModuleDir()
  CALL OK(obj%moduleDir%chars() .EQ. "Foo", "Foo_Class gives Foo")

  obj%moduleName = "Bar_Methods"
  CALL obj%ReadModuleDir()
  CALL OK(obj%moduleDir%chars() .EQ. "Bar", "Bar_Methods gives Bar")
END BLOCK

! Test 2: name without an underscore
BLOCK
  obj%moduleName = "BazUtility"
  CALL obj%ReadModuleDir()
  CALL OK(obj%moduleDir%chars() .EQ. "BazUtility", &
          "BazUtility is kept as it is")
END BLOCK

! Test 3: empty moduleName
BLOCK
  obj%moduleName = ""
  CALL obj%ReadModuleDir()
  CALL OK(obj%moduleDir%chars() .EQ. "BazUtility", &
          "empty moduleName leaves moduleDir unchanged")
END BLOCK

END PROGRAM main
