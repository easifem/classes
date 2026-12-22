!> author: Shion Shimizu
! date: 2026-12-22
! summary: isActive is false when the catalyst table does not give it
!
! case5 of ImportFromToml_test_1.toml gives scripts and frequency, but
! not isActive. Catalyst is then not requested: isActive is false, and
! ImportFromToml raises no error and no warning. It still reads the
! other options. The results do not depend on USE_CATALYST.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./ImportFromToml_test_1.toml"
TYPE(CatalystAdaptor_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: nerr, nwarn

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL GetValue(table=table, filename=tomlFile)

node => NULL()
CALL toml_get(table, "case5", node)
nerr = e%GetCounter(EXCEPTION_ERROR)
nwarn = e%GetCounter(EXCEPTION_WARNING)
CALL obj%ImportFromToml(table=node)
node => NULL()

! Test 1: catalyst is not requested
CALL OK(.NOT. obj%isActive, "case5: isActive is false by default")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "case5: no error")
CALL OK(e%GetCounter(EXCEPTION_WARNING) .EQ. nwarn, "case5: no warning")

! Test 2: the other options are read
CALL OK(SIZE(obj%scripts) .EQ. 1, "case5: number of scripts")
CALL OK(obj%scripts(1)%chars() .EQ. "./a.py", "case5: scripts(1)")
CALL OK(obj%frequency .EQ. 2, "case5: frequency")

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
