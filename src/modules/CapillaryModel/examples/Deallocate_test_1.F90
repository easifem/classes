!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a capillary model
!
! A Gardner model is imported from the table [gardner] of
! ImportFromToml_test_1.toml, then deallocated.
!
! The tests check that after Deallocate:
!
! - the name is empty,
! - GetTotalParameters is 0 and GetParameters returns tsize = 0,
! - the parameter values are zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(GardnerModel_) :: obj

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)
node => NULL()
CALL toml_get(table, "gardner", node)
CALL obj%ImportFromToml(table=node)

CALL obj%DEALLOCATE()

! Test 1: name and number of parameters
BLOCK
  CALL OK(LEN_TRIM(obj%name) .EQ. 0, "Deallocate: name is empty")
  CALL OK(obj%GetTotalParameters() .EQ. 0, &
          "Deallocate: GetTotalParameters is 0")
END BLOCK

! Test 2: no parameters are returned, the old values are zero
BLOCK
  REAL(DFP) :: params(4)
  INTEGER(I4B) :: tsize
  params = -1.0_DFP
  CALL obj%GetParameters(ans=params, tsize=tsize)
  CALL OK(tsize .EQ. 0, "Deallocate: GetParameters tsize is 0")
  CALL OK(ALL(obj%params(1:4) .EQ. 0.0_DFP), &
          "Deallocate: parameter values are zero")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
