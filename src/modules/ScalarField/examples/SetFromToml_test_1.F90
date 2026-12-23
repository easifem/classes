!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the values of a scalar field from a toml table
!
! SetFromToml(table) reads the keys isUserFunction, nodalValueType and
! value of the table. With nodalValueType = "Constant" it sets every
! entry to value; the default of value is 0. The case of
! nodalValueType does not matter.
!
! The input is SetFromToml_test_1.toml: order 1 Lagrange on
! square_3x2.h5 (six DOFs) and three tables of values.
!
! The tests check that:
!
! - [constValue] sets all entries to 3.5,
! - [defaultValue] has no value key, so all entries become 0,
! - [explicitFalse] (isUserFunction = false, lower case "constant")
!   sets all entries to -2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "SetFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
REAL(DFP) :: found(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: constant value
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  node => NULL()
  CALL toml_get(table, "constValue", node)
  CALL u%SetFromToml(table=node)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 6, "tsize")
  CALL OK(ALL(ABS(found - 3.5_DFP) .LT. tol), "constant value")
END BLOCK

! Test 2: no value key, the default is 0
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  node => NULL()
  CALL toml_get(table, "defaultValue", node)
  CALL u%SetFromToml(table=node)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found) .LT. tol), "default value 0")
END BLOCK

! Test 3: isUserFunction = false, lower case nodalValueType
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  node => NULL()
  CALL toml_get(table, "explicitFalse", node)
  CALL u%SetFromToml(table=node)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found + 2.0_DFP) .LT. tol), "isUserFunction = false")
END BLOCK

node => NULL()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
node => NULL()
DEALLOCATE (table)
END PROGRAM main
