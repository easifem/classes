!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a material model from a toml file
!
! AbstractMaterialModel_ is abstract. The helper module below defines
! MockModel_, a concrete child whose ImportFromToml1 reads `name` and
! `value` from a toml table.
!
! ImportFromToml2 of AbstractMaterialModel_ (called through the generic
! ImportFromToml with tomlName and filename) reads the file, finds the
! table [model] and passes it to ImportFromToml1 of the child.
!
! The tests check that:
!
! - the file version sets the name and the value of the table,
! - the object is initiated after the import,
! - the table version (ImportFromToml1) gives the same result,
! - with printToml the table is printed ("toml config = ", then the
!   table) and the result is the same.

MODULE ImportFromToml_test_1_Helper
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: MockModel_

TYPE, EXTENDS(AbstractMaterialModel_) :: MockModel_
  REAL(DFP) :: val = 0.0_DFP
CONTAINS
  PROCEDURE, PASS(obj) :: ImportFromToml1 => mock_ImportFromToml1
  PROCEDURE, PASS(obj) :: GetDataSize => mock_GetDataSize
  PROCEDURE, PASS(obj) :: GetData => mock_GetData
  PROCEDURE, PASS(obj) :: SetData => mock_SetData
  PROCEDURE, PASS(obj) :: UpdateData => mock_UpdateData
END TYPE MockModel_

CONTAINS

! Read name and value from the table
SUBROUTINE mock_ImportFromToml1(obj, table)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  CHARACTER(:), ALLOCATABLE :: name

  CALL obj%DEALLOCATE()
  CALL toml_get(table, "name", name)
  CALL obj%SetName(name)
  CALL toml_get(table, "value", obj%val)
  CALL obj%SetIsInitiated(math%yes)
END SUBROUTINE mock_ImportFromToml1

FUNCTION mock_GetDataSize(obj) RESULT(ans)
  CLASS(MockModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 1
END FUNCTION mock_GetDataSize

SUBROUTINE mock_GetData(obj, DATA, tsize)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: DATA(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 1
  DATA(1) = obj%val
END SUBROUTINE mock_GetData

SUBROUTINE mock_SetData(obj, DATA)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: DATA(:)
  obj%val = DATA(1)
END SUBROUTINE mock_SetData

SUBROUTINE mock_UpdateData(obj, DATA, tsize)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: DATA(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 1
  DATA(1) = obj%val
END SUBROUTINE mock_UpdateData

END MODULE ImportFromToml_test_1_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ImportFromToml_test_1_Helper, ONLY: MockModel_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(MockModel_) :: obj
REAL(DFP) :: vals(1)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)

! Test 1: import from the file
BLOCK
  CALL obj%ImportFromToml(tomlName="model", filename=tomlFileName)
  CALL obj%GetData(DATA=vals, tsize=tsize)
  CALL OK(obj%GetName() .EQ. "water", "file: name")
  CALL OK(tsize .EQ. 1 .AND. ABS(vals(1) - 2.5_DFP) .LT. tol, &
          "file: value")
  CALL OK(obj%isInitiated(), "file: initiated")
END BLOCK

CALL obj%DEALLOCATE()

! Test 2: import from the table
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "model", node)
  CALL obj%ImportFromToml(table=node)
  CALL obj%GetData(DATA=vals, tsize=tsize)
  CALL OK(obj%GetName() .EQ. "water" .AND. obj%isInitiated() .AND. &
          ABS(vals(1) - 2.5_DFP) .LT. tol, "table: same result")
  node => NULL()
  DEALLOCATE (table)
END BLOCK

CALL obj%DEALLOCATE()

! Test 3: printToml prints the table and gives the same result
CALL obj%ImportFromToml(tomlName="model", filename=tomlFileName, &
                        printToml=math%yes)
CALL obj%GetData(DATA=vals, tsize=tsize)
CALL OK(obj%GetName() .EQ. "water" .AND. obj%isInitiated() .AND. &
        ABS(vals(1) - 2.5_DFP) .LT. tol, "printToml: same result")

CALL obj%DEALLOCATE()
END PROGRAM main
