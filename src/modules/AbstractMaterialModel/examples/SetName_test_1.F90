!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the name of a material model
!
! AbstractMaterialModel_ is abstract. The helper module below defines
! MockModel_, a concrete child that stores one real value.
!
! The tests check that:
!
! - GetName returns the name given to SetName,
! - a shorter name replaces a longer one,
! - an empty name gives an empty string,
! - a name of the maximum size (TypeMaterialModelOpt%maxNameSize) is kept.

MODULE SetName_test_1_Helper
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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

SUBROUTINE mock_ImportFromToml1(obj, table)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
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

END MODULE SetName_test_1_Helper

PROGRAM main
USE AbstractMaterialModel_Class, ONLY: TypeMaterialModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SetName_test_1_Helper, ONLY: MockModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MockModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetName returns the name given to SetName
BLOCK
  CALL obj%SetName("water")
  CALL OK(obj%GetName() .EQ. "water" .AND. LEN(obj%GetName()) .EQ. 5, &
          "GetName returns water")
END BLOCK

! Test 2: a shorter name replaces a longer one
BLOCK
  CALL obj%SetName("xy")
  CALL OK(obj%GetName() .EQ. "xy" .AND. LEN(obj%GetName()) .EQ. 2, &
          "shorter name replaces longer one")
END BLOCK

! Test 3: an empty name gives an empty string
BLOCK
  CALL obj%SetName("")
  CALL OK(LEN(obj%GetName()) .EQ. 0, "empty name")
END BLOCK

! Test 4: a name of the maximum size is kept
BLOCK
  CHARACTER(TypeMaterialModelOpt%maxNameSize) :: longName
  longName = REPEAT("a", TypeMaterialModelOpt%maxNameSize)
  CALL obj%SetName(longName)
  CALL OK(obj%GetName() .EQ. longName .AND. &
          LEN(obj%GetName()) .EQ. TypeMaterialModelOpt%maxNameSize, &
          "name of maximum size")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
