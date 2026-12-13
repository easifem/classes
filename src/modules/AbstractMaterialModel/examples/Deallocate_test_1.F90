!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a material model
!
! AbstractMaterialModel_ is abstract. The helper module below defines
! MockModel_, a concrete child that stores one real value.
! Deallocate is called both as a type-bound procedure and through the
! generic AbstractMaterialModelDeallocate.
!
! The tests check that:
!
! - after Deallocate the object is not initiated,
! - after Deallocate GetName returns an empty string,
! - the generic AbstractMaterialModelDeallocate does the same.

MODULE Deallocate_test_1_Helper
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

END MODULE Deallocate_test_1_Helper

PROGRAM main
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModelDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_1_Helper, ONLY: MockModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MockModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: type-bound Deallocate resets status and name
BLOCK
  CALL obj%SetName("water")
  CALL obj%SetIsInitiated(math%yes)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), "Deallocate: not initiated")
  CALL OK(LEN(obj%GetName()) .EQ. 0, "Deallocate: name is empty")
END BLOCK

! Test 2: the generic AbstractMaterialModelDeallocate
BLOCK
  CALL obj%SetName("oil")
  CALL obj%SetIsInitiated(math%yes)
  CALL AbstractMaterialModelDeallocate(obj)
  CALL OK(.NOT. obj%isInitiated() .AND. LEN(obj%GetName()) .EQ. 0, &
          "AbstractMaterialModelDeallocate: status and name reset")
END BLOCK

END PROGRAM main
