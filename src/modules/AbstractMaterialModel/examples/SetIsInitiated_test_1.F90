!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the initiation status of a material model
!
! AbstractMaterialModel_ is abstract. The helper module below defines
! MockModel_, a concrete child that stores one real value.
!
! The tests check that:
!
! - a new object is not initiated,
! - SetIsInitiated(.TRUE.) makes isInitiated return true,
! - SetIsInitiated(.FALSE.) makes isInitiated return false again.

MODULE SetIsInitiated_test_1_Helper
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

END MODULE SetIsInitiated_test_1_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SetIsInitiated_test_1_Helper, ONLY: MockModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MockModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%isInitiated(), "new object is not initiated")
END BLOCK

! Test 2: SetIsInitiated(.TRUE.)
BLOCK
  CALL obj%SetIsInitiated(math%yes)
  CALL OK(obj%isInitiated(), "SetIsInitiated true")
END BLOCK

! Test 3: SetIsInitiated(.FALSE.)
BLOCK
  CALL obj%SetIsInitiated(math%no)
  CALL OK(.NOT. obj%isInitiated(), "SetIsInitiated false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
