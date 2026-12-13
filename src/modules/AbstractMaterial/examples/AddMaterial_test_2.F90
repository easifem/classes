!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add many material properties from a String array
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! AddMaterial(name(:)) adds every name of a String array
! (obj_AddMaterial2). The storage starts with 20 slots, so 25 names
! make it grow.
!
! The tests check that all 25 names are present, and that the
! UserFunction_ of the first name keeps its name after the growth.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

INTEGER(I4B), PARAMETER :: nprop = 25
TYPE(TestMaterial_) :: obj
TYPE(String) :: names(nprop)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")

DO ii = 1, nprop
  names(ii) = "prop"//PropTag(ii)
END DO

! Test 1: first name gets a UserFunction_ name before the growth
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  CALL obj%AddMaterial(name=names(1:1))
  ptr => obj%GetMaterialPointer("prop01")
  CALL ptr%SetName("first")
  CALL OK(obj%IsMaterialPresent("prop01"), "AddMaterial2: one name")
END BLOCK

! Test 2: the other 24 names, more than the 20 initial slots
BLOCK
  LOGICAL(LGT) :: allPresent
  CALL obj%AddMaterial(name=names(2:nprop))
  allPresent = .TRUE.
  DO ii = 1, nprop
    allPresent = allPresent .AND. obj%IsMaterialPresent(names(ii)%chars())
  END DO
  CALL OK(allPresent, "AddMaterial2: all 25 names present")
END BLOCK

! Test 3: the first UserFunction_ survives the growth
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  ptr => obj%GetMaterialPointer("prop01")
  CALL OK(ptr%GetName() .EQ. "first", "AddMaterial2: first target kept")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns idx as a two-digit text, e.g. 01
FUNCTION PropTag(idx) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: idx
  CHARACTER(2) :: ans
  WRITE (ans, "(I2.2)") idx
END FUNCTION PropTag

END PROGRAM main
