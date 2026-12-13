!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name of a material
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! SetName changes only the name. Display shows it.
!
! The tests check that the new name is displayed and that the
! properties stay.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")
CALL obj%AddMaterial(name="density")

! Test 1: new name is displayed
BLOCK
  CALL obj%SetName("concrete")
  CALL OK(HasLine(obj, "name: concrete"), "SetName: new name")
END BLOCK

! Test 2: properties stay
BLOCK
  CALL OK(obj%IsMaterialPresent("density"), "SetName: properties stay")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  CLASS(AbstractMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (line .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (iunit)
END FUNCTION HasLine

END PROGRAM main
