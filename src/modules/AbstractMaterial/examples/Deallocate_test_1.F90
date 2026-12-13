!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a material
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
!
! The tests check that, after Deallocate:
!
! - Display shows isInitiated FALSE,
! - no property is present,
! - the object can be initiated and filled again.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialDeallocate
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

! Test 1: type-bound Deallocate
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(HasLine(obj, "isInitiated: FALSE"), &
          "Deallocate: isInitiated FALSE")
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "Deallocate: no property")
END BLOCK

! Test 2: initiate again, then the generic AbstractMaterialDeallocate
BLOCK
  CALL AbstractMaterialInitiate(obj, name="iron")
  CALL obj%AddMaterial(name="density")
  CALL OK(obj%IsMaterialPresent("density"), "Deallocate: reuse object")
  CALL AbstractMaterialDeallocate(obj)
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "AbstractMaterialDeallocate: no property")
END BLOCK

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
