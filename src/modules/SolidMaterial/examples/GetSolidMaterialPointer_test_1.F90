!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a pointer to a solid material in a vector
!
! GetSolidMaterialPointer returns obj(materialNo)%ptr.
!
! The tests check:
!
! - the result points to the same material as obj(materialNo)%ptr,
! - a change through the result is seen in obj,
! - the result is null for an entry that is null.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: GetSolidMaterialPointer
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SolidMaterialPointer_) :: obj(2)
CLASS(SolidMaterial_), POINTER :: mat

CALL e%SetQuietMode(math%yes)

ALLOCATE (obj(1)%ptr)
CALL obj(1)%ptr%Initiate(name="steel")

! Test 1: pointer to entry 1
BLOCK
  mat => GetSolidMaterialPointer(obj=obj, materialNo=1)
  CALL OK(ASSOCIATED(mat, obj(1)%ptr), &
          "GetSolidMaterialPointer: same target")
END BLOCK

! Test 2: a change through the pointer is seen in obj
BLOCK
  CALL mat%SetName("iron")
  CALL OK(HasLine(obj(1)%ptr, "name: iron"), &
          "GetSolidMaterialPointer: change seen in obj")
END BLOCK

! Test 3: null entry
BLOCK
  mat => GetSolidMaterialPointer(obj=obj, materialNo=2)
  CALL OK(.NOT. ASSOCIATED(mat), "GetSolidMaterialPointer: null entry")
END BLOCK

mat => NULL()
CALL obj(1)%ptr%DEALLOCATE()
DEALLOCATE (obj(1)%ptr)

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(amat, text) RESULT(ans)
  CLASS(SolidMaterial_), INTENT(INOUT) :: amat
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL amat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (line .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (iunit)
END FUNCTION HasLine

END PROGRAM main
