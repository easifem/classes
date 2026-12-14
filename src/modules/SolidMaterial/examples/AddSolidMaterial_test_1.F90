!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add solid materials to a vector of pointers
!
! AddSolidMaterial creates obj(materialNo)%ptr with
! SolidMaterialFactory when materialName is given. The factory accepts
! "solid" and "solidMaterial", in any case. The new material is not
! initiated.
!
! The tests check:
!
! - only entry materialNo is associated,
! - the new entry is a SolidMaterial_ and is not initiated,
! - the name is not case sensitive.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: AddSolidMaterial
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tMaterials = 3
TYPE(SolidMaterialPointer_) :: obj(tMaterials)

CALL e%SetQuietMode(math%yes)

! Test 1: add material 2 by name
BLOCK
  LOGICAL :: isok
  CALL AddSolidMaterial(obj=obj, tMaterials=tMaterials, materialNo=2, &
                        materialName="solidMaterial")
  CALL OK(ASSOCIATED(obj(2)%ptr), "AddSolidMaterial: entry 2 associated")
  CALL OK(.NOT. ASSOCIATED(obj(1)%ptr) .AND. &
          .NOT. ASSOCIATED(obj(3)%ptr), &
          "AddSolidMaterial: other entries null")
  isok = .FALSE.
  SELECT TYPE (p => obj(2)%ptr)
  TYPE IS (SolidMaterial_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "AddSolidMaterial: entry is SolidMaterial_")
  CALL OK(HasLine(obj(2)%ptr, "isInitiated: FALSE"), &
          "AddSolidMaterial: entry not initiated")
END BLOCK

! Test 2: the name is not case sensitive
BLOCK
  CALL AddSolidMaterial(obj=obj, tMaterials=tMaterials, materialNo=3, &
                        materialName="Solid")
  CALL OK(ASSOCIATED(obj(3)%ptr), "AddSolidMaterial: name 'Solid'")
END BLOCK

CALL FreePointers(obj)

CONTAINS

! Deallocates the materials created by AddSolidMaterial
SUBROUTINE FreePointers(pvec)
  TYPE(SolidMaterialPointer_), INTENT(INOUT) :: pvec(:)
  INTEGER(I4B) :: jj

  DO jj = 1, SIZE(pvec)
    IF (ASSOCIATED(pvec(jj)%ptr)) THEN
      CALL pvec(jj)%ptr%DEALLOCATE()
      DEALLOCATE (pvec(jj)%ptr)
    END IF
  END DO
END SUBROUTINE FreePointers

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  CLASS(SolidMaterial_), INTENT(INOUT) :: mat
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
