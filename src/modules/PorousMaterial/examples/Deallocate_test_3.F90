!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a porous material
!
! DEALLOCATE (obj_Deallocate) resets the data of AbstractMaterial_. It
! also deallocates the stress-strain model and the capillary model, if
! they are associated, and nullifies their pointers.
!
! The tests check that after DEALLOCATE:
!
! - both model pointers are null,
! - the material is no longer initiated,
! - the material can be initiated again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PorousMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="sand", &
                  stressStrainModel="LinearPoroElasticModel", &
                  capillaryModel="Gardner")
CALL obj%DEALLOCATE()

! Test 1: model pointers are null
BLOCK
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Deallocate: stressStrainModel null")
  CALL OK(.NOT. ASSOCIATED(obj%GetCapillaryModelPointer()), &
          "Deallocate: capillaryModel null")
END BLOCK

! Test 2: material is not initiated
BLOCK
  CALL OK(HasLine(obj, "isInitiated: FALSE"), &
          "Deallocate: not initiated")
END BLOCK

! Test 3: initiate again
BLOCK
  CALL obj%Initiate(name="clay", capillaryModel="Gardner")
  CALL OK(obj%IsCapillaryModelAssociated(), &
          "Deallocate: initiate again")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  TYPE(PorousMaterial_), INTENT(INOUT) :: mat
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
