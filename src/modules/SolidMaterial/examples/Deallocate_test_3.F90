!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a solid material
!
! Deallocate resets the material and removes its stress strain model.
!
! The tests check:
!
! - the material is no longer initiated,
! - the model pointer is null,
! - the material can be initiated again with a model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SolidMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="steel", stressStrainModel="LinearElasticModel")
CALL obj%DEALLOCATE()

! Test 1: the material is no longer initiated
BLOCK
  CALL OK(HasLine(obj, "isInitiated: FALSE"), &
          "Deallocate: not initiated")
END BLOCK

! Test 2: the model pointer is null
BLOCK
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Deallocate: model pointer null")
END BLOCK

! Test 3: initiate again with a model
BLOCK
  CALL obj%Initiate(name="rubber", stressStrainModel="LinearElasticModel")
  CALL OK(HasLine(obj, "name: rubber"), "Deallocate: initiate again")
  CALL OK(ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Deallocate: new model after initiate")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  TYPE(SolidMaterial_), INTENT(INOUT) :: mat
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
