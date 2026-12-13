!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a porous material with and without models
!
! Initiate(name) sets the name of the material (obj_Initiate). The
! optional arguments stressStrainModel and capillaryModel are names of
! models. Initiate allocates these models with their factories, but it
! does not initiate them.
!
! The tests check that:
!
! - with only a name, no model is allocated,
! - with model names, the models of the right types are allocated.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: name only
BLOCK
  TYPE(PorousMaterial_) :: obj
  CALL obj%Initiate(name="sand")
  CALL OK(HasLine(obj, "name: sand"), "Initiate: name")
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Initiate: no stressStrainModel")
  CALL OK(.NOT. obj%IsCapillaryModelAssociated(), &
          "Initiate: no capillaryModel")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: name and model names
BLOCK
  TYPE(PorousMaterial_) :: obj
  CLASS(AbstractSolidMechanicsModel_), POINTER :: sptr
  CLASS(AbstractCapillaryModel_), POINTER :: cptr
  LOGICAL :: isok

  CALL obj%Initiate(name="sand", &
                    stressStrainModel="LinearPoroElasticModel", &
                    capillaryModel="VanGenuchtenMualem")

  sptr => obj%GetStressStrainModelPointer()
  isok = .FALSE.
  IF (ASSOCIATED(sptr)) THEN
    SELECT TYPE (sptr)
    TYPE IS (LinearPoroElasticModel_)
      isok = .TRUE.
    END SELECT
  END IF
  CALL OK(isok, "Initiate: stressStrainModel is LinearPoroElasticModel_")

  cptr => obj%GetCapillaryModelPointer()
  isok = .FALSE.
  IF (ASSOCIATED(cptr)) THEN
    SELECT TYPE (cptr)
    TYPE IS (VanGenuchtenMualemModel_)
      isok = .TRUE.
    END SELECT
  END IF
  CALL OK(isok, "Initiate: capillaryModel is VanGenuchtenMualemModel_")

  sptr => NULL()
  cptr => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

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
