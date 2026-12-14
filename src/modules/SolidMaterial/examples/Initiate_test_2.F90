!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a solid material with and without a model
!
! Initiate sets the name of the material. If stressStrainModel is
! given, it also creates the model with SolidMechanicsModelFactory.
! The model is created but not initiated.
!
! The tests check:
!
! - name only: the material is initiated and has no model,
! - name and model: the model is a LinearElasticModel_,
! - the model name is not case sensitive,
! - the created model is not initiated.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(80) :: lines(100)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: name only
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%Initiate(name="steel")
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "isInitiated: TRUE") .GT. 0, &
          "Initiate: initiated")
  CALL OK(FindLine(lines, n, "name: steel") .GT. 0, "Initiate: name")
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Initiate: no model without stressStrainModel")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: name and model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  LOGICAL :: isok

  CALL obj%Initiate(name="steel", stressStrainModel="LinearElasticModel")
  model => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model), "Initiate: model associated")
  isok = .FALSE.
  SELECT TYPE (model)
  TYPE IS (LinearElasticModel_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "Initiate: model is LinearElasticModel_")
  CALL OK(.NOT. model%isInitiated(), "Initiate: model not initiated")
  model => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: the model name is not case sensitive
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%Initiate(name="steel", stressStrainModel="linearelasticmodel")
  CALL OK(ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "Initiate: lowercase model name")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Displays mat to a scratch file and reads its lines back
SUBROUTINE DisplayLines(mat, buf, nline)
  TYPE(SolidMaterial_), INTENT(INOUT) :: mat
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE DisplayLines

! Returns the index of the first line equal to text, or 0
FUNCTION FindLine(buf, nline, text) RESULT(ans)
  CHARACTER(80), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, MIN(nline, SIZE(buf))
    IF (buf(ii) .EQ. text) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION FindLine

END PROGRAM main
