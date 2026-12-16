!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import one porous material from a toml table
!
! The test reads the table [porous] of PorousMaterial.toml. It calls
! ImportFromToml(tomlName, filename) of AbstractMaterial_, which reads
! the table and calls the type-bound ImportFromToml1 (obj_ImportFromToml1).
!
! obj_ImportFromToml1 reads name and propNames, as AbstractMaterial_
! does. The key stressStrainModel names the sub-table of the
! stress-strain model; the key capillaryModel names the sub-table of
! the capillary model. Each model is created by its factory and read
! from its sub-table.
!
! The tests check:
!
! - the material name and property,
! - the stress-strain model type and the names of the properties that
!   it reads (E for youngsModulus, nu for poissonRatio),
! - the capillary model and its five parameters.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(PorousMaterial_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%ImportFromToml(tomlName="porous", &
                        filename="./PorousMaterial.toml")

! Test 1: name and property
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val
  CALL OK(HasLine(obj, "name: sand"), "ImportFromToml1: name")
  CALL OK(obj%IsMaterialPresent("massDensity"), &
          "ImportFromToml1: massDensity present")
  ptr => obj%GetMaterialPointer("massDensity")
  CALL ptr%Get(val=val)
  CALL OK(ABS(val - 2.0_DFP) .LT. tol, "ImportFromToml1: massDensity = 2")
  ptr => NULL()
END BLOCK

! Test 2: stress-strain model
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: sptr
  INTEGER(I4B) :: ii
  LOGICAL :: isok, isE, isNu

  isok = .FALSE.
  isE = .FALSE.
  isNu = .FALSE.
  sptr => obj%GetStressStrainModelPointer()
  IF (ASSOCIATED(sptr)) THEN
    SELECT TYPE (sptr)
    TYPE IS (LinearPoroElasticModel_)
      isok = .TRUE.
      DO ii = 1, sptr%GetTotalInputs()
        SELECT CASE (sptr%GetInputName(ii))
        CASE ("youngsModulus")
          isE = sptr%GetInputPropName(ii) .EQ. "E"
        CASE ("poissonRatio")
          isNu = sptr%GetInputPropName(ii) .EQ. "nu"
        CASE DEFAULT
        END SELECT
      END DO
    END SELECT
  END IF
  CALL OK(isok, "ImportFromToml1: stressStrainModel type")
  CALL OK(isE .AND. isNu, "ImportFromToml1: E and nu of the model")
  sptr => NULL()
END BLOCK

! Test 3: capillary model
BLOCK
  CLASS(AbstractCapillaryModel_), POINTER :: cptr
  REAL(DFP) :: params(10)
  INTEGER(I4B) :: tsize
  LOGICAL :: isok

  CALL OK(obj%IsCapillaryModelAssociated(), &
          "ImportFromToml1: capillaryModel associated")
  cptr => obj%GetCapillaryModelPointer()
  isok = .FALSE.
  SELECT TYPE (cptr)
  TYPE IS (VanGenuchtenMualemModel_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "ImportFromToml1: capillaryModel type")
  CALL cptr%GetParameters(ans=params, tsize=tsize)
  CALL OK(tsize .EQ. 5, "ImportFromToml1: five capillary parameters")
  CALL OK(ALL(ABS(params(1:5) - &
                  [2.0_DFP, 1.0_DFP, 0.1_DFP, 0.9_DFP, 0.5_DFP]) &
              .LT. tol), "ImportFromToml1: capillary parameter values")
  cptr => NULL()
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
