!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import one solid material from a toml file
!
! obj%ImportFromToml(tomlName, filename) parses the file and calls the
! type-bound ImportFromToml1 (obj_ImportFromToml1) on the table
! tomlName. It reads the name and the properties. If the key
! stressStrainModel is present, its value names both the model and
! the sub-table that holds the model data.
!
! ImportFromToml_test_4.toml has two tables:
!
! - [steel]: three properties and a linear elastic model. The model
!   reads E = 2.6 and nu = 0.3 from the properties, so G = 1 and
!   lambda = 1.5,
! - [rubber]: one property and no stressStrainModel key.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_4.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: material with a model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  TYPE(UserFunction_), POINTER :: func
  REAL(DFP) :: val, G, lambda, xij(3, 1), props(2, 1)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg
  LOGICAL :: isok

  CALL obj%ImportFromToml(tomlName="steel", filename=filename)

  CALL OK(HasLine(obj, "name: steel"), "ImportFromToml1: name")

  func => obj%GetMaterialPointer("massDensity")
  CALL func%Get(val=val)
  CALL OK(ABS(val - 7850.0_DFP) .LT. tol, &
          "ImportFromToml1: massDensity = 7850")

  model => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model), "ImportFromToml1: model associated")

  isok = .FALSE.
  SELECT TYPE (model)
  TYPE IS (LinearElasticModel_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "ImportFromToml1: model is LinearElasticModel_")

  ! the parameters of the model at one point are [K, G]
  xij = 0.0_DFP
  CALL obj%GetModelProps(xij=xij, ans=props, nrow=nrow, ncol=ncol, &
                         nbad=nbad, msg=msg)
  G = props(2, 1)
  lambda = props(1, 1) - 2.0_DFP * G / 3.0_DFP
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1 .AND. nbad .EQ. 0 .AND. &
          ABS(G - 1.0_DFP) .LT. tol .AND. ABS(lambda - 1.5_DFP) .LT. tol, &
          "ImportFromToml1: G = 1 and lambda = 1.5")

  func => NULL()
  model => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: material without a model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%ImportFromToml(tomlName="rubber", filename=filename)
  CALL OK(HasLine(obj, "name: rubber"), "ImportFromToml1: name rubber")
  CALL OK(obj%IsMaterialPresent("massDensity"), &
          "ImportFromToml1: rubber massDensity")
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "ImportFromToml1: no model")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a second import replaces the first one
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%ImportFromToml(tomlName="steel", filename=filename)
  CALL obj%ImportFromToml(tomlName="rubber", filename=filename)
  CALL OK(HasLine(obj, "name: rubber"), "ImportFromToml1: reimport name")
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "ImportFromToml1: reimport removes model")
  CALL obj%DEALLOCATE()
END BLOCK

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
