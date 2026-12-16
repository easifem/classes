!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of solid materials from a toml file
!
! SolidMaterialImportFromToml(obj, tomlName, filename, tsize) is
! obj_ImportFromToml3. It parses the file and finds the table
! tomlName. It reads solidMaterialNames from it, reallocates obj with
! tsize entries, and reads each material.
!
! The table [kernel] of SolidMaterial.toml has "steel" (with a linear
! elastic model that reads E and nu from the material) and "rubber"
! (no model).

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialDeallocate
USE SolidMaterial_Class, ONLY: SolidMaterialImportFromToml
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SolidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)

CALL SolidMaterialImportFromToml(obj=obj, tomlName="kernel", &
                                 filename="./SolidMaterial.toml", &
                                 tsize=tsize)

! Test 1: obj is allocated with tsize entries
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml3: tsize = 2")
  CALL OK(ALLOCATED(obj), "ImportFromToml3: obj allocated")
  CALL OK(SIZE(obj) .EQ. 2, "ImportFromToml3: size of obj")
END BLOCK

! Test 2: names
BLOCK
  CALL OK(HasLine(obj(1)%ptr, "name: steel"), "ImportFromToml3: steel")
  CALL OK(HasLine(obj(2)%ptr, "name: rubber"), "ImportFromToml3: rubber")
END BLOCK

! Test 3: model of steel
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  REAL(DFP) :: G, lambda, xij(3, 1), props(2, 1)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg
  LOGICAL :: isok

  model => obj(1)%ptr%GetStressStrainModelPointer()
  isok = .FALSE.
  IF (ASSOCIATED(model)) THEN
    SELECT TYPE (model)
    TYPE IS (LinearElasticModel_)
      isok = .TRUE.
    END SELECT
  END IF
  CALL OK(isok, "ImportFromToml3: steel model is LinearElasticModel_")

  ! the parameters of the model at one point are [K, G]
  xij = 0.0_DFP
  CALL obj(1)%ptr%GetModelProps(xij=xij, ans=props, nrow=nrow, &
                                ncol=ncol, nbad=nbad, msg=msg)
  G = props(2, 1)
  lambda = props(1, 1) - 2.0_DFP * G / 3.0_DFP
  CALL OK(nbad .EQ. 0 .AND. ABS(G - 1.0_DFP) .LT. 1.0E-10_DFP .AND. &
          ABS(lambda - 1.5_DFP) .LT. 1.0E-10_DFP, &
          "ImportFromToml3: steel G = 1 and lambda = 1.5")
  model => NULL()
END BLOCK

CALL SolidMaterialDeallocate(obj)

CONTAINS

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
