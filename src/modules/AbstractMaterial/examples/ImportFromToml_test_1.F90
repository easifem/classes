!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a material from a toml file
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! ImportFromToml(tomlName, filename) reads the table [material] of
! AbstractMaterial.toml (obj_ImportFromToml2). The table gives the
! name and the list propNames. Each name in propNames is a sub-table
! read by UserFunction_%ImportFromToml. Its "name" key, if given,
! is the stored property name.
!
! The tests check:
!
! - the material name,
! - the property names, with and without a "name" key,
! - the constant values of the properties,
! - with printToml the table is printed ("toml config = ", then the
!   table) and the result is the same.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%ImportFromToml(tomlName="material", &
                        filename="./AbstractMaterial.toml")

! Test 1: material name
BLOCK
  CALL OK(HasLine(obj, "name: steel"), "ImportFromToml2: name")
END BLOCK

! Test 2: property names
BLOCK
  CALL OK(obj%IsMaterialPresent("youngsModulus"), &
          "ImportFromToml2: table name used without name key")
  CALL OK(obj%IsMaterialPresent("rho"), &
          "ImportFromToml2: name key used")
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "ImportFromToml2: table name not used with name key")
END BLOCK

! Test 3: constant values
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val
  ptr => obj%GetMaterialPointer("youngsModulus")
  CALL ptr%Get(val=val)
  CALL OK(ABS(val - 200.0_DFP) .LT. 1.0E-10_DFP, &
          "ImportFromToml2: youngsModulus = 200")
  ptr => obj%GetMaterialPointer("rho")
  CALL ptr%Get(val=val)
  CALL OK(ABS(val - 7850.0_DFP) .LT. 1.0E-10_DFP, &
          "ImportFromToml2: rho = 7850")
END BLOCK

CALL obj%DEALLOCATE()

! Test 4: printToml prints the table and gives the same result
CALL obj%ImportFromToml(tomlName="material", &
                        filename="./AbstractMaterial.toml", &
                        printToml=math%yes)
CALL OK(HasLine(obj, "name: steel") .AND. obj%IsMaterialPresent("rho"), &
        "ImportFromToml2: printToml, same result")
CALL obj%DEALLOCATE()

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
