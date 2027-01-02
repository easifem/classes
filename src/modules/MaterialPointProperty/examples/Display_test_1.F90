!> author: Shion Shimizu
! date: 2027-01-01
! summary: Display writes the materials and their parameters
!
! The output goes to a text file. The test counts the lines with a text.
!
! - A new object has no material.
! - After SetMaterials each material has its name and its model.
! - After EvaluateProps each material also has the parameters at its first
!   point.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE MaterialPointProperty_Class, ONLY: MaterialPointProperty_
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
CHARACTER(*), PARAMETER :: first = "values at the first point"
CHARACTER(*), PARAMETER :: tomlFile = "MaterialPointProperty_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField
TYPE(SolidMaterial_), TARGET :: solid1, solid2
TYPE(SolidMaterialPointer_) :: mats(2)
TYPE(MaterialPointProperty_) :: obj
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: unitNo

CALL Setup()

! Test 1: a new object
CALL WriteFile()
CALL OK(CountLines("isInitiated") .EQ. 1 .AND. &
        CountLines("model") .EQ. 0, "new object: no material")

! Test 2: after SetMaterials
CALL obj%SetMaterials(materials=mats, medium=1)
CALL WriteFile()
CALL OK(CountLines("varying: model") .EQ. 1 .AND. &
        CountLines("plastic: model") .EQ. 1, "the materials with their model")
CALL OK(CountLines(first) .EQ. 0, "before EvaluateProps: no parameters")

! Test 3: after EvaluateProps
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)
CALL WriteFile()
CALL OK(CountLines(first) .EQ. 2, "after EvaluateProps: parameters")

! Remove the output file
OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

!----------------------------------------------------------------------------
!                                                                   WriteFile
!----------------------------------------------------------------------------

!> Display of obj to the output file

SUBROUTINE WriteFile()
  INTEGER(I4B) :: iunit

  OPEN (newunit=iunit, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="obj: ", unitNo=iunit)
  CLOSE (iunit)
END SUBROUTINE WriteFile

!----------------------------------------------------------------------------
!                                                                  CountLines
!----------------------------------------------------------------------------

!> Number of lines of the output file that contain substr

FUNCTION CountLines(substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=outFile, status="old", action="read")
  line_loop: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT line_loop
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO line_loop
  CLOSE (iunit)
END FUNCTION CountLines

!----------------------------------------------------------------------------
!                                                                       Setup
!----------------------------------------------------------------------------

!> Mesh, quadrature points and their number per element; "varying" in the
! odd elements, "plastic" in the even elements (medium 1)

SUBROUTINE Setup()
  INTEGER(I4B) :: iel, tsize

  CALL e%SetQuietMode(math%yes)
  CALL dom%ImportFromToml(fileName=tomlFile, tomlName="domain")
  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        fileName=tomlFile, tomlName="u")
  mesh => dom%GetMeshPointer()
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  ALLOCATE (nips(mesh%GetTotalElements()))
  CALL fedof%GetTotalQuadraturePoints_(ans=nips, tsize=tsize)
  CALL OK(tsize .GT. 3 .AND. MINVAL(nips) .GT. 1, &
          "setup: the mesh has elements with several points")
  DO iel = 1, tsize
    CALL mesh%SetMaterial(medium=1, &
                          material=MERGE(1, 2, MOD(iel, 2) .EQ. 1), &
                          globalElement=iel, islocal=math%yes)
  END DO

  CALL solid1%ImportFromToml(tomlName="varying", filename=tomlFile)
  CALL solid2%ImportFromToml(tomlName="plastic", filename=tomlFile)
  mats(1)%ptr => solid1
  mats(2)%ptr => solid2
END SUBROUTINE Setup

END PROGRAM main
