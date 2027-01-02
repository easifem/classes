!> author: Shion Shimizu
! date: 2027-01-01
! summary: IsVarying before and after EvaluateProps
!
! - Before EvaluateProps the result tells whether a property is a function of
!   space. After it, the result tells whether the parameters differ.
! - Without imat the result is true if one material is true.
! - The material "flat" has a function of space with the same value
!   everywhere. The result is true before EvaluateProps and false after it.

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
TYPE(SolidMaterial_), TARGET :: solid3

CALL Setup()
CALL OK(.NOT. obj%IsVarying(), "new object: false")

! Test 1: solid 1 varies, solid 2 does not
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(obj%IsVarying(1) .AND. .NOT. obj%IsVarying(2) .AND. &
        obj%IsVarying(), "before EvaluateProps: solid 1 only")
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)
CALL OK(obj%IsVarying(1) .AND. .NOT. obj%IsVarying(2) .AND. &
        obj%IsVarying(), "after EvaluateProps: solid 1 only")

! Test 2: a function of space with one value
CALL solid3%ImportFromToml(tomlName="flat", filename=tomlFile)
mats(1)%ptr => solid3
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(obj%IsVarying(1), "flat function, before EvaluateProps: true")
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)
CALL OK(.NOT. obj%IsVarying(1) .AND. .NOT. obj%IsVarying(), &
        "flat function, after EvaluateProps: false")

CONTAINS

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
