!> author: Shion Shimizu
! date: 2027-01-01
! summary: GetElementProps gives one column per point
!
! Solid 1 has a function of space, solid 2 only constants. The third
! element has no solid material.
!
! - Solid 1: nips = 1 gives the first point of the element.
! - Solid 2: nips may be larger than the number of quadrature points, and
!   all columns are equal.
! - An element without a solid material gives nrow = 0.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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
INTEGER(I4B) :: ip, nrow, ncol
REAL(DFP) :: props(5, 16), one(5, 16)
LOGICAL(LGT) :: isok

CALL Setup()
CALL mesh%SetMaterial(medium=1, material=3, globalElement=3, &
                      islocal=math%yes)
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)

! Test 1: a function of space
CALL obj%GetElementProps(iel=1, nips=nips(1), ans=props, nrow=nrow, &
                         ncol=ncol)
CALL OK(nrow .EQ. 2 .AND. ncol .EQ. nips(1), "function of space: shape")
CALL OK(ANY(ABS(props(1, 2:ncol) - props(1, 1)) .GT. 0.0_DFP), &
        "function of space: the columns differ")
CALL obj%GetElementProps(iel=1, nips=1, ans=one, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1 .AND. &
        ALL(one(1:2, 1) .EQ. props(1:2, 1)), &
        "function of space: nips = 1 gives the first point")

! Test 2: constants, more columns than quadrature points
CALL obj%GetElementProps(iel=2, nips=nips(2) + 2, ans=props, nrow=nrow, &
                         ncol=ncol)
isok = nrow .EQ. 5 .AND. ncol .EQ. nips(2) + 2
DO ip = 2, ncol
  isok = isok .AND. ALL(props(1:5, ip) .EQ. props(1:5, 1))
END DO
CALL OK(isok, "constants: equal columns for any nips")

! Test 3: no solid material
CALL obj%GetElementProps(iel=3, nips=nips(3), ans=props, nrow=nrow, &
                         ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. nips(3), "no solid material: nrow = 0")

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
