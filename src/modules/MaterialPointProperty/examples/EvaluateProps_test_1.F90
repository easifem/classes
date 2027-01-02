!> author: Shion Shimizu
! date: 2027-01-01
! summary: EvaluateProps evaluates the materials at the quadrature points
!
! Solid 1 is linear elastic with E = 100 (1 + x) and nu = 0.25, so
! K = 200 (1 + x) / 3 and G = 40 (1 + x). Solid 2 is a von Mises model with
! constants: K = 400/3, G = 80 and the yield stress 0.25.
!
! - The parameters of solid 1 follow x at every quadrature point.
! - The parameters of solid 2 are the constants at every point. Its block
!   in the field has one column.
! - SetMaterials releases the field.
! - Values that a model refuses (nu = 0.6) are a configuration error in a
!   debug build. A release build does not check them.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: nmsg = 1
#else
INTEGER(I4B), PARAMETER :: nmsg = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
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
INTEGER(I4B) :: iel, ip, nrow, ncol, nr, nc, nerr
REAL(DFP) :: props(5, 16), xij(3, 16), want(3)
LOGICAL(LGT) :: isok(2)

CALL Setup()

! Test 1: the field is built
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)
CALL OK(obj%IsInitiated(), "the field is built")

! Test 2: the parameters at the points
isok = math%yes
iel_loop: DO iel = 1, SIZE(nips)
  CALL obj%GetElementProps(iel=iel, nips=nips(iel), ans=props, nrow=nrow, &
                           ncol=ncol)
  IF (MOD(iel, 2) .EQ. 0) THEN
    want = [400.0_DFP / 3.0_DFP, 80.0_DFP, 0.25_DFP]
    isok(2) = isok(2) .AND. nrow .EQ. 5 .AND. ncol .EQ. nips(iel)
    DO ip = 1, ncol
      isok(2) = isok(2) .AND. ALL(ABS(props(1:3, ip) - want) .LT. tol)
    END DO
    CYCLE iel_loop
  END IF

  CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, nrow=nr, &
                                      ncol=nc, islocal=math%yes)
  isok(1) = isok(1) .AND. nrow .EQ. 2 .AND. ncol .EQ. nc
  DO ip = 1, ncol
    want(1:2) = [200.0_DFP / 3.0_DFP, 40.0_DFP] * (1.0_DFP + xij(1, ip))
    isok(1) = isok(1) .AND. ALL(ABS(props(1:2, ip) - want(1:2)) .LT. tol)
  END DO
END DO iel_loop
CALL OK(isok(1), "function of space: K and G at the points")
CALL OK(isok(2), "constants: K, G and the yield stress")

! Test 3: the blocks, with the method of the parent class
CALL obj%GetElementValue_(globalElement=1, islocal=math%yes, ans=props, &
                          nrow=nr, ncol=nc)
CALL obj%GetElementValue_(globalElement=2, islocal=math%yes, ans=props, &
                          nrow=nrow, ncol=ncol)
CALL OK(nr .EQ. 2 .AND. nc .EQ. nips(1) .AND. nrow .EQ. 5 .AND. &
        ncol .EQ. 1, "blocks: one column for the constants")

! Test 4: the model refuses nu = 0.6
CALL solid3%ImportFromToml(tomlName="badNu", filename=tomlFile)
mats(1)%ptr => solid3
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(.NOT. obj%IsInitiated(), "SetMaterials releases the field")
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + nmsg, &
        "refused values: error in a debug build")
CALL e%SetStopOnError(math%yes)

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
