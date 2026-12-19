! GetCoeff__test_1: alpha and beta in two real arrays, a spec that
! varies in space
! - space: solid1 (odd elements) alpha = 0.1 + x at every quadrature
!   point, beta = 0, so tsize = nips
! - solid2 (even elements) has no damping, so tsize = 0
! - the arrays equal the rows of the inherited GetElementValue_

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE RayleighDamping_Class, ONLY: RayleighDamping_
USE ScalarField_Class, ONLY: ScalarField_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "RayleighDamping_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField
TYPE(RayleighDamping_) :: obj
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: iel, nr, ncol, nrow, nc, tsize
REAL(DFP) :: ans(2, 16), xij(3, 16), alpha(16), beta(16)
LOGICAL(LGT) :: isok, isSame

CALL Setup()
CALL ReadTable("space", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)

isok = .TRUE.
isSame = .TRUE.
iel_loop: DO iel = 1, SIZE(nips)
  CALL obj%GetCoeff_(iel=iel, alpha=alpha, beta=beta, tsize=tsize)
  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                            ans=ans, nrow=nr, ncol=ncol)
  isSame = isSame .AND. tsize .EQ. ncol
  IF (tsize .GT. 0) THEN
    isSame = isSame .AND. ALL(alpha(1:tsize) .EQ. ans(1, 1:tsize)) .AND. &
             ALL(beta(1:tsize) .EQ. ans(2, 1:tsize))
  END IF
  IF (MOD(iel, 2) .EQ. 0) THEN
    isok = isok .AND. tsize .EQ. 0
    CYCLE iel_loop
  END IF
  CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                      nrow=nrow, ncol=nc, islocal=math%yes)
  isok = isok .AND. tsize .EQ. nips(iel) .AND. &
         ALL(ABS(alpha(1:tsize) - (0.1_DFP + xij(1, 1:tsize))) .LT. tol) &
         .AND. ALL(ABS(beta(1:tsize)) .LT. tol)
END DO iel_loop
CALL OK(isok, "space: alpha = 0.1 + x at the points, no damping in solid2")
CALL OK(isSame, "the arrays equal the rows of GetElementValue_")

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Setup
!----------------------------------------------------------------------------

!> Mesh, quadrature points and their number per element; solid1 in the
! odd elements, solid2 in the even elements (medium 1)

SUBROUTINE Setup()
  INTEGER(I4B) :: iel, nrow
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
  CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        fileName=tomlFileName, tomlName="u")
  mesh => dom%GetMeshPointer()
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  ALLOCATE (nips(mesh%GetTotalElements()), xij(3, quadField%GetMaxNNE()))
  CALL OK(SIZE(nips) .GT. 1, "setup: the mesh has elements")
  DO iel = 1, SIZE(nips)
    CALL mesh%SetMaterial(medium=1, &
                          material=MERGE(1, 2, MOD(iel, 2) .EQ. 1), &
                          globalElement=iel, islocal=math%yes)
    CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                        nrow=nrow, ncol=nips(iel), &
                                        islocal=math%yes)
  END DO
END SUBROUTINE Setup

!----------------------------------------------------------------------------
!                                                                  ReadTable
!----------------------------------------------------------------------------

!> `rd%ImportFromToml` with the table `name` of the toml file

SUBROUTINE ReadTable(name, rd)
  CHARACTER(*), INTENT(IN) :: name
  TYPE(RayleighDamping_), INTENT(INOUT) :: rd
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, name, node, origin=origin, stat=stat)
  CALL rd%ImportFromToml(table=node, &
                         materialNames=[String("solid1"), String("solid2")])
  NULLIFY (node)
END SUBROUTINE ReadTable

END PROGRAM main
