! EvaluateCoeff_test_1: field of specs that do not vary in space
! - constant: solid1 (odd elements) alpha = 0.4, solid2 (even) beta = 0.01;
!   every element has one column
! - ratio: xi = 0.05 at 1 Hz and 10 Hz in both solids,
!   alpha = 2 xi w1 w2 / (w1 + w2), beta = 2 xi / (w1 + w2)
! - ratio without materialNames: the same values in every element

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
INTEGER(I4B) :: iel, nr, ncol
REAL(DFP) :: ans(2, 16), w1, w2, a0, b0
LOGICAL(LGT) :: isok

CALL Setup()

CALL ReadTable("constant", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)
isok = .TRUE.
DO iel = 1, SIZE(nips)
  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                            ans=ans, nrow=nr, ncol=ncol)
  IF (MOD(iel, 2) .EQ. 1) THEN
    isok = isok .AND. ncol .EQ. 1 .AND. ABS(ans(1, 1) - 0.4_DFP) .LT. tol &
           .AND. ABS(ans(2, 1)) .LT. tol
  ELSE
    isok = isok .AND. ncol .EQ. 1 .AND. ABS(ans(1, 1)) .LT. tol .AND. &
           ABS(ans(2, 1) - 0.01_DFP) .LT. tol
  END IF
END DO
CALL OK(isok, "constant: one column, alpha in solid1, beta in solid2")

CALL ReadTable("ratio", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)
w1 = 8.0_DFP * ATAN(1.0_DFP) * 1.0_DFP
w2 = 8.0_DFP * ATAN(1.0_DFP) * 10.0_DFP
a0 = 2.0_DFP * 0.05_DFP * w1 * w2 / (w1 + w2)
b0 = 2.0_DFP * 0.05_DFP / (w1 + w2)
isok = .TRUE.
DO iel = 1, SIZE(nips)
  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                            ans=ans, nrow=nr, ncol=ncol)
  isok = isok .AND. ncol .EQ. 1 .AND. &
         ABS(ans(1, 1) - a0) .LT. tol * a0 .AND. &
         ABS(ans(2, 1) - b0) .LT. tol * b0
END DO
CALL OK(isok, "ratio: alpha and beta from xi, f1, f2")

CALL ReadTableNoNames("ratio", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)
isok = .TRUE.
DO iel = 1, SIZE(nips)
  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                            ans=ans, nrow=nr, ncol=ncol)
  isok = isok .AND. ncol .EQ. 1 .AND. &
         ABS(ans(1, 1) - a0) .LT. tol * a0 .AND. &
         ABS(ans(2, 1) - b0) .LT. tol * b0
END DO
CALL OK(isok, "ratio without materialNames: every element")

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

!----------------------------------------------------------------------------
!                                                          ReadTableNoNames
!----------------------------------------------------------------------------

!> `rd%ImportFromToml` with the table `name`, without `materialNames`

SUBROUTINE ReadTableNoNames(name, rd)
  CHARACTER(*), INTENT(IN) :: name
  TYPE(RayleighDamping_), INTENT(INOUT) :: rd
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, name, node, origin=origin, stat=stat)
  CALL rd%ImportFromToml(table=node)
  NULLIFY (node)
END SUBROUTINE ReadTableNoNames

END PROGRAM main
