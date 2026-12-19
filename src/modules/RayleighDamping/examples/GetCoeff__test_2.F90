! GetCoeff__test_2: alpha and beta as two scalar quadrature FE variables
! - constant: one value, varType constant
! - space: nips values in solid1, varType space; constant 0 in solid2

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: FEVariableInitiate => Initiate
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
TYPE(FEVariable_) :: alpha, beta
INTEGER(I4B) :: iel, nrow, nc, nmax
REAL(DFP) :: xij(3, 16)
LOGICAL(LGT) :: isok

CALL Setup()
nmax = MAXVAL(nips)
CALL FEVariableInitiate(obj=alpha, s=[nmax], &
                        defineon=fevaropt%quadrature, &
                        vartype=fevaropt%space, rank=fevaropt%scalar, &
                        len=nmax)
CALL FEVariableInitiate(obj=beta, s=[nmax], defineon=fevaropt%quadrature, &
                        vartype=fevaropt%space, rank=fevaropt%scalar, &
                        len=nmax)

CALL ReadTable("constant", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)
CALL obj%GetCoeff_(iel=1, alpha=alpha, beta=beta)
isok = alpha%varType .EQ. fevaropt%constant .AND. alpha%len .EQ. 1 .AND. &
       ABS(alpha%val(1) - 0.4_DFP) .LT. tol .AND. &
       beta%varType .EQ. fevaropt%constant .AND. ABS(beta%val(1)) .LT. tol
CALL OK(isok, "constant: solid1 alpha = 0.4, beta = 0, varType constant")

CALL ReadTable("space", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)
isok = .TRUE.
iel_loop: DO iel = 1, SIZE(nips)
  CALL obj%GetCoeff_(iel=iel, alpha=alpha, beta=beta)
  IF (MOD(iel, 2) .EQ. 0) THEN
    isok = isok .AND. alpha%varType .EQ. fevaropt%constant .AND. &
           alpha%len .EQ. 1 .AND. ABS(alpha%val(1)) .LT. tol .AND. &
           ABS(beta%val(1)) .LT. tol
    CYCLE iel_loop
  END IF
  CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                      nrow=nrow, ncol=nc, islocal=math%yes)
  isok = isok .AND. alpha%varType .EQ. fevaropt%space .AND. &
         alpha%len .EQ. nc .AND. alpha%s(1) .EQ. nc .AND. &
         ALL(ABS(alpha%val(1:nc) - (0.1_DFP + xij(1, 1:nc))) .LT. tol) &
         .AND. beta%len .EQ. nc .AND. ALL(ABS(beta%val(1:nc)) .LT. tol)
END DO iel_loop
CALL OK(isok, "space: varType space in solid1, constant 0 in solid2")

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
