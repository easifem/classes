! ImportFromToml_test_1: the tables of RayleighDamping_test.toml
! - constant: one spec per solid, alpha in solid1, so mass proportional
! - ratio: dampingRatio with f1 = 1 Hz > 0, so mass proportional
! - space: a function of space, so IsVarying
! - none: no subtable rayleighDamping, no damping
! - ratio without materialNames: the default spec applies to all solids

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

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL ReadTable("constant", obj)
CALL OK(obj%IsActive() .AND. obj%IsMassProportional() .AND. &
        .NOT. obj%IsVarying(), "constant: active, alpha, not varying")

CALL ReadTable("ratio", obj)
CALL OK(obj%IsActive() .AND. obj%IsMassProportional() .AND. &
        .NOT. obj%IsVarying(), "ratio: active, alpha, not varying")

CALL ReadTable("space", obj)
CALL OK(obj%IsActive() .AND. obj%IsMassProportional() .AND. &
        obj%IsVarying(), "space: active, alpha, varying")

CALL ReadTable("none", obj)
CALL OK(.NOT. obj%IsActive(), "none: no damping")

CALL ReadTableNoNames("ratio", obj)
CALL OK(obj%IsActive() .AND. obj%IsMassProportional() .AND. &
        .NOT. obj%IsVarying(), "ratio without materialNames: active")

CONTAINS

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
