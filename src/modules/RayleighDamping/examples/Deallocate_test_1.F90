! Deallocate_test_1: DEALLOCATE and RayleighDampingDeallocate
! - obj%DEALLOCATE: no damping afterwards
! - a vector of RayleighDamping_: the vector is deallocated
! - a vector of RayleighDampingPointer_: the vector is deallocated and the
!   targets have no damping afterwards

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: I4B
USE RayleighDamping_Class, ONLY: RayleighDamping_
USE RayleighDamping_Class, ONLY: RayleighDampingDeallocate
USE RayleighDamping_Class, ONLY: RayleighDampingPointer_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "RayleighDamping_test.toml"

TYPE(RayleighDamping_) :: obj
TYPE(RayleighDamping_), ALLOCATABLE :: vec(:)
TYPE(RayleighDamping_), TARGET :: t1, t2
TYPE(RayleighDampingPointer_), ALLOCATABLE :: ptrs(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL ReadTable("constant", obj)
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%IsActive(), "DEALLOCATE: no damping")

ALLOCATE (vec(2))
CALL ReadTable("constant", vec(1))
CALL ReadTable("ratio", vec(2))
CALL RayleighDampingDeallocate(vec)
CALL OK(.NOT. ALLOCATED(vec), "vector: deallocated")

CALL ReadTable("constant", t1)
CALL ReadTable("ratio", t2)
ALLOCATE (ptrs(2))
ptrs(1)%ptr => t1
ptrs(2)%ptr => t2
CALL RayleighDampingDeallocate(ptrs)
CALL OK(.NOT. ALLOCATED(ptrs) .AND. .NOT. t1%IsActive() .AND. &
        .NOT. t2%IsActive(), "pointer vector: deallocated, targets cleared")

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

END PROGRAM main
