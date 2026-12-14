!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the names of fluid materials from a toml table
!
! FluidMaterialNamesFromToml reads the key fluidMaterialNames of the
! table. It reallocates materialNames and returns its size in tsize.
!
! The tests check:
!
! - tsize is the number of names,
! - the names are read in order,
! - an allocated materialNames is replaced.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterialNamesFromToml
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: materialNames(:)
INTEGER(I4B) :: origin, stat, tsize

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="./FluidMaterial_test.toml")
node => NULL()
CALL toml_get(table, "fluids", node, origin=origin, &
              requested=.FALSE., stat=stat)

! Test 1: number and order of the names
BLOCK
  CALL FluidMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                  tsize=tsize)
  CALL OK(tsize .EQ. 2, "FluidMaterialNamesFromToml: tsize is 2")
  CALL OK(SIZE(materialNames) .EQ. 2, &
          "FluidMaterialNamesFromToml: size of materialNames")
  CALL OK(materialNames(1)%chars() .EQ. "fluid1", &
          "FluidMaterialNamesFromToml: first name")
  CALL OK(materialNames(2)%chars() .EQ. "fluid2", &
          "FluidMaterialNamesFromToml: second name")
END BLOCK

! Test 2: an allocated materialNames is replaced
BLOCK
  DEALLOCATE (materialNames)
  ALLOCATE (materialNames(5))
  CALL FluidMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                  tsize=tsize)
  CALL OK(tsize .EQ. 2, "FluidMaterialNamesFromToml: tsize after reuse")
  CALL OK(SIZE(materialNames) .EQ. 2, &
          "FluidMaterialNamesFromToml: size after reuse")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
