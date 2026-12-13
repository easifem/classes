!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import several fluid materials from a toml file
!
! FluidMaterialImportFromToml (obj_ImportFromToml3) parses the file,
! finds the table tomlName, reads fluidMaterialNames from it, and then
! reads one material per name. It allocates obj itself.
!
! The tests check:
!
! - obj is allocated with tsize entries,
! - tsize is the number of names in fluidMaterialNames,
! - each entry has the properties of its table.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialImportFromToml
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)

CALL FluidMaterialImportFromToml(obj=obj, tomlName="fluids", &
                                 filename="./FluidMaterial_test.toml", &
                                 tsize=tsize)

! Test 1: obj is allocated with tsize entries
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml3: tsize is 2")
  CALL OK(ALLOCATED(obj), "ImportFromToml3: obj allocated")
  CALL OK(SIZE(obj) .EQ. 2, "ImportFromToml3: size of obj")
END BLOCK

! Test 2: properties of each table
BLOCK
  CALL OK(obj(1)%ptr%IsMaterialPresent("massDensity"), &
          "ImportFromToml3: fluid1 has massDensity")
  CALL OK(obj(2)%ptr%IsMaterialPresent("viscosity"), &
          "ImportFromToml3: fluid2 has viscosity")
END BLOCK

CALL FluidMaterialDeallocate(obj)
END PROGRAM main
