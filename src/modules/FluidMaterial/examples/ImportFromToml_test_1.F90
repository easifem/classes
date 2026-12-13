!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a fluid material from a toml table
!
! The toml file FluidMaterial_test.toml is parsed into a table. Its
! sub-table [fluid] is passed to ImportFromToml(table)
! (obj_ImportFromToml1). The call deallocates the object first.
!
! The table has no stressStrainModel key, so no model is created.
!
! The tests check:
!
! - the sub-table [fluid] is found,
! - the properties of the table are present,
! - the model created before the import is removed.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(FluidMaterial_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
CLASS(AbstractFluidMechanicsModel_), POINTER :: model
INTEGER(I4B) :: origin, stat

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(name="old", stressStrainModel="NewtonianFluidModel")

CALL GetValue(table=table, filename="./FluidMaterial_test.toml")
node => NULL()
CALL toml_get(table, "fluid", node, origin=origin, &
              requested=.FALSE., stat=stat)

! Test 1: the sub-table was found
BLOCK
  CALL OK(ASSOCIATED(node), "ImportFromToml1: [fluid] found")
END BLOCK

CALL obj%ImportFromToml(table=node)

! Test 2: properties of the table
BLOCK
  CALL OK(obj%IsMaterialPresent("massDensity"), &
          "ImportFromToml1: massDensity present")
  CALL OK(obj%IsMaterialPresent("viscosity"), &
          "ImportFromToml1: viscosity present")
END BLOCK

! Test 3: no stressStrainModel key, the old model is removed
BLOCK
  model => obj%GetStressStrainModelPointer()
  CALL OK(.NOT. ASSOCIATED(model), "ImportFromToml1: no model")
END BLOCK

model => NULL()
node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
END PROGRAM main
