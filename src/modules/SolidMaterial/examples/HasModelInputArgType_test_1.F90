!> author: Shion Shimizu
! date: 2026-12-06
! summary: Kind of argument of the inputs of the model
!
! A material with E as a function of space has an input of `argType`
! Space. A constant material and a material without a model have none.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/model_props.toml"
TYPE(SolidMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="spaceE", filename=filename)
CALL OK(obj%HasModelInputArgType(TypeFieldOpt%space) .AND. &
        obj%HasModelInputArgType(TypeFieldOpt%constant) .AND. &
        .NOT. obj%HasModelInputArgType(TypeFieldOpt%time), &
        "HasModelInputArgType: space and constant")

CALL obj%ImportFromToml(tomlName="constant", filename=filename)
CALL OK(.NOT. obj%HasModelInputArgType(TypeFieldOpt%space), &
        "HasModelInputArgType: constant only")

CALL obj%ImportFromToml(tomlName="noModel", filename=filename)
CALL OK(.NOT. obj%HasModelInputArgType(TypeFieldOpt%constant), &
        "HasModelInputArgType: no model")

CALL obj%DEALLOCATE()
END PROGRAM main
