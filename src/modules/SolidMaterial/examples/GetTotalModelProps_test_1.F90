!> author: Shion Shimizu
! date: 2026-12-06
! summary: Number of parameters of the model of a solid material
!
! Linear elasticity has 2 parameters [K, G], von Mises 5; a material
! without a model has none.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/model_props.toml"
TYPE(SolidMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="constant", filename=filename)
CALL OK(obj%GetTotalModelProps() .EQ. 2, "GetTotalModelProps: elastic")

CALL obj%ImportFromToml(tomlName="plastic", filename=filename)
CALL OK(obj%GetTotalModelProps() .EQ. 5, "GetTotalModelProps: von Mises")

CALL obj%ImportFromToml(tomlName="noModel", filename=filename)
CALL OK(obj%GetTotalModelProps() .EQ. 0, "GetTotalModelProps: no model")

CALL obj%DEALLOCATE()
END PROGRAM main
