!> author: Shion Shimizu
! date: 2026-12-21
! summary: Is the function of one of the properties of this kind of
!   argument
!
! AbstractMaterial_ is abstract. The test uses an empty child type with
! a constant property "rho" and a property "E" that is a function of
! space.
!
! The tests check that HasPropArgType:
!
! - is true for Space with ["E"], false with ["rho"],
! - is true for Constant with ["rho"],
! - is true for Space with ["rho", "E"] (one of them is enough),
! - is false for Time with ["rho", "E"].

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj
TYPE(UserFunction_), POINTER :: func

CALL e%SetQuietMode(math%yes)
CALL AbstractMaterialInitiate(obj, name="steel")

CALL obj%AddMaterial(name="rho")
func => obj%GetMaterialPointer("rho")
CALL func%Initiate(name="rho", returnType=fevaropt%scalar, &
                   argType=fevaropt%constant)
CALL func%SetScalarConstantVal(val=7850.0_DFP)

CALL obj%AddMaterial(name="E")
func => obj%GetMaterialPointer("E")
CALL func%Initiate(name="E", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=2)
func => NULL()

! Test 1: one property
BLOCK
  CALL OK(obj%HasPropArgType([String("E")], fevaropt%space), &
          "HasPropArgType: E is a function of space")
  CALL OK(.NOT. obj%HasPropArgType([String("rho")], fevaropt%space), &
          "HasPropArgType: rho is not a function of space")
  CALL OK(obj%HasPropArgType([String("rho")], fevaropt%constant), &
          "HasPropArgType: rho is a constant")
END BLOCK

! Test 2: several properties, one of them is enough
BLOCK
  CALL OK(obj%HasPropArgType([String("rho"), String("E")], &
                             fevaropt%space), &
          "HasPropArgType: one of rho, E is a function of space")
  CALL OK(.NOT. obj%HasPropArgType([String("rho"), String("E")], &
                                   fevaropt%time), &
          "HasPropArgType: none of rho, E depends on time")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
