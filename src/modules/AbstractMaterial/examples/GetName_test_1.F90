!> author: Shion Shimizu
! date: 2026-12-04
! summary: Get the name of a material
!
! The name is empty before it is set; `Initiate` and `SetName` set it, and
! `Deallocate` clears it. A solid material stands for the abstract class.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

CALL OK(obj%GetName() .EQ. "", "GetName: empty before Initiate")

CALL obj%Initiate(name="steel")
CALL OK(obj%GetName() .EQ. "steel", "GetName: name of Initiate")

CALL obj%SetName("rubber")
CALL OK(obj%GetName() .EQ. "rubber", "GetName: name of SetName")

CALL obj%DEALLOCATE()
CALL OK(obj%GetName() .EQ. "", "GetName: empty after Deallocate")
END PROGRAM main
