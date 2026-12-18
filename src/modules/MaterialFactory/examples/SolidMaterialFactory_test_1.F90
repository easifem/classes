!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create solid, fluid and porous materials from their names
!
! The three material factories: each known name gives a material. An
! unknown name gives a null pointer and, in debug builds, raises one
! error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: FluidMaterialFactory
USE MaterialFactory, ONLY: PorousMaterialFactory
USE MaterialFactory, ONLY: SolidMaterialFactory
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

! an unknown name is an error in debug builds only
#ifdef DEBUG_VER
INTEGER, PARAMETER :: one = 1
#else
INTEGER, PARAMETER :: one = 0
#endif

CALL e%SetQuietMode(math%yes)

! Test 1: known names
CALL TestKnownNames()

! Test 2: unknown names
CALL TestUnknownNames()

CONTAINS

!> Each known name gives a material

SUBROUTINE TestKnownNames()
  CLASS(SolidMaterial_), POINTER :: solid
  CLASS(FluidMaterial_), POINTER :: fluid
  CLASS(PorousMaterial_), POINTER :: porous

  solid => SolidMaterialFactory("solidMaterial")
  fluid => FluidMaterialFactory("fluidMaterial")
  porous => PorousMaterialFactory("porousMaterial")
  CALL OK(ASSOCIATED(solid) .AND. ASSOCIATED(fluid) .AND. &
          ASSOCIATED(porous), "material factories: known names")
  DEALLOCATE (solid, fluid, porous)
END SUBROUTINE TestKnownNames

!> Each unknown name raises an error and gives a null pointer

SUBROUTINE TestUnknownNames()
  CLASS(SolidMaterial_), POINTER :: solid
  CLASS(FluidMaterial_), POINTER :: fluid
  CLASS(PorousMaterial_), POINTER :: porous
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  solid => SolidMaterialFactory("rock")
  fluid => FluidMaterialFactory("water")
  porous => PorousMaterialFactory("sand")
  CALL OK(.NOT. (ASSOCIATED(solid) .OR. ASSOCIATED(fluid) .OR. &
                 ASSOCIATED(porous)) .AND. &
          e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 3 * one, &
          "material factories: unknown names")
  CALL e%SetStopOnError(math%yes)
END SUBROUTINE TestUnknownNames
END PROGRAM main
