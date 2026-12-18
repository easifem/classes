!> author: Shion Shimizu
! date: 2026-12-18
! summary: Each factory raises [START] and [END] in a debug build
!
! In a debug build every routine raises a [START] and an [END]
! information message. The test counts the information messages of one
! call of each factory of MaterialFactory: two per factory, four for
! SolidMechanicsModelFactory, which calls InfinitesimalStrainModelFactory.
! A release build raises none.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: FluidMaterialFactory
USE MaterialFactory, ONLY: FluidMechanicsModelFactory
USE MaterialFactory, ONLY: InfinitesimalStrainModelFactory
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
USE MaterialFactory, ONLY: PorousMaterialFactory
USE MaterialFactory, ONLY: SolidMaterialFactory
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: two = 2
#else
INTEGER(I4B), PARAMETER :: two = 0
#endif

CLASS(AbstractInfinitesimalStrainModel_), POINTER :: strainModel
CLASS(AbstractSolidMechanicsModel_), POINTER :: solidModel
CLASS(AbstractFluidMechanicsModel_), POINTER :: fluidModel
CLASS(AbstractSolidMechanicsModel_), POINTER :: poroModel
CLASS(SolidMaterial_), POINTER :: solid
CLASS(FluidMaterial_), POINTER :: fluid
CLASS(PorousMaterial_), POINTER :: porous
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

n = e%GetCounter(EXCEPTION_INFORMATION)
strainModel => InfinitesimalStrainModelFactory("linearElastic")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "InfinitesimalStrainModelFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
solidModel => SolidMechanicsModelFactory("linearElastic")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. 2 * two, &
        "SolidMechanicsModelFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
fluidModel => FluidMechanicsModelFactory("newtonianFluid")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "FluidMechanicsModelFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
poroModel => PoroMechanicsModelFactory("linearPoroElastic")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "PoroMechanicsModelFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
solid => SolidMaterialFactory("solid")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "SolidMaterialFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
fluid => FluidMaterialFactory("fluid")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "FluidMaterialFactory")

n = e%GetCounter(EXCEPTION_INFORMATION)
porous => PorousMaterialFactory("porous")
CALL OK(e%GetCounter(EXCEPTION_INFORMATION) - n .EQ. two, &
        "PorousMaterialFactory")

DEALLOCATE (strainModel, solidModel, fluidModel, poroModel)
DEALLOCATE (solid, fluid, porous)

END PROGRAM main
