! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Abstract class for solid mechanics material models

MODULE AbstractSolidMechanicsModel_Class
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: AbstractSolidMechanicsModel_
PUBLIC :: AbstractSolidMechanicsModelPointer_
PUBLIC :: AbstractSolidMechanicsModelDeallocate
PUBLIC :: AbstractSolidMechanicsModelDisplay

!----------------------------------------------------------------------------
!                                              AbstractSolidMechanicsModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Abstract class for solid mechanics material models
!
! This class extends [[AbstractMaterialModel_]].
! It adds a plane stress flag and a plane strain flag.
! Both flags are false by default.
! Child classes must define `GetElasticParam`, `GetC`, `GetInvC` and
! `GetElasticityType`.

TYPE, ABSTRACT, EXTENDS(AbstractMaterialModel_) :: &
  AbstractSolidMechanicsModel_
  PRIVATE
  LOGICAL(LGT) :: isPStress = math%no
  !! true if the model is plane stress
  LOGICAL(LGT) :: isPStrain = math%no
  !! true if the model is plane strain

CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocates the data and resets both flags to false

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content of the model

  ! @GetMethods
  PROCEDURE(obj_GetElasticParam), DEFERRED, PUBLIC, PASS(obj) :: &
    GetElasticParam
  !! Returns the elastic parameters; child classes implement it
  PROCEDURE(obj_GetC), DEFERRED, PUBLIC, PASS(obj) :: GetC
  !! Returns the elastic tangent matrix; child classes implement it
  PROCEDURE(obj_GetInvC), DEFERRED, PUBLIC, PASS(obj) :: GetInvC
  !! Returns the inverse tangent matrix; child classes implement it
  PROCEDURE(obj_GetElasticityType), DEFERRED, PUBLIC, PASS(obj) :: &
    GetElasticityType
  !! Returns the elasticity type; child classes implement it

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: isPlaneStrain => &
    obj_isPlaneStrain
  !! Returns true for a plane strain model
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: isPlaneStress => &
    obj_isPlaneStress
  !! Returns true for a plane stress model

  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetPlaneStress => &
    obj_SetPlaneStress
  !! Sets the plane stress flag
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetPlaneStrain => &
    obj_SetPlaneStrain
  !! Sets the plane strain flag
END TYPE AbstractSolidMechanicsModel_

!----------------------------------------------------------------------------
!                                      AbstractSolidMechanicsModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractSolidMechanicsModel_]]
!
! This type holds one pointer to a solid mechanics model.
! Use it to build arrays of model pointers.

TYPE :: AbstractSolidMechanicsModelPointer_
  CLASS(AbstractSolidMechanicsModel_), POINTER :: ptr => NULL()
  !! pointer to the model, null by default
END TYPE AbstractSolidMechanicsModelPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Deallocates the data of the model
!
! This subroutine deallocates the data of the parent material model.
! It then resets the plane stress and plane strain flags to false.
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/AbstractSolidMechanicsModelDeallocate_test_1.F90)

INTERFACE AbstractSolidMechanicsModelDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractSolidMechanicsModel_), INTENT(INOUT) :: obj
    !! the model
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractSolidMechanicsModelDeallocate

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays the content of the model
!
! This subroutine prints `msg`, the initiation flag, the name of the
! model, and the plane stress and plane strain flags.
!
! A child that overrides `Display` calls it first through the generic
! `AbstractSolidMechanicsModelDisplay`, then prints its own data.
! `AbstractInfinitesimalStrainModel_` does so.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1245).
!   - 2026-12-18: Public as `AbstractSolidMechanicsModelDisplay`, and
!     called by the children; prints the name, not the `Display` of
!     `AbstractMaterialModel_` with a wrong label (#1247).
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/Display_test_1.F90)

INTERFACE AbstractSolidMechanicsModelDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number to print on, the code passes it on to `Display`
  END SUBROUTINE obj_Display
END INTERFACE AbstractSolidMechanicsModelDisplay

!----------------------------------------------------------------------------
!                                                GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-30
! summary:  Returns the elastic parameters of the model
!
! This deferred subroutine returns the elastic parameters of the model.
! Each child class defines it.
! You ask for a parameter by passing its optional argument.
! The tangent matrix `C` and its inverse `invC` are also optional.

ABSTRACT INTERFACE
  SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    IMPORT :: AbstractSolidMechanicsModel_, DFP, I4B
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: shearModulus
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: stiffnessPower
    !! stiffness power
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tangent matrix
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! inverse of the elastic tangent matrix
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC, ncolC, nrowInvC, ncolInvC
    !! number of rows and columns of `C` and `invC` that hold data
  END SUBROUTINE obj_GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns the elastic tangent matrix
!
! This deferred subroutine copies the elastic tangent matrix into `C`.
! Each child class defines it.
! It also returns the number of rows and columns that it filled.

ABSTRACT INTERFACE
  SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    IMPORT :: AbstractSolidMechanicsModel_, DFP, I4B
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elastic tangent matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `C` that hold data
  END SUBROUTINE obj_GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetInvC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns the inverse of the elastic tangent matrix
!
! This deferred subroutine copies the inverse of the elastic tangent
! matrix into `invC`. Each child class defines it.
! It also returns the number of rows and columns that it filled.

ABSTRACT INTERFACE
  SUBROUTINE obj_GetInvC(obj, InvC, nrow, ncol)
    IMPORT :: AbstractSolidMechanicsModel_, DFP, I4B
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! inverse of the elastic tangent matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `invC` that hold data
  END SUBROUTINE obj_GetInvC
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetElasticityType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns the elasticity type of the model
!
! This deferred function returns an integer code for the type of
! elasticity. Each child class defines it.

ABSTRACT INTERFACE
  FUNCTION obj_GetElasticityType(obj) RESULT(Ans)
    IMPORT :: AbstractSolidMechanicsModel_, I4B
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    INTEGER(I4B) :: ans
    !! elasticity type code
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                                  isPlaneStress@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns true for a plane stress model
!
! This function returns the plane stress flag of the model.
! The flag is false until you call `SetPlaneStress`.
!
! Changes:
!   - 2026-12-18: [START] and [END] debug messages (#1248).
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_1.F90)
! - [test 2](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_2.F90)
!   debug messages
!
! See also: [[AbstractSolidMechanicsModel_:SetPlaneStress]],
! [[AbstractSolidMechanicsModel_:isPlaneStrain]]

INTERFACE
  MODULE FUNCTION obj_isPlaneStress(obj) RESULT(ans)
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    LOGICAL(LGT) :: ans
    !! true for a plane stress model
  END FUNCTION obj_isPlaneStress
END INTERFACE

!----------------------------------------------------------------------------
!                                                   isPlaneStrain@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns true for a plane strain model
!
! This function returns the plane strain flag of the model.
! The flag is false until you call `SetPlaneStrain`.
!
! Changes:
!   - 2026-12-18: [START] and [END] debug messages (#1248).
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStrain_test_1.F90)
! - [test 2](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_2.F90)
!   debug messages
!
! See also: [[AbstractSolidMechanicsModel_:SetPlaneStrain]],
! [[AbstractSolidMechanicsModel_:isPlaneStress]]

INTERFACE
  MODULE FUNCTION obj_isPlaneStrain(obj) RESULT(ans)
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! the model
    LOGICAL(LGT) :: ans
    !! true for a plane strain model
  END FUNCTION obj_isPlaneStrain
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetPlaneStress@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the plane stress flag of the model
!
! This subroutine sets the plane stress flag to `VALUE`.
! A 2D model is either plane stress or plane strain, so `VALUE = .TRUE.`
! also sets the plane strain flag to false. `VALUE = .FALSE.` does not
! change the plane strain flag. With both flags false the model is 3D.
!
! Changes:
!   - 2026-12-18: `.TRUE.` clears the plane strain flag (#1246).
!   - 2026-12-18: [START] and [END] debug messages (#1248).
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_1.F90)
! - [test 2](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStrain_test_2.F90)
!   the two flags are never both true
! - [test 3](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_2.F90)
!   debug messages
!
! See also: [[AbstractSolidMechanicsModel_:isPlaneStress]],
! [[AbstractSolidMechanicsModel_:SetPlaneStrain]]

INTERFACE
  MODULE SUBROUTINE obj_SetPlaneStress(obj, VALUE)
    CLASS(AbstractSolidMechanicsModel_), INTENT(INOUT) :: obj
    !! the model
    LOGICAL(LGT), INTENT(IN) :: VALUE
    !! the new plane stress flag
  END SUBROUTINE obj_SetPlaneStress
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetPlaneStrain@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the plane strain flag of the model
!
! This subroutine sets the plane strain flag to `VALUE`.
! A 2D model is either plane stress or plane strain, so `VALUE = .TRUE.`
! also sets the plane stress flag to false. `VALUE = .FALSE.` does not
! change the plane stress flag. With both flags false the model is 3D.
!
! Changes:
!   - 2026-12-18: `.TRUE.` clears the plane stress flag (#1246).
!   - 2026-12-18: [START] and [END] debug messages (#1248).
!
! Examples
!
! - [test 1](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStrain_test_1.F90)
! - [test 2](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStrain_test_2.F90)
!   the two flags are never both true
! - [test 3](|classes|AbstractSolidMechanicsModel/examples/SetPlaneStress_test_2.F90)
!   debug messages
!
! See also: [[AbstractSolidMechanicsModel_:isPlaneStrain]],
! [[AbstractSolidMechanicsModel_:SetPlaneStress]]

INTERFACE
  MODULE SUBROUTINE obj_SetPlaneStrain(obj, VALUE)
    CLASS(AbstractSolidMechanicsModel_), INTENT(INOUT) :: obj
    !! the model
    LOGICAL(LGT), INTENT(IN) :: VALUE
    !! the new plane strain flag
  END SUBROUTINE obj_SetPlaneStrain
END INTERFACE

END MODULE AbstractSolidMechanicsModel_Class
