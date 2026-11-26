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

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Abstract class of infinitesimal strain elastic models
!
! [[AbstractInfinitesimalStrainElasticModel_]] is the parent of the elastic
! models of the infinitesimal strain contract
! [[AbstractInfinitesimalStrainModel_]]. An elastic model has no internal
! variables and no plastic strain. Its stress follows from the strain.
!
! An elastic model is also the elastic part of an elastoplastic model
! ([[AbstractAdditiveElastoPlasticModel_]]). The elastoplastic model keeps
! the parameters of its elastic model at the start of its `props`. It asks
! the elastic model for the tangent, the compliance and the reference
! moduli of these parameters.
!
! Elastic models of finite strain do not extend this class. They belong
! to a contract that a kernel drives with the deformation gradient.

MODULE AbstractInfinitesimalStrainElasticModel_Class
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractInfinitesimalStrainElasticModel_
PUBLIC :: InfinitesimalStrainElasticModelPointer_

!----------------------------------------------------------------------------
!                                     AbstractInfinitesimalStrainElasticModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Abstract class of infinitesimal strain elastic models

TYPE, ABSTRACT, EXTENDS(AbstractInfinitesimalStrainModel_) :: &
  AbstractInfinitesimalStrainElasticModel_

CONTAINS

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  !! Number of internal variables, zero
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  !! Name of an internal variable, empty

  ! Deferred methods
  PROCEDURE(obj_GetElasticCompliance), DEFERRED, PUBLIC, PASS(obj) :: &
    GetElasticCompliance
  !! Elastic compliance of the parameters of a point
END TYPE AbstractInfinitesimalStrainElasticModel_

!----------------------------------------------------------------------------
!                                     InfinitesimalStrainElasticModelPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Pointer to an infinitesimal strain elastic model

TYPE :: InfinitesimalStrainElasticModelPointer_
  CLASS(AbstractInfinitesimalStrainElasticModel_), POINTER :: ptr => NULL()
  !! pointer to the model
END TYPE InfinitesimalStrainElasticModelPointer_

!----------------------------------------------------------------------------
!                                                 GetTotalInternal@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of internal variables, zero
!
! An elastic model has no internal variables.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainElasticModel/examples/GetTotalInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of internal variables, zero
  END FUNCTION obj_GetTotalInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetInternalName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an internal variable, empty
!
! An elastic model has no internal variables, so the name is empty.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainElasticModel/examples/GetInternalName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    CHARACTER(:), ALLOCATABLE :: ans
    !! name, always empty
  END FUNCTION obj_GetInternalName
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetElasticCompliance
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the parameters of a point
!
! Returns the 3D inverse of the elastic tangent of `GetElasticTangent`,
! with engineering shear strains. An elastoplastic model uses it to get
! the elastic strain from a stress.

ABSTRACT INTERFACE
  PURE SUBROUTINE obj_GetElasticCompliance(obj, props, invCe)
    IMPORT :: AbstractInfinitesimalStrainElasticModel_, DFP
    CLASS(AbstractInfinitesimalStrainElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: invCe(6, 6)
    !! elastic compliance (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticCompliance
END INTERFACE

END MODULE AbstractInfinitesimalStrainElasticModel_Class
