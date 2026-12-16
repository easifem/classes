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

MODULE AbstractBasis_Class
USE AbstractFunction_Class, ONLY: AbstractFunction1D_
USE AbstractFunction_Class, ONLY: AbstractFunction2D_
USE AbstractFunction_Class, ONLY: AbstractFunction3D_
USE AbstractFunction_Class, ONLY: AbstractFunctionND_
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                          AbstractBasis1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract base type of basis functions of one variable.
!
! `AbstractBasis1D_` extends `AbstractFunction1D_` with an integer
! identifier `uid`. It is abstract. Child types, such as monomials,
! supply the evaluation methods.
!
! The type adds the binding `DEALLOCATE`, which resets `uid` and the
! parent data.
!
! See also: [[AbstractBasis1DDeallocate]]

TYPE, ABSTRACT, EXTENDS(AbstractFunction1D_) :: AbstractBasis1D_
  INTEGER(I4B) :: uid = 0
  !! identifier of the basis; 0 means not set
CONTAINS
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate1
  !! Resets `uid` and the parent data
END TYPE AbstractBasis1D_

TYPE :: AbstractBasis1DPointer_
  CLASS(AbstractBasis1D_), POINTER :: ptr => NULL()
  !! pointer to a basis
END TYPE AbstractBasis1DPointer_

PUBLIC :: AbstractBasis1D_
PUBLIC :: AbstractBasis1DPointer_

!----------------------------------------------------------------------------
!                                                        AbstractBasis2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract base type of basis functions of two variables.
!
! `AbstractBasis2D_` extends `AbstractFunction2D_` with an integer
! identifier `uid`. It is abstract. Child types, such as monomials,
! supply the evaluation methods.
!
! The type adds the binding `DEALLOCATE`, which resets `uid` and the
! parent data.
!
! See also: [[AbstractBasis2DDeallocate]]

TYPE, ABSTRACT, EXTENDS(AbstractFunction2D_) :: AbstractBasis2D_
  INTEGER(I4B) :: uid = 0
  !! identifier of the basis; 0 means not set
CONTAINS
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate2
  !! Resets `uid` and the parent data
END TYPE AbstractBasis2D_

TYPE :: AbstractBasis2DPointer_
  CLASS(AbstractBasis2D_), POINTER :: ptr => NULL()
  !! pointer to a basis
END TYPE AbstractBasis2DPointer_

PUBLIC :: AbstractBasis2D_
PUBLIC :: AbstractBasis2DPointer_

!----------------------------------------------------------------------------
!                                                        AbstractBasis3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract base type of basis functions of three variables.
!
! `AbstractBasis3D_` extends `AbstractFunction3D_` with an integer
! identifier `uid`. It is abstract. Child types, such as monomials,
! supply the evaluation methods.
!
! The type adds the binding `DEALLOCATE`, which resets `uid` and the
! parent data.
!
! See also: [[AbstractBasis3DDeallocate]]

TYPE, ABSTRACT, EXTENDS(AbstractFunction3D_) :: AbstractBasis3D_
  INTEGER(I4B) :: uid = 0
  !! identifier of the basis; 0 means not set
CONTAINS
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate3
  !! Resets `uid` and the parent data
END TYPE AbstractBasis3D_

TYPE :: AbstractBasis3DPointer_
  CLASS(AbstractBasis3D_), POINTER :: ptr => NULL()
  !! pointer to a basis
END TYPE AbstractBasis3DPointer_

PUBLIC :: AbstractBasis3D_
PUBLIC :: AbstractBasis3DPointer_

!----------------------------------------------------------------------------
!                                                        AbstractBasisND_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract base type of basis functions of any number of variables.
!
! `AbstractBasisND_` extends `AbstractFunctionND_` with an integer
! identifier `uid`. It is abstract. Child types supply the evaluation
! methods.
!
! The type adds the binding `DEALLOCATE`, which resets `uid` and the
! parent data.
!
! See also: [[AbstractBasisNDDeallocate]]

TYPE, ABSTRACT, EXTENDS(AbstractFunctionND_) :: AbstractBasisND_
  INTEGER(I4B) :: uid = 0
  !! identifier of the basis; 0 means not set
CONTAINS
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_DeallocateN
  !! Resets `uid` and the parent data
END TYPE AbstractBasisND_

TYPE :: AbstractBasisNDPointer_
  CLASS(AbstractBasisND_), POINTER :: ptr => NULL()
  !! pointer to a basis
END TYPE AbstractBasisNDPointer_

PUBLIC :: AbstractBasisND_
PUBLIC :: AbstractBasisNDPointer_

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets an `AbstractBasis1D_` object.
!
! Sets `uid` to 0. It also resets the parent part of `obj`.
! This sets `varname` to an empty string.
!
! The data of child types stays unchanged.
!
! Examples
!
! - [test 1](|classes|AbstractBasis/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractBasis1D_]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate1(obj)
    CLASS(AbstractBasis1D_), INTENT(INOUT) :: obj
    !! the basis to reset
  END SUBROUTINE func_Deallocate1
END INTERFACE

INTERFACE AbstractBasis1DDeallocate
  MODULE PROCEDURE func_Deallocate1
END INTERFACE AbstractBasis1DDeallocate

PUBLIC :: AbstractBasis1DDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets an `AbstractBasis2D_` object.
!
! Sets `uid` to 0. It also resets the parent part of `obj`.
! This sets both entries of `varname` to empty strings.
!
! The data of child types stays unchanged.
!
! Examples
!
! - [test 2](|classes|AbstractBasis/examples/Deallocate_test_2.F90)
!
! See also: [[AbstractBasis2D_]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate2(obj)
    CLASS(AbstractBasis2D_), INTENT(INOUT) :: obj
    !! the basis to reset
  END SUBROUTINE func_Deallocate2
END INTERFACE

INTERFACE AbstractBasis2DDeallocate
  MODULE PROCEDURE func_Deallocate2
END INTERFACE AbstractBasis2DDeallocate

PUBLIC :: AbstractBasis2DDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets an `AbstractBasis3D_` object.
!
! Sets `uid` to 0. It also resets the parent part of `obj`.
! This sets the three entries of `varname` to empty strings.
!
! The data of child types stays unchanged.
!
! Examples
!
! - [test 3](|classes|AbstractBasis/examples/Deallocate_test_3.F90)
!
! See also: [[AbstractBasis3D_]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate3(obj)
    CLASS(AbstractBasis3D_), INTENT(INOUT) :: obj
    !! the basis to reset
  END SUBROUTINE func_Deallocate3
END INTERFACE

INTERFACE AbstractBasis3DDeallocate
  MODULE PROCEDURE func_Deallocate3
END INTERFACE AbstractBasis3DDeallocate

PUBLIC :: AbstractBasis3DDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets an `AbstractBasisND_` object.
!
! Sets `uid` to 0. It also resets the parent part of `obj`.
! This deallocates `varname` if it is allocated.
!
! The data of child types stays unchanged.
!
! See also: [[AbstractBasisND_]]

INTERFACE
  MODULE SUBROUTINE func_DeallocateN(obj)
    CLASS(AbstractBasisND_), INTENT(INOUT) :: obj
    !! the basis to reset
  END SUBROUTINE func_DeallocateN
END INTERFACE

INTERFACE AbstractBasisNDDeallocate
  MODULE PROCEDURE func_DeallocateN
END INTERFACE AbstractBasisNDDeallocate

PUBLIC :: AbstractBasisNDDeallocate

END MODULE AbstractBasis_Class
