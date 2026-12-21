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

MODULE UStfemAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: UStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                           UStfemAlgorithm2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary: Displacement based time discontinuous Galerkin algorithm
!
! This type holds the coefficients of the displacement based space-time
! finite element algorithm. It uses a time discontinuous Galerkin
! method in time.
!
! The type adds no components. All data lives in the parent type
! [[AbstractStfemAlgorithm2_]], including the matrices `kt` and `mt`,
! the coefficients `massMatCoeff`, `dampMatCoeff`, `stiffMatCoeff` and
! `forceCoeff`, and the update coefficients `dis`, `vel` and `acc`.
!
! The unknowns `sol` are the nodal displacements of the time element.
! The type overrides one method, `Initiate`. It fills the data from the
! shape functions of a time element.
!
! Examples
!
! - [test 1](|classes|UStfemAlgorithm2/examples/UStfemAlgorithm2_test_1.F90)
!
! See also: [[UStfemAlgorithm2_Class:obj_Initiate]]

TYPE, EXTENDS(AbstractStfemAlgorithm2_) :: UStfemAlgorithm2_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Fills the coefficients from the time shape data
END TYPE UStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Initiate UStfemAlgorithm2
!
! Builds all coefficients of the algorithm from the shape functions of
! one time element. It first calls [[AbstractStfemAlgorithm2_:Initiate]]
! of the parent. The parent stores `scalingOpt` and `dt`, allocates the
! data and computes `kt`, `mt` and their inverses. This routine then
! computes the scaled coefficients and sets the zero flags.
!
! The number of time nodes is `elemsd%nns`. The matrices `kt` and `mt`
! have this size in each direction.
!
! The option `scalingOpt` selects the scaling of the coefficients.
!
! - `"K"` multiplies the system by the inverse of `kt`.
! - `"I"` uses the identity as the coefficient of the force.
! - `"M"` makes the coefficient of the mass matrix the identity.
!
! The letter may be in lower case. In debug builds, any other letter
! raises an error; the routine then computes nothing and leaves the
! object not initiated. Release builds do not check the letter and use
! `"M"` for an unknown one.
!
! The coefficient vectors have `nnt + 3` entries. With `x = [un, vn, an,
! sol(1), ..., sol(nnt)]`, a quantity is the dot product with `x`. `Tn`
! is the vector of shape functions at `tn`. The velocity in the element
! is the projection `kt_inv (mt sol - Tn un)`. These coefficients do not
! depend on `scalingOpt`:
!
! - `jumpDis`: `u(tn+) - un = Tn . sol - un`.
! - `jumpVel`: `v(tn+) - vn`, with `v` the projected velocity.
! - `initialGuess = [1, 0, 0, ...]`: every nodal displacement starts
!   at `un`.
!
! @note
! If `scalingOpt` is absent, `obj%scalingOpt` keeps its current value.
! The initial value is `"M"`.
! @endnote
!
! `fe` and `alpha` are not used. They are in the interface because the
! parent has them.
!
! Changes:
!
!   - 2026-12-19: Fills `disQP`, `velQP`, `testQP` (#1775),
!     `stvel_*` (`vNodal = kt_inv (mt sol - Tn u0)`) and `stdisp_*`
!     (`uNodal = sol`) (#1788).
!   - 2026-12-19: Calls the `Initiate` of the parent for `kt`, `mt`,
!     their inverses and the check of `scalingOpt`. It stores `dt`. New
!     optional arguments `fe` and `alpha`, not used (#1771).
!   - 2026-12-18: In debug builds, an unknown `scalingOpt` is an error
!     and leaves the object not initiated. Before, it gave the scaling
!     `"M"` without a message. Release builds do not check it (#1713).
!   - 2026-12-18: Computes `jumpDis`, `jumpVel` and `initialGuess`.
!     Before, they were zero.
!
! Examples
!
! - [test 1](|classes|UStfemAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|UStfemAlgorithm2/examples/Initiate_test_2.F90)
!   unknown `scalingOpt`
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt, &
                                 fe, alpha)
    CLASS(UStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object to fill
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element, with `elemsd%nns` nodes
    !! `facetElemsd`: shape data at the two end points of the element
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option: `"K"`, `"I"` or `"M"`, in upper or lower case
    !! default: the current `obj%scalingOpt`, which starts as `"M"`
    CLASS(AbstractOneDimFE_), OPTIONAL, INTENT(INOUT) :: fe
    !! time element, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! method parameter, not used
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UStfemAlgorithm2_Class
