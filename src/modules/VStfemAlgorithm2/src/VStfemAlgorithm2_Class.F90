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

MODULE VStfemAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: VStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                           VStfemAlgorithm2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary: Time discontinuous Galerkin algorithm with velocity unknowns
!
! This type holds the time-integration coefficients of a space-time finite
! element algorithm. The unknowns are the velocity values at the time
! nodes of one time element.
!
! The type adds no components to [[AbstractStfemAlgorithm2_]].
! Call `Initiate` before use. It fills the matrices `kt` and `mt`, the
! arrays `dis`, `vel` and `acc`, and the coefficients `massMatCoeff`,
! `dampMatCoeff`, `stiffMatCoeff` and `forceCoeff`.
!
! Examples
!
! - [test 1](|classes|VStfemAlgorithm2/examples/Initiate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_]]

TYPE, EXTENDS(AbstractStfemAlgorithm2_) :: VStfemAlgorithm2_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the algorithm from the time shape data
END TYPE VStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                                Set@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Initiates the algorithm from the time shape data
!
! This routine sets up `obj` for one time element.
!
! 1. It calls [[AbstractStfemAlgorithm2_:Initiate]] of the parent. The
!    parent stores `scalingOpt` and `dt`, sets `nrow` and `ncol` to the
!    number of time nodes `elemsd%nns`, allocates the data and computes
!    `kt`, `mt` and their inverses. It marks `obj` as initiated.
! 2. It computes the coefficients for the chosen scaling.
! 3. It sets the zero flags of the coefficients.
!
! The scaling multiplies the equation from the left by a matrix. The
! option `scalingOpt` selects it. The matrix is stored in `forceCoeff`,
! because it also multiplies the external force. The solution does not
! depend on the scaling.
!
! - `"M"` uses the inverse of `mt`, so `massMatCoeff` is the identity.
!   This is the default.
! - `"K"` uses `kt^{-1} mt kt^{-1}`, so `stiffMatCoeff` is the identity.
! - `"I"` uses the identity matrix, so `forceCoeff` is the identity.
!
! The routine converts a lower case letter to upper case. In debug
! builds, any other letter raises an error; the routine then computes
! nothing and leaves the object not initiated. Release builds do not
! check the letter and use `"M"` for an unknown one.
!
! If `scalingOpt` is absent, `obj%scalingOpt` keeps its current value.
! A new object has the value `"M"`.
!
! The unknowns `sol` are the nodal velocities. The coefficient vectors
! have `nnt + 3` entries. With `x = [un, vn, an, sol(1), ...,
! sol(nnt)]`, a quantity is the dot product with `x`. `Tn` is the
! vector of shape functions at `tn`. The displacement in the element is
! `T . mt_inv (Tn un + kt sol)`. These coefficients do not depend on
! `scalingOpt`:
!
! - `jumpVel`: `v(tn+) - vn = Tn . sol - vn`.
! - `jumpDis`: `u(tn+) - un`, with `u` the displacement above.
! - `initialGuess = [0, 1, 0, ...]`: every nodal velocity starts at
!   `vn`.
!
! `fe` and `alpha` are not used. They are in the interface because the
! parent has them.
!
! Changes:
!
!   - 2026-12-19: Fills `disQP`, `velQP`, `testQP` (#1775),
!     `stvel_*` (`vNodal = sol`) and `stdisp_*`
!     (`uNodal = mt_inv (Tn u0 + kt sol)`) (#1788).
!   - 2026-12-19: Calls the `Initiate` of the parent for `kt`, `mt`,
!     their inverses and the check of `scalingOpt`. It stores `dt`. New
!     optional arguments `fe` and `alpha`, not used (#1771).
!   - 2026-12-17: the scaling `"K"` also scales `forceCoeff` with
!     `kt^{-1} mt kt^{-1}`; before, it used `kt^{-1}`
!   - 2026-12-18: In debug builds, an unknown `scalingOpt` is an error
!     and leaves the object not initiated. Before, it gave the scaling
!     `"M"` without a message. Release builds do not check it (#1713).
!   - 2026-12-18: `acc(1:3)` is set to zero. Before, `acc(1)` was
!     computed and could hold round-off.
!   - 2026-12-18: Computes `jumpDis`, `jumpVel` and `initialGuess`.
!     Before, they were zero.
!
! Examples
!
! - [test 1](|classes|VStfemAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|VStfemAlgorithm2/examples/Initiate_test_2.F90)
!   unknown `scalingOpt`

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt, &
                                 fe, alpha)
    CLASS(VStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm to initiate
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! shape data of the time element and of its facets
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option, "M", "K" or "I"; default is the current value
    CLASS(AbstractOneDimFE_), OPTIONAL, INTENT(INOUT) :: fe
    !! time element, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! method parameter, not used
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE VStfemAlgorithm2_Class
