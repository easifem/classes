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

MODULE UStfemAlgorithm1_Class
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: UStfemAlgorithm1_

!----------------------------------------------------------------------------
!                                                           UStfemAlgorithm1_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Space-time algorithm for a first order system with the
!   nodal values as unknowns
!
! This type holds the coefficients of the U form of the space-time
! finite element algorithm for `M du/dt + K u = F`. The unknowns `sol`
! are the coefficients `U` of `u_h` in the time basis of the element.
! With the notation of [[AbstractStfemAlgorithm1_]], the U form is
!
! `(mt x M + kt x K) U = F_st + b x (M u0)`.
!
! The kernel solves `S` times this system, where `S` depends on
! `scalingOpt`. The discrete rate is `V = kt_inv (mt U - b u0)`.
!
! The type adds no components. All data lives in the parent type. The
! type overrides one method, `Initiate`.
!
! Examples
!
! - [test 1](|classes|UStfemAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_]], [[VStfemAlgorithm1_]]

TYPE, EXTENDS(AbstractStfemAlgorithm1_) :: UStfemAlgorithm1_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Fills the coefficients from the time shape data
END TYPE UStfemAlgorithm1_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Fills the coefficients of the U form from the time shape data
!
! This routine first calls [[AbstractStfemAlgorithm1_:Initiate]] of the
! parent. The parent stores `scalingOpt` and `dt`, allocates the data
! and computes `kt`, `mt` and their inverses. This routine then
! computes the scaled coefficients, the update coefficients and the
! values at the quadrature points, and sets the zero flags.
!
! The option `scalingOpt` selects the left factor `S` of the system.
! `forceCoeff` is `S`, `massMatCoeff` is `S mt`, `stiffMatCoeff` is
! `S kt`, `rhs_m_u1` is `S b` and `rhs_k_u1` is zero.
!
! - `"M"`: `S = mt_inv`, so `massMatCoeff` is the identity.
! - `"K"`: `S = kt_inv`, so `stiffMatCoeff` is the identity.
! - `"I"`: `S` is the identity.
!
! The letter may be in lower case. In debug builds, any other letter
! raises an error; the routine then computes nothing and leaves the
! object not initiated. Release builds do not check the letter and use
! `"M"` for an unknown one.
!
! With `x = [u0, v0, U(1), ..., U(nnt)]`, `b = T(tn+)` and
! `e = T(tn+1)`, the update coefficients do not depend on `scalingOpt`:
!
! - `dis`: `u(tn+1) = e . U`.
! - `vel`: `v(tn+1) = e . kt_inv (mt U - b u0)`.
! - `jumpDis`: `u(tn+) - u0 = b . U - u0`.
! - `initialGuess = [1, 0, 0, ...]`: every entry of `U` starts at `u0`.
! - `stdisp_sol` is the identity and `stdisp_u0` is zero.
! - `stvel_sol = kt_inv mt` and `stvel_u0 = -kt_inv b`.
!
! @note
! If `scalingOpt` is absent, `obj%scalingOpt` keeps its current value.
! The initial value is `"M"`.
! @endnote
!
! Examples
!
! - [test 1](|classes|UStfemAlgorithm1/examples/Initiate_test_1.F90)
!   values for order 1
! - [test 2](|classes|UStfemAlgorithm1/examples/Initiate_test_2.F90)
!   one step of `du/dt = -u lambda`, orders 1 to 3
!
! See also: [[AbstractStfemAlgorithm1_:Initiate]],
! [[VStfemAlgorithm1_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt)
    CLASS(UStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object to fill
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option: "M", "K" or "I", in upper or lower case;
    !! default is the current `obj%scalingOpt`, which starts as "M"
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UStfemAlgorithm1_Class
