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

MODULE LCVStfemAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: LCVStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                        LCVStfemAlgorithm2_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Velocity based space-time algorithm with a weighted kinematic
!   relation
!
! The unknowns `sol` are the velocity values at the time nodes of one
! time element. The displacement follows from the velocity through the
! kinematic relation `du/dt = v`. The parameter `alpha` selects how the
! relation is imposed:
!
! - `alpha = 1` ("UV"): the relation holds in the weak sense. Both the
!   displacement and the velocity jump at `tn`. This gives the same
!   coefficients as `VStfemAlgorithm2_`.
! - `alpha = 0` ("V"): `u` is the exact integral of `v` from `tn`. The
!   displacement is continuous at `tn`.
! - `0 < alpha < 1` ("LCV"): a linear combination of the two.
!
! The method is the one of `TDGAlgorithm2_`. This type gives its
! coefficients in the scaled form of [[AbstractStfemAlgorithm2_]].
!
! In the slab, the displacement at the time quadrature point `q` is
! `u(t_q) = at(q) u0 + bt(:, q) . sol`, with
!
! `bt(:, q) = alpha wmt T(t_q) + (1 - alpha) INT_{tn}^{t_q} T dt`
!
! and `wmt = (mt_inv kt)^T`. `at` is 1 at every point, because
! `mt_inv Tn` is the vector of ones. The stiffness term of the
! space-time matrix is `st = INT T bt^T dt`. For `alpha = 1` it equals
! `kt mt_inv kt`.
!
! [[LCVStfemAlgorithm2_:Initiate]] computes the coefficients. With
! `scalingOpt` the equation is multiplied from the left by
! `forceCoeff`:
!
! | scalingOpt | forceCoeff | massMatCoeff | dampMatCoeff | stiffMatCoeff |
! |---|---|---|---|---|
! | "I" | I | mt | kt | st |
! | "M" | mt_inv | I | mt_inv kt | mt_inv st |
! | "K" | st_inv | st_inv mt | st_inv kt | I |
!
! The right hand side has `rhs_m_v1 = forceCoeff Tn` (term `M v0`) and
! `rhs_k_u1 = -forceCoeff tat` (term `K u0`), with `tat = INT T at dt`.
! The other `rhs_*` terms are zero.
!
! The type gives two sets of coefficients of the displacement in the
! time basis. For `alpha < 1` the displacement is one order higher than
! `T`, so they differ:
!
! - `stdisp_u0`, `stdisp_sol`: the L2 projection of `u` onto `T`, the
!   best fit in the mean
! - `stdispInterp_u0`, `stdispInterp_sol`: the interpolant of `u`,
!   exact at `nnt` points that include `tn` and `tn+1`. For a Lagrange
!   time element the points are its nodes, so `uInterp` holds the exact
!   displacements at the time nodes.
!
! For `alpha = 1` both are the same.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/Initiate_test_1.F90)
!   `alpha = 1` gives the coefficients of `VStfemAlgorithm2_`
! - [test 2](|classes|LCVStfemAlgorithm2/examples/Initiate_test_2.F90)
!   same coefficients as `TDGAlgorithm2_`
!
! See also: [[TDGAlgorithm2_]], [[VStfemAlgorithm2_]]

TYPE, EXTENDS(AbstractStfemAlgorithm2_) :: LCVStfemAlgorithm2_
  REAL(DFP) :: alpha = math%one
  !! weight of the weak kinematic relation, 0 <= alpha <= 1;
  !! 1 is "UV", 0 is "V", in between is "LCV"
  REAL(DFP) :: at_left = math%zero
  !! coefficient of u0 in the displacement at tn+
  REAL(DFP) :: at_right = math%zero
  !! coefficient of u0 in the displacement at tn+1
  REAL(DFP), ALLOCATABLE :: at(:)
  !! coefficient of u0 in the displacement at the quadrature points,
  !! size nips
  REAL(DFP), ALLOCATABLE :: tat(:)
  !! integral of the time shape functions times at, size nnt
  REAL(DFP), ALLOCATABLE :: bt(:, :)
  !! coefficients of sol in the displacement at the quadrature points,
  !! size (nnt, nips)
  REAL(DFP), ALLOCATABLE :: bt_left(:)
  !! coefficients of sol in the displacement at tn+, size nnt
  REAL(DFP), ALLOCATABLE :: bt_right(:)
  !! coefficients of sol in the displacement at tn+1, size nnt
  REAL(DFP), ALLOCATABLE :: wmt(:, :)
  !! transpose of mt_inv kt, size (nnt, nnt)
  REAL(DFP), ALLOCATABLE :: st(:, :)
  !! stiffness term INT T bt^T dt, size (nnt, nnt)
  REAL(DFP), ALLOCATABLE :: stdispInterp_u0(:)
  !! u0 part of the interpolated nodal displacement, size nnt
  REAL(DFP), ALLOCATABLE :: stdispInterp_sol(:, :)
  !! sol part of the interpolated nodal displacement, size (nnt, nnt)
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Computes the coefficients from the time element
  PROCEDURE, PUBLIC, PASS(obj) :: GetBt_ => obj_GetBt_
  !! Gets bt at given times of the time element
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Frees the data and resets the object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports scalingOpt and alpha from a toml table
END TYPE LCVStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Computes the coefficients from the time element
!
! 1. If `alpha` is present, the routine stores it. Otherwise it uses the
!    stored value, which is 1 by default or set by `ImportFromToml`.
! 2. It calls [[AbstractStfemAlgorithm2_:Initiate]] of the parent. The
!    parent stores `scalingOpt` and `dt`, allocates the data and
!    computes `kt`, `mt` and their inverses.
! 3. It computes `wmt`, `at`, `tat`, `bt` and `st`.
! 4. It computes the scaled coefficients for `scalingOpt`, see
!    [[LCVStfemAlgorithm2_]].
! 5. It computes the update coefficients, `disQP`, `velQP`, `testQP`,
!    `stvel_*` and `stdisp_*`, and sets the zero flags.
!
! `vNodal = sol`. `uNodal = kt_inv (tat u0 + st sol)` is the L2
! projection of the displacement onto the time shape functions: for
! `alpha < 1` the displacement is one order higher than `T`. For
! `alpha = 1` it is `mt_inv (Tn u0 + kt sol)`, as in `VStfemAlgorithm2_`.
!
! `uInterp = stdispInterp_u0 u0 + stdispInterp_sol sol` interpolates
! the displacement at points `xi_k`, `k = 1..nnt`. With
! `V(k, j) = T_j(xi_k)`, `stdispInterp_sol = V^{-1} bt(xi)^T` and
! `stdispInterp_u0 = V^{-1} at(xi)`. The points are:
!
! - Lagrange time element: its interpolation points, so `V = I` and
!   `uInterp(k)` is the displacement at node `k`
! - other bases (hierarchical, orthogonal), which have no nodes: `nnt`
!   equidistant points in `[-1, 1]`. `V` is invertible because the
!   basis spans the polynomials of order `nnt - 1`.
!
! The ends are always among the points, so `T(tn+1) . uInterp` is the
! update `dis`. For `alpha = 1` the interpolant equals the projection
! and is copied from it, so `fe` is not needed.
!
! The update coefficients do not depend on `scalingOpt`:
!
! - `dis(1) = at_right`, `dis(i+3) = bt_right(i)`
! - `vel(i+3) = T_i(tn+1)`, `acc(i+3) = dT_i/dt(tn+1)`
! - `jumpDis(1) = at_left - 1`, `jumpDis(i+3) = bt_left(i)`; for
!   `alpha = 0` the jump of displacement is zero
! - `jumpVel(2) = -1`, `jumpVel(i+3) = T_i(tn+)`
! - `initialGuess(2) = 1`: every nodal velocity starts at `v0`
!
! `fe` is the time element. `elemsd` and `fe` must have the same shape
! functions. The routine needs `fe` only when `alpha` is not 1, to
! integrate the shape functions exactly up to the quadrature points of
! `elemsd`. The quadrature rule of `fe` must be exact for the order of
! the time element.
!
! In a debug build the routine raises an error and leaves the object not
! initiated if `alpha` is not in `[0, 1]`, or if `alpha` is not 1 and
! `fe` is absent. The parent checks `scalingOpt` and `dt`.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|LCVStfemAlgorithm2/examples/Initiate_test_2.F90)
! - [test 3](|classes|LCVStfemAlgorithm2/examples/Initiate_test_3.F90)
!   wrong `alpha` and missing `fe`
! - [test 4](|classes|LCVStfemAlgorithm2/examples/Initiate_test_4.F90)
!   interpolated nodal displacement
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt, &
                                 fe, alpha)
    CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option: "M", "K" or "I"; default is the current value
    CLASS(AbstractOneDimFE_), OPTIONAL, INTENT(INOUT) :: fe
    !! time element; needed when alpha is not 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! weight of the weak kinematic relation, 0 <= alpha <= 1;
    !! default is the stored alpha
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetBt_@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Gets bt at given times of the time element
!
! `Initiate` stores `bt` only at the quadrature points of `elemsd`. This
! routine gives it at any times of the slab `[tn, tn+1]`, for example at
! the time nodes.
!
! The times are given as reference coordinates `xi` in `[-1, 1]`, where
! `-1` is `tn` and `1` is `tn+1`. Column `k` of `ans` is
!
! `bt(:, k) = alpha wmt T(xi(k)) + (1 - alpha) (dt/2) I(xi(k))`
!
! where `I(xi)` is the integral of `T` from `-1` to `xi` in reference
! time. The routine computes `I` with the quadrature of `fe`, mapped to
! `[-1, xi]`. It uses the stored `dt`.
!
! Call `Initiate` first. `ans` must have at least `nrow` rows and
! `SIZE(xi)` columns. The routine does not allocate.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/GetBt_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetBt_(obj, fe, xi, ans, nrow, ncol)
    CLASS(LCVStfemAlgorithm2_), INTENT(IN) :: obj
    !! initiated algorithm object
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: fe
    !! time element given to `Initiate`
    REAL(DFP), INTENT(IN) :: xi(:)
    !! reference times in `[-1, 1]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `bt` at `xi`, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of time shape functions, `obj%nrow`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of times, `SIZE(xi)`
  END SUBROUTINE obj_GetBt_
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Frees the data and resets the object
!
! The routine calls [[AbstractStfemAlgorithm2_:Deallocate]] of the
! parent. Then it frees the arrays of this type (also
! `stdispInterp_u0` and `stdispInterp_sol`) and sets `alpha` to 1,
! `at_left` and `at_right` to zero. Calling it twice is safe.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Displays the content
!
! The routine calls [[AbstractStfemAlgorithm2_:Display]] of the parent,
! then displays `alpha`. If the object is initiated, it also displays
! `at_left`, `at_right`, `bt_left`, `bt_right` and `st`.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LCVStfemAlgorithm2_), INTENT(IN) :: obj
    !! the algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Imports scalingOpt and alpha from a toml table
!
! The routine calls [[AbstractStfemAlgorithm2_:ImportFromToml]] of the
! parent, which resets the object and reads `scalingOpt`. Then it reads
! `alpha` from the same table. Its default is 1. The kernel then calls
! `Initiate`, which uses the stored `alpha`.
!
! ```toml
! [timeIntegration]
! name = "LCVStfemAlgorithm2"
! scalingOpt = "M"
! alpha = 0.5
! ```
!
! In a debug build an `alpha` outside `[0, 1]` raises an error; `alpha`
! is then 1.
!
! Examples
!
! - [test 1](|classes|LCVStfemAlgorithm2/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

END MODULE LCVStfemAlgorithm2_Class
