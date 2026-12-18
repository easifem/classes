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

MODULE TDGAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: TDGAlgorithm2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary: Coefficients of the velocity based time discontinuous Galerkin
!   method for a second order system
!
! `TDGAlgorithm2_` holds the coefficients of the time discontinuous
! Galerkin method for `M d2u/dt2 + C du/dt + K u = F`. The unknown is
! the velocity `v`. The method works on one time slab `(tn, tn+1]` at a
! time.
!
! In the slab, `v` is a sum of time shape functions `T_i` times nodal
! values `sol(i)`. The slab has `nrow` time shape functions. The
! displacement follows from `v` through the kinematic relation
! `du/dt = v`. The matrix `bt` holds this relation at the quadrature
! points. `alpha` selects how it is imposed:
!
! - `alpha = 1` ("UV"): the relation holds in the weak sense.
! - `alpha = 0` ("V"): `u` is the exact integral of `v` from `tn`.
! - `0 < alpha < 1` ("LCV"): a linear combination of the two.
!
! The kernel uses the coefficients in this way.
!
! 1. The block `(a, b)` of the space-time matrix is
!    `mt(a, b) M + ct(a, b) C + kt(a, b) K`.
! 2. The block `a` of the right hand side gets `rhs_m_v1(a) M v0` and
!    `rhs_k_u1(a) K u0`. Here `u0` and `v0` are the values at `tn`.
! 3. The new displacement is
!    `u(tn+1) = dis(1) u0 + dis(2) v0 + dis(3) a0`
!    `+ SUM(dis(i+3) sol(i))`.
!    The new velocity and acceleration use `vel` and `acc` in the same
!    way.
!
! `Initiate` computes the coefficients from shape data in global time.
! They already hold the time step size `dt`. No coefficient is multiplied
! by a power of `dt`.
!
! - `ct(i, j)` is the integral of `T_i T_j`.
! - `mt(i, j)` is the integral of `T_i dT_j/dt` plus
!   `T_i(tn+) T_j(tn+)`. `wt` is its inverse.
! - `kt(i, j)` is the integral of `T_i` times `bt(j, :)`. For
!   `alpha = 1` it equals `ct wt ct`.
! - `rhs_m_v1(i) = T_i(tn+)` and `rhs_k_u1(i)` is minus the integral of
!   `T_i at`.
! - `dis(1) = at(tn+1)`, `dis(i+3) = bt_right(i)`,
!   `vel(i+3) = T_i(tn+1)` and `acc(i+3) = dT_i/dt(tn+1)`.
!
! `jumpDis` and `jumpVel` give the jumps of displacement and velocity at
! `tn`. `Initiate` sets `jumpDis(1) = at(tn) - 1`,
! `jumpDis(i+3) = bt_left(i)`, `jumpVel(2) = -1` and
! `jumpVel(i+3) = T_i(tn+)`.
!
! `initialGuess` gives a start value for `sol`:
! `sol(i) = initialGuess(1) u0 + initialGuess(2) v0 + initialGuess(3) a0`.
! `Initiate` sets `initialGuess(2) = 1`, so every nodal velocity starts
! at `v0`.
!
! `Initiate` sets no other entry of `initialGuess`, `jumpDis`, `jumpVel`,
! `dis`, `vel` and `acc`. They stay zero. The `rhs_*` arrays not named
! above are zero for this method, because the right hand side has only
! the terms with `M v0` and `K u0`. Their zero flags let a kernel skip
! them.
!
! Each coefficient array has a flag array `*_zero`. It is true where the
! coefficient is zero, so a kernel can skip the term.
!
! `Initiate` allocates the arrays. Their sizes depend on `nrow` and on
! the number of time quadrature points `nips`.

TYPE :: TDGAlgorithm2_
  REAL(DFP) :: alpha = math%one
  !! weight of the weak kinematic relation, 0 <= alpha <= 1
  !! 1 is "UV", 0 is "V", in between is "LCV"

  LOGICAL(LGT) :: isInit = math%no
  !! Flag to check if the object is initiated

  CHARACTER(4) :: name = "TDG2"
  !! name, "TDG2" by default, the first letter of `methodName` after
  !! ImportFromToml

  INTEGER(I4B) :: nrow = math%zero_i, ncol = math%zero_i
  !! number of time shape functions, rows and columns of mt, ct, kt

  REAL(DFP), ALLOCATABLE :: initialGuess(:)
  !! coefficient for initial guess of solution, size nrow + 3
  !! `Initiate` sets `initialGuess(2) = 1`, the guess `sol(i) = v0`
  LOGICAL(LGT), ALLOCATABLE :: initialGuess_zero(:)
  !! true where `initialGuess` is zero

  REAL(DFP), ALLOCATABLE :: jumpDis(:)
  !! coefficient for computing jump of displacement, size nrow + 3
  !! jump = jumpDis(1)*Un + jumpDis(2)*Vn + jumpDis(3)*An
  !!      + jumpDis(4)*sol(1) + ...
  !! jumpDis(1) coefficient of displacement at time tn
  !! jumpDis(2) coefficient of velocity at time tn
  !! jumpDis(3) coefficient of acceleration at time tn
  !! jumpDis(4:nrow+3) coefficient of solution dof at time
  !! t1, t2, ...
  LOGICAL(LGT), ALLOCATABLE :: jumpDis_zero(:)
  !! true where `jumpDis` is zero

  REAL(DFP), ALLOCATABLE :: jumpVel(:)
  !! coefficient for computing jump of velocity, size nrow + 3
  !! jump = jumpVel(1)*Un + jumpVel(2)*Vn + jumpVel(3)*An
  !!      + jumpVel(4)*sol(1) + ...
  !! jumpVel(1) coefficient of displacement at time tn
  !! jumpVel(2) coefficient of velocity at time tn, equal to -1
  !! jumpVel(3) coefficient of acceleration at time tn
  !! jumpVel(4:nrow+3) coefficient of solution dof at time
  !! t1, t2, ...
  LOGICAL(LGT), ALLOCATABLE :: jumpVel_zero(:)
  !! true where `jumpVel` is zero

  REAL(DFP), ALLOCATABLE :: dis(:)
  !! coefficient for displacement update, size nrow + 3
  !! displacement = dis(1)*Un + dis(2)*Vn + dis(3)*An
  !!              + dis(4)*sol(1) + ...
  !! dis(1) coefficient of displacement at time tn
  !! dis(2) coefficient of velocity at time tn
  !! dis(3) coefficient of acceleration at time tn
  !! dis(4:nrow+3) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT), ALLOCATABLE :: dis_zero(:)
  !! true where `dis` is zero

  REAL(DFP), ALLOCATABLE :: vel(:)
  !! coefficient for velocity update, size nrow + 3
  !! velocity = vel(1)*Un + vel(2)*Vn + vel(3)*An
  !!          + vel(4)*sol(1) + ...
  !! vel(1) coefficient of displacement at time tn
  !! vel(2) coefficient of velocity at time tn
  !! vel(3) coefficient of acceleration at time tn
  !! vel(4:nrow+3) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT), ALLOCATABLE :: vel_zero(:)
  !! true where `vel` is zero

  REAL(DFP), ALLOCATABLE :: acc(:)
  !! coefficient for acceleration update, size nrow + 3
  !! acceleration = acc(1)*Un + acc(2)*Vn + acc(3)*An
  !!              + acc(4)*sol(1) + ...
  !! acc(1) coefficient of displacement at time tn
  !! acc(2) coefficient of velocity at time tn
  !! acc(3) coefficient of acceleration at time tn
  !! acc(4:nrow+3) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT), ALLOCATABLE :: acc_zero(:)
  !! true where `acc` is zero

  REAL(DFP), ALLOCATABLE :: mt(:, :)
  !! coefficient for mass matrix M
  !! This is equivalent to temporal convective matrix +
  !! jump contribution (mtplus)

  REAL(DFP), ALLOCATABLE :: ct(:, :)
  !! coefficient for damping matrix C, integral of `T_i T_j`
  !! This is the temporal mass matrix, it contains dt

  REAL(DFP), ALLOCATABLE :: kt(:, :)
  !! coefficient for stiffness matrix K, it contains dt^2
  !! This is equivalent to T^t*\tilde{T}
  !! \tilde{T} is displacement-velocity function derived from
  !! the kinematical condition \dot{u}=v

  REAL(DFP), ALLOCATABLE :: bt(:, :)
  !! kinematic relation at the quadrature points, size (nrow, nips)
  !! used to derive kt

  REAL(DFP), ALLOCATABLE :: bt_left(:)
  !! bt at tn, size nrow
  REAL(DFP), ALLOCATABLE :: bt_right(:)
  !! bt at tn+1, size nrow

  REAL(DFP), ALLOCATABLE :: wt(:, :)
  !! inverse of mt, size (nrow, nrow)
  REAL(DFP), ALLOCATABLE :: wmt(:, :)
  !! transpose of wt*mt
  !! needed to make bt
  !! this matrix is made when we call GetWt

  REAL(DFP), ALLOCATABLE :: at(:)
  !! coefficient of u0 in the displacement at the quadrature points,
  !! size nips

  REAL(DFP) :: at_left = math%zero
  !! At at tn

  REAL(DFP) :: at_right = math%zero
  !! At at tn+1

  REAL(DFP), ALLOCATABLE :: tat(:)
  !! integral of shape function of time times at, size nrow

  REAL(DFP), ALLOCATABLE :: rhs_m_u1(:)
  !! `rhs_x_y1`: coefficient of `X*y0` in the right hand side, size nrow.
  !! X is M, K or C, and y is u, v or a at tn.
  REAL(DFP), ALLOCATABLE :: rhs_m_v1(:)
  REAL(DFP), ALLOCATABLE :: rhs_m_a1(:)
  REAL(DFP), ALLOCATABLE :: rhs_k_u1(:)
  REAL(DFP), ALLOCATABLE :: rhs_k_v1(:)
  REAL(DFP), ALLOCATABLE :: rhs_k_a1(:)
  REAL(DFP), ALLOCATABLE :: rhs_c_u1(:)
  REAL(DFP), ALLOCATABLE :: rhs_c_v1(:)
  REAL(DFP), ALLOCATABLE :: rhs_c_a1(:)

  LOGICAL(LGT), ALLOCATABLE :: rhs_m_u1_zero(:)
  !! `rhs_x_y1_zero`: true where `rhs_x_y1` is zero
  LOGICAL(LGT), ALLOCATABLE :: rhs_m_v1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_m_a1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_k_u1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_k_v1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_k_a1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_c_u1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_c_v1_zero(:)
  LOGICAL(LGT), ALLOCATABLE :: rhs_c_a1_zero(:)

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true if the coefficients are computed
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Compute the coefficients from the time element
  PROCEDURE, PUBLIC, PASS(obj) :: GetBt_ => obj_GetBt_
  !! Get bt at given times of the time element
  PROCEDURE, PRIVATE, PASS(obj) :: AllocateData => obj_AllocateData
  !! Allocate the coefficient arrays and set them to zero
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Free the arrays and reset the object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Set the zero flags from the coefficients
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from a toml table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import from toml
END TYPE TDGAlgorithm2_

!----------------------------------------------------------------------------
!                                                         IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Returns true if the coefficients are computed
!
! The function returns true if the object holds computed coefficients.
! A new object is not initiated. `Initiate` makes it initiated.
! `Deallocate` and `ImportFromToml` make it not initiated again.
!
! Returns:
!   ans : LOGICAL(LGT) - true after Initiate, false after Deallocate or
!   ImportFromToml
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|TDGAlgorithm2/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(TDGAlgorithm2_), INTENT(IN) :: obj
    !! time integration object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Compute the coefficients from the time element
!
! The routine computes all coefficients of one time slab, see
! [[TDGAlgorithm2_]]. It sets `nrow` and `ncol` to the number of time
! shape functions. It also sets the zero flags and marks the object as
! initiated.
!
! `elemsd` is the shape data of the time element in global time.
! `facetElemsd` is the shape data at the two ends of the slab. Its first
! point is `tn` and its second point is `tn+1`. `fe` is the time element
! itself. The routine needs it only when `alpha` is not 1, to integrate
! the shape functions exactly. `elemsd` and `fe` must have the same shape
! functions, but their quadratures can differ. The routine integrates up
! to the quadrature points of `elemsd` with the quadrature rule of `fe`.
! So the rule of `fe` must be exact for the order of the time element.
! The `coord` of `elemsd` and `facetElemsd` must hold the global times,
! as `GetGlobalTimeElemShapeData` and `GetGlobalTimeFacetElemShapeData`
! set them.
!
! If `alpha` is present, the routine stores it. Otherwise it uses the
! stored value, which is 1 by default or set by `ImportFromToml`. The
! routine keeps `alpha` and the name. It allocates all arrays again and
! sets them to zero before it computes them.
!
! For a linear element with `h = tn+1 - tn` and `alpha = 1` it gives
! `ct = h/6 [2, 1; 1, 2]`, `kt = h^2/36 [5, 1; 7, 5]`,
! `dis(4:5) = [h/2, h/2]` and `rhs_k_u1 = -[h/2, h/2]`. With
! `alpha = 0` it gives `kt = h^2/24 [3, 1; 5, 3]`.
!
! Changes:
!   - 2026-12-18: Sets `initialGuess(2) = 1`. Before, `initialGuess` was
!     zero.
!   - 2026-12-05: Allocates the arrays for `nrow` time shape functions
!     and `nips` quadrature points. The order has no maximum. A second
!     call with another order leaves no old values.
!   - 2026-12-17: Integrates up to the quadrature points of `elemsd`,
!     not up to those of `fe`.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/Initiate_test_1.F90)
!   linear element, `alpha = 1` and `alpha = 0`
! - [test 2](|classes|TDGAlgorithm2/examples/Initiate_test_2.F90)
!   identities for orders 1 to 3 and several `alpha`
! - [test 3](|classes|TDGAlgorithm2/examples/Initiate_test_3.F90)
!   `elemsd` and `fe` with different quadratures, orders 1 to 10
!
! See also: [[obj_IsInitiated]], [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, &
                                 fe, alpha)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
    CLASS(AbstractOneDimFE_), INTENT(inout) :: fe
    !! time element, used when alpha is not 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! weight of the weak kinematic relation, 0 <= alpha <= 1;
    !! default is the stored alpha
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetBt_@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-18
! summary: Get bt at given times of the time element
!
! `Initiate` stores `bt` only at the quadrature points of `elemsd`. This
! routine gives it at any times of the slab `[tn, tn+1]`, for example
! at the time nodes.
!
! The times are given as reference coordinates `xi` in `[-1, 1]`, where
! `-1` is `tn` and `1` is `tn+1`. Column `k` of `ans` is
!
! `bt(:, k) = alpha wmt T(xi(k)) + (1 - alpha) (dt/2) I(xi(k))`
!
! where `T` are the time shape functions and `I(xi)` is the integral of
! `T` from `-1` to `xi` in reference time. The routine computes `I` with
! the quadrature of `fe`, mapped to `[-1, xi]`. It is exact if that
! quadrature integrates polynomials of the order of `fe`.
!
! At the quadrature points of `elemsd` the result equals `obj%bt`. At
! `xi = 1` it equals `bt_right`, the integral of `T` over the slab.
!
! Call `Initiate` first, with the same `fe`. `ans` must have at least
! `nrow` rows and `SIZE(xi)` columns. The routine does not allocate.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/GetBt_test_1.F90)
!   quadrature points and end points, orders 1 to 3, several `alpha`
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_GetBt_(obj, fe, xi, dt, ans, nrow, ncol)
    CLASS(TDGAlgorithm2_), INTENT(IN) :: obj
    !! initiated time integration object
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: fe
    !! time element given to `Initiate`
    REAL(DFP), INTENT(IN) :: xi(:)
    !! reference times in `[-1, 1]`
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `tn+1 - tn`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `bt` at `xi`, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of time shape functions, `obj%nrow`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of times, `SIZE(xi)`
  END SUBROUTINE obj_GetBt_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AllocateData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Allocate the coefficient arrays
!
! The routine allocates the coefficient arrays and sets them to zero.
! `Initiate` calls it.
!
! - `initialGuess`, `jumpDis`, `jumpVel`, `dis`, `vel`, `acc` and their
!   flags get `nnt + 3` entries.
! - `mt`, `ct`, `kt`, `wt` and `wmt` get `nnt` rows and `nnt` columns.
! - `bt` gets `nnt` rows and `nips` columns, and `at` gets `nips`
!   entries.
! - `bt_left`, `bt_right`, `tat`, the `rhs_*` arrays and their flags get
!   `nnt` entries.
!
! It does not set `nrow`, `ncol`, `alpha` or the name.

INTERFACE
  MODULE SUBROUTINE obj_AllocateData(obj, nnt, nips)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time shape functions
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of time quadrature points
  END SUBROUTINE obj_AllocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the zero flags from the coefficients
!
! The routine sets each `*_zero` flag to true where the matching
! coefficient is zero. A kernel can skip the terms with a zero
! coefficient. `Initiate` calls it.
!
! A coefficient counts as zero if its absolute value is at most `1.0E-12`
! times a reference value. This treats round-off from the inverse of `mt`
! as zero.
!
! - In `initialGuess`, `jumpDis`, `jumpVel`, `dis`, `vel` and `acc`, the
!   first three entries multiply `u0`, `v0` and `a0`. The reference
!   value for them is 1.
! - The other entries of these arrays use the largest absolute value
!   among them as the reference value.
! - In each `rhs_*` array, the reference value is the largest absolute
!   value of the array.
!
! If all reference entries are zero, all of them count as zero.
!
! Changes:
!   - 2026-12-05: Uses a relative tolerance instead of `.approxeq.`.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/MakeZeros_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object, initiated
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Display the content
!
! The routine displays `msg` and `isInit`. If the object is initiated,
! it also displays `alpha`, the name, `nrow`, `ncol`, the coefficients
! and their zero flags.
!
! Changes:
!
!   - 2026-12-18: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(TDGAlgorithm2_), INTENT(IN) :: obj
    !! time integration object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Free the arrays and reset the object
!
! The routine deallocates all coefficient arrays and their flags. It
! sets `alpha` to 1, the name to "TDG2" and `nrow`, `ncol` to zero. It
! marks the object as not initiated. Calling it twice is safe.
!
! Changes:
!   - 2026-12-05: Deallocates the arrays instead of setting them to
!     zero.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Import from a toml table
!
! The routine resets the object and reads `methodName`. The first letter
! of `methodName` selects the method, and the case does not matter. The
! routine stores this letter as the name.
!
! - "UV" (default): `alpha = 1`.
! - "V": `alpha = 0`.
! - "LCV": `alpha` is read from the sub table named after `methodName`.
!   Its default is 1.
!
! Any other name gives `alpha = 1`. A debug build raises an error for it.
! The kernel then calls `Initiate`, which uses the stored `alpha`.
!
! ```toml
! [timeIntegration]
! methodName = "LCV"
! [timeIntegration.LCV]
! alpha = 0.5
! ```
!
! @note
! The sub table must have the same name as `methodName`. With
! `methodName = "UV"` a sub table such as `lc.alpha` is not read.
! @endnote
!
! Changes:
!
!   - 2026-12-18: An unknown `methodName` is an error in a debug build.
!     An empty `methodName` is safe.
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|TDGAlgorithm2/examples/ImportFromToml_test_3.F90)
!   unknown and empty `methodName`
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Import from a toml file
!
! The routine reads a toml file, finds the table `tomlName`, and calls
! [[obj_ImportFromToml1]] with it. Give the file as an open `afile` or
! by its `filename`.
!
! @note
! The table `tomlName` must exist. Only a debug build checks this and
! raises an error.
! @endnote
!
! In a debug build, the routine also prints the table if `printToml` is
! true.
!
! Changes:
!
!   - 2026-12-18: `printToml` is used; before, it had no effect
!
! Examples
!
! - [test 1](|classes|TDGAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|TDGAlgorithm2/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    !! time integration object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table of the algorithm
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TDGAlgorithm2_Class
