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

MODULE AbstractStfemAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                    AbstractStfemAlgorithm2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary: Base type of displacement based time discontinuous Galerkin
!  algorithms.
!
! This type stores the coefficients of a space-time finite element
! algorithm. The stiffness matrix coefficient `stiffMatCoeff` is not the
! identity matrix.
!
! Let `Un`, `Vn` and `An` be the displacement, velocity and acceleration
! at time `tn`. Let `sol(1)`, `sol(2)`, ... be the solution dofs at the
! time nodes `t1`, `t2`, ... The coefficient vectors have `nnt + 3`
! entries. The first three entries multiply `Un`, `Vn` and `An`. The
! rest multiply the solution dofs.
!
! - `jumpDis` gives the jump of displacement:
!   `jumpDis(1)*Un + jumpDis(2)*Vn*dt + jumpDis(3)*An*dt^2` plus
!   `jumpDis(4)*sol(1) + ...`
! - `jumpVel` gives the jump of velocity in the same form.
! - `dis` gives the displacement update:
!   `dis(1)*Un + dis(2)*Vn*dt + dis(3)*An*dt^2 + dis(4)*sol(1)*dt + ...`
! - `vel` gives the velocity update:
!   `vel(1)*Un/dt + vel(2)*Vn + vel(3)*An*dt + vel(4)*sol(1) + ...`
! - `acc` gives the acceleration update:
!   `acc(1)*Un/dt^2 + acc(2)*Vn^2 + acc(3)*An + acc(4)*sol(1)/dt + ...`
!
! The matrix `mt` is `(T,dTdt)_In + TnxTn`. The matrix `kt` is
! `(T,T)_In`. Their inverses are `mt_inv` and `kt_inv`. `dt` is the
! time step size `tn+1 - tn` of the last `Initiate`. A kernel can
! compare it with the current step to see if it must call `Initiate`
! again.
!
! Each real vector has a logical vector with the suffix `_zero`. It
! flags the entries that are approximately zero. Call
! [[AbstractStfemAlgorithm2_:MakeZeros]] to update the flags.
!
! [[AbstractStfemAlgorithm2_:AllocateData]] allocates the components.
!
! A kernel with a nonlinear material needs the solution at the time
! quadrature points `t_q` of `elemsd`. `Initiate` of each child fills:
!
! - `disQP(:, q)`: `u(t_q) = disQP(1,q) u0 + disQP(2,q) v0 +
!   disQP(3,q) a0 + disQP(4:,q) . sol`
! - `velQP(:, q)`: the same for `v(t_q)`
! - `testQP(:, q) = forceCoeff T(t_q) w_q`, where `w_q` is the
!   quadrature weight times the Jacobian and the thickness
!
! The kernel replaces `K u` by the sum over `q` of
! `testQP(:, q) f(u(t_q))`. For a linear material this gives the same
! system: the sum of `testQP(:, q) disQP(4:, q)^T` is `stiffMatCoeff`,
! the sum of `testQP(:, q) disQP(1, q)` is `-rhs_k_u1`, the sum of
! `testQP(:, q) velQP(4:, q)^T` is `dampMatCoeff` and the sum of
! `testQP(:, q) velQP(1, q)` is `-rhs_c_u1`.
!
! `Initiate` of each child also fills the coefficients of the velocity
! and displacement in the time basis, the "nodal" values:
!
! - `vNodal = stvel_u0 u0 + stvel_sol sol`, `v_h(t) = T(t) . vNodal`
! - `uNodal = stdisp_u0 u0 + stdisp_sol sol`, `u_h(t) = T(t) . uNodal`
!
! They are the L2 projection of `v` and `u` onto the time shape
! functions: `stdisp_sol = kt_inv SUM_q w_q T(t_q) disQP(4:, q)^T`, and
! the same for the others. When `u` is in the span of `T` the projection
! is exact. They do not depend on `scalingOpt`. For a Lagrange time
! element the entries are the values at the time nodes.
!
! @note
! This type is the concrete parent of `UStfemAlgorithm2_` and
! `VStfemAlgorithm2_`. Its methods do the part that is common to all
! children. [[AbstractStfemAlgorithm2_:Initiate]] computes `kt`, `mt`,
! their inverses and `dt`, but no scaled coefficient. A child overrides
! `Initiate`, `Display`, `Deallocate` or `ImportFromToml` and calls the
! method of the parent with `obj%AbstractStfemAlgorithm2_%Initiate(...)`.
! @endnote
!
! Changes:
!
!   - 2026-12-19: Concrete parent: `Initiate` does the common part,
!     the component `dt` is new, and `AllocateData`, `Display`,
!     `Deallocate` and `ImportFromToml` can be overridden (#1771).
!   - 2026-12-19: New components `nips`, `disQP`, `velQP` and `testQP`:
!     the solution and the test functions at the time quadrature
!     points (#1775).
!   - 2026-12-19: The children fill `stvel_u0`, `stvel_sol`,
!     `stdisp_u0` and `stdisp_sol`. Before, they stayed zero (#1788).
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/AllocateData_test_1.F90)
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/Initiate_test_1.F90)
! - [test 3](|classes|AbstractStfemAlgorithm2/examples/SetTestQP_test_1.F90)
!   values at the time quadrature points
! - [test 4](|classes|AbstractStfemAlgorithm2/examples/Initiate_test_2.F90)
!   nodal velocity and displacement
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

TYPE :: AbstractStfemAlgorithm2_
  CHARACTER(1) :: scalingOpt = 'M'
  !! scaling option; the letters "I", "K" and "M" are expected
  LOGICAL(LGT) :: isInit = math%no
  !! `.TRUE.` if the object is initiated
  INTEGER(I4B) :: nrow = math%zero_i, ncol = math%zero_i
  !! number of rows and columns of the time matrices
  REAL(DFP) :: dt = math%zero
  !! time step size `tn+1 - tn`, set by `Initiate`
  INTEGER(I4B) :: nips = math%zero_i
  !! number of time quadrature points of `elemsd`, set by `Initiate`
  LOGICAL(LGT), ALLOCATABLE, DIMENSION(:) :: rhs_m_u1_zero, &
                                             rhs_k_u1_zero, &
                                             rhs_c_u1_zero, &
                                             rhs_m_v1_zero, &
                                             rhs_k_v1_zero, &
                                             rhs_c_v1_zero, &
                                             initialGuess_zero, &
                                             jumpDis_zero, &
                                             jumpVel_zero, &
                                             dis_zero, &
                                             vel_zero, &
                                             acc_zero
  !! flags for the vector with the same name without `_zero`;
  !! an entry is `.TRUE.` if the vector entry is approximately zero
  REAL(DFP), ALLOCATABLE, DIMENSION(:) :: rhs_m_u1, &
                                          rhs_k_u1, &
                                          rhs_c_u1, &
                                          rhs_m_v1, &
                                          rhs_k_v1, &
                                          rhs_c_v1, &
                                          initialGuess, &
                                          jumpDis, &
                                          jumpVel, &
                                          dis, &
                                          vel, &
                                          acc, &
                                          stvel_u0, &
                                          stdisp_u0
  !! coefficient vectors. `initialGuess`, `jumpDis`, `jumpVel`, `dis`,
  !! `vel` and `acc` have `nnt + 3` entries. The others have `nnt`
  !! entries. The `rhs_` vectors hold right-hand side coefficients.
  !! Their name gives the matrix (m, k, c) and the quantity (u1, v1).
  !! `stvel_u0` and `stdisp_u0` are the `u0` parts of the nodal
  !! velocity and displacement, see `stvel_sol` and `stdisp_sol`.
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: massMatCoeff, &
                                             dampMatCoeff, &
                                             stiffMatCoeff, &
                                             forceCoeff, &
                                             stvel_sol, &
                                             stdisp_sol, &
                                             kt, &
                                             mt, &
                                             mt_inv, &
                                             kt_inv, &
                                             kt_inv_mt, &
                                             mt_inv_kt, &
                                             kt_mt_inv, &
                                             mt_kt_inv
  !! matrices with `nnt` rows and `nnt` columns. `massMatCoeff`,
  !! `dampMatCoeff`, `stiffMatCoeff` and `forceCoeff` multiply the mass,
  !! damping and stiffness matrices and the force vector. `kt` and `mt`
  !! are the time matrices. Names with `inv` hold inverses and products.
  !! `stvel_sol` and `stdisp_sol` give the nodal velocity
  !! `stvel_u0 u0 + stvel_sol sol` and displacement
  !! `stdisp_u0 u0 + stdisp_sol sol`.
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: disQP, velQP, testQP
  !! values at the time quadrature points, one column per point.
  !! `disQP` and `velQP` have `nnt + 3` rows: column `q` gives `u(t_q)`
  !! and `v(t_q)` as coefficients of `[u0, v0, a0, sol]`.
  !! `testQP(:, q) = forceCoeff T(t_q) w_q` has `nnt` rows.
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    IsInitiated => obj_IsInitiated
  !! Checks if the object is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Computes the time matrices and dt; a child extends it
  PROCEDURE, PUBLIC, PASS(obj) :: AllocateData => obj_AllocateData
  !! Allocates the data arrays
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocates the data and resets the object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content of the object
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    MakeZeros => obj_MakeZeros
  !! Updates the zero flags from the coefficient vectors
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    SetTestQP => obj_SetTestQP
  !! Computes testQP from forceCoeff and the time shape data
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the settings from a toml table
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    ImportFromToml2 => obj_ImportFromToml2
  !! Imports the settings from a named table of a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Imports the settings from toml data
END TYPE AbstractStfemAlgorithm2_

!----------------------------------------------------------------------------
!                                                        IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Checks if the object is initiated.
!
! This function returns the value of the `isInit` component.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/IsInitiated_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: obj
    !! the algorithm object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the object is initiated, `.FALSE.` otherwise
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AllocateData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Allocates the data arrays of the object for `nnt` time nodes.
!
! This routine allocates every vector and matrix component of `obj`.
! The vectors `initialGuess`, `jumpDis`, `jumpVel`, `dis`, `vel` and
! `acc` get `nnt + 3` entries.
! The other vectors get `nnt` entries.
! The matrices get `nnt` rows and `nnt` columns.
! Each zero flag gets the same size as the vector it describes.
!
! The routine does not fill the arrays with values. It does not set
! `isInit`.
!
! Changes:
!
!   - 2026-12-18: The component `kt_inv_tn` is removed. It was filled by
!     `UStfemAlgorithm2_` but never read.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/AllocateData_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateData(obj, nnt)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes, used to size the arrays
  END SUBROUTINE obj_AllocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Computes the time matrices and the time step size
!
! This routine does the part of `Initiate` that is common to all
! children.
!
! 1. If `scalingOpt` is present, it stores it in upper case.
! 2. It sets `nrow` and `ncol` to the number of time nodes
!    `elemsd%nns` and calls [[AbstractStfemAlgorithm2_:AllocateData]].
!    It sets `nips = elemsd%nips` and allocates `disQP`, `velQP` and
!    `testQP`. All arrays are zero after this step.
! 3. It computes `kt = (T,T)_In`, `mt = (T,dTdt)_In + TnxTn` and their
!    inverses `kt_inv` and `mt_inv`.
! 4. It stores `dt = tn+1 - tn` and marks the object as initiated.
!
! It does not compute the scaled coefficients and does not call
! `MakeZeros`. A child overrides `Initiate`, calls this routine with
! `obj%AbstractStfemAlgorithm2_%Initiate(...)`, then fills the
! coefficients.
!
! The `coord` of `facetElemsd` must hold the global times: its first
! point is `tn` and its second point is `tn+1`, as
! `GetGlobalTimeFacetElemShapeData` sets them.
!
! `fe` and `alpha` are for a child that needs them. This routine does
! not use them.
!
! In a debug build the routine checks that `scalingOpt` is "M", "K" or
! "I" and that `dt > 0`. Otherwise it raises an error, leaves the object
! not initiated and returns. A child must then return too.
!
! Changes:
!
!   - 2026-12-19: Computes `kt`, `mt`, their inverses and `dt`, and
!     checks `scalingOpt`. Before, it was a placeholder that raised an
!     error. New optional arguments `fe` and `alpha` (#1771).
!   - 2026-12-19: Sets `nips` and allocates `disQP`, `velQP` and
!     `testQP` (#1775).
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/Initiate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml]],
! [[UStfemAlgorithm2_:Initiate]], [[VStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt, &
                                 fe, alpha)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option: "M", "K" or "I", in upper or lower case;
    !! default is the current `obj%scalingOpt`, which starts as "M"
    CLASS(AbstractOneDimFE_), OPTIONAL, INTENT(INOUT) :: fe
    !! time element, for a child that needs it; not used here
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! method parameter, for a child that needs it; not used here
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetTestQP@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Computes testQP from forceCoeff and the time shape data
!
! Column `q` of `testQP` is `forceCoeff T(t_q) w_q`. `T(t_q)` holds the
! time shape functions at quadrature point `q` of `elemsd`, and
! `w_q = ws(q) js(q) thickness(q)`.
!
! A child calls this routine at the end of its `Initiate`, after it has
! set `forceCoeff`. `elemsd` must be the one given to `Initiate`.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/SetTestQP_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetTestQP(obj, elemsd)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object with `forceCoeff` set
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd
    !! shape data of the time element given to `Initiate`
  END SUBROUTINE obj_SetTestQP
END INTERFACE

!----------------------------------------------------------------------------
!                                                          MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Updates the zero flags from the coefficient vectors.
!
! For each coefficient vector, this routine sets the matching zero flag.
! An entry of the flag is `.TRUE.` when the entry of the vector is
! approximately zero. For example, `dis_zero` comes from `dis`.
! The routine covers `rhs_m_u1`, `rhs_k_u1`, `rhs_c_u1`, `rhs_m_v1`,
! `rhs_k_v1`, `rhs_c_v1`, `initialGuess`, `jumpDis`, `jumpVel`, `dis`,
! `vel` and `acc`.
!
! @note
! Call [[AbstractStfemAlgorithm2_:AllocateData]] first. The routine
! needs allocated vectors.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/MakeZeros_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Displays the content of the object.
!
! This routine prints `msg` and the value of `isInit`.
! If the object is not initiated, it stops there.
!
! Otherwise it also prints `scalingOpt`, `dt`, `nrow` and `ncol`.
! Then it prints the coefficient vectors, the zero flags and the
! matrices `massMatCoeff`, `dampMatCoeff` and `stiffMatCoeff`.
! It uses `nrow` as the number of time nodes.
!
! A child that overrides `Display` calls this routine first with
! `obj%AbstractStfemAlgorithm2_%Display(...)` and then prints its own
! data.
!
! Changes:
!
!   - 2026-12-19: Also prints `scalingOpt` and `dt` (#1771)
!   - 2026-12-18: `obj` is `INTENT(IN)`; before, it was `INTENT(INOUT)`
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/Display_test_1.F90)
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractStfemAlgorithm2_), INTENT(IN) :: obj
    !! the algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to print to
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Deallocates the data and resets the object.
!
! This routine resets `scalingOpt` to `"M"` and `isInit` to `.FALSE.`.
! It sets `nrow`, `ncol` and `dt` to zero.
! It frees all vectors, matrices and zero flags. Calling it twice is
! safe. A child that overrides `Deallocate` calls this routine with
! `obj%AbstractStfemAlgorithm2_%Deallocate()`.
!
! Changes:
!
!   - 2026-12-19: Also sets `dt` to zero (#1771).
!   - 2026-12-18: Also frees `stvel_u0`, `stdisp_u0`, `stvel_sol`,
!     `stdisp_sol`, `kt_mt_inv` and `mt_kt_inv`.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm2_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Imports the algorithm settings from a toml table.
!
! This routine first calls [[AbstractStfemAlgorithm2_:Deallocate]].
! Then it reads the key `scalingOpt` from `table`.
! It stores the first letter of the value, in upper case, in
! `obj%scalingOpt`.
! The key is optional. Its default is `"M"`, the same as for a new
! object and after `Deallocate`.
! The expected letters are `"I"`, `"K"` and `"M"`. `Initiate` of the
! child types checks the letter. An empty value gives a blank, which is
! not a valid letter.
!
! The routine does not read the key `name`. It does not set `isInit`.
!
! This specific procedure is private. Call the generic `ImportFromToml`.
!
! Example of a toml table:
!
! ```toml
! [UStfemAlgorithm2]
! scalingOpt = "K"
! ```
!
! Changes:
!
!   - 2026-12-18: `scalingOpt` is optional with the default `"M"` in all
!     builds. Before, a debug build raised an error and a release build
!     used `"I"`. An empty value is safe.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_1.F90)
!
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_2.F90)
!   missing and empty `scalingOpt`
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the key `scalingOpt`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Imports the algorithm settings from a named toml table.
!
! This routine reads the toml data from `afile` or from `filename`.
! It finds the table called `tomlName`.
! Then it imports that table as in
! [[AbstractStfemAlgorithm2_:ImportFromToml1]].
!
! This specific procedure is private. Call the generic `ImportFromToml`.
!
! @note
! In a debug build, the routine raises an error if the table `tomlName`
! is not in the file.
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
! - [test 2](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|AbstractStfemAlgorithm2/examples/ImportFromToml_test_3.F90)
!   `printToml`
!
! See also: [[AbstractStfemAlgorithm2_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(AbstractStfemAlgorithm2_), INTENT(INOUT) :: obj
    !! the algorithm object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractStfemAlgorithm2_Class
