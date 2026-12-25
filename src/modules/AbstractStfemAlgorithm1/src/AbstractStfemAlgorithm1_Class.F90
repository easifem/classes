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

MODULE AbstractStfemAlgorithm1_Class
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

PUBLIC :: AbstractStfemAlgorithm1_

!----------------------------------------------------------------------------
!                                                    AbstractStfemAlgorithm1_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Base type of the space-time algorithms for a first order
!   system
!
! This type stores the coefficients of a space-time finite element
! algorithm for `M du/dt + K u = F`. Here `M` and `K` are space
! matrices, for example the capacity and the diffusion matrices. The
! algorithm works on one time element `In = (tn, tn+1)` at a time, with
! a time discontinuous Galerkin method.
!
! Let `T_i` be the `nnt` time shape functions, `b_i = T_i(tn+)` and
!
! - `kt(i, j) = (T_i, T_j)_In`,
! - `mt(i, j) = (T_i, dT_j/dt)_In + b_i b_j`.
!
! `u0` is the value from the previous element. The discrete rate `v_h`
! is defined by `(w, v_h) = (w, du_h/dt) + w(tn+) (u_h(tn+) - u0)` for
! every `w`, so `kt V = mt U - b u0`. Here `U` and `V` hold the
! coefficients of `u_h` and `v_h` in the time basis. The weak form
! becomes `(kt x M) V + (kt x K) U = F_st`, with
! `F_st(i) = (T_i, F)_In`.
!
! A child chooses the unknowns `sol`: `U` for [[UStfemAlgorithm1_]],
! `V` for [[VStfemAlgorithm1_]]. It also multiplies the equation from
! the left by a matrix `S`, chosen by `scalingOpt`. The kernel then
! assembles, for the time nodes `a` and `b`:
!
! 1. the block `(a, b)` of the space-time matrix,
!    `massMatCoeff(a, b) M + stiffMatCoeff(a, b) K`;
! 2. the block `a` of the right hand side,
!    `SUM_b forceCoeff(a, b) F_st(b) + rhs_m_u1(a) M u0 +
!    rhs_k_u1(a) K u0`.
!
! The coefficient vectors `initialGuess`, `jumpDis`, `dis` and `vel`
! have `nnt + 2` entries. With `x = [u0, v0, sol(1), ..., sol(nnt)]`,
! a quantity is the dot product with `x`. `v0` is the rate at `tn`.
!
! - `dis`: `u(tn+1)`
! - `vel`: `v(tn+1)`, the discrete rate `v_h`
! - `jumpDis`: `u(tn+) - u0`
! - `initialGuess`: the start value of each entry of `sol`
!
! All coefficients are in global time: `kt` contains `dt`. `dt` is the
! time step size `tn+1 - tn` of the last `Initiate`. A kernel can
! compare it with the current step to see if it must call `Initiate`
! again.
!
! `Initiate` of each child also fills:
!
! - the coefficients of `u_h` and `v_h` in the time basis:
!   `uNodal = stdisp_u0 u0 + stdisp_sol sol` and
!   `vNodal = stvel_u0 u0 + stvel_sol sol`;
! - the values at the time quadrature points `t_q` of `elemsd`:
!   `u(t_q) = disQP(:, q) . x`, `v(t_q) = velQP(:, q) . x` and
!   `testQP(:, q) = forceCoeff T(t_q) w_q`, where `w_q` is the
!   quadrature weight times the Jacobian and the thickness.
!
! A kernel with a nonlinear material replaces `K u` by the sum over `q`
! of `testQP(:, q) f(u(t_q))`. For a linear material this gives the
! same system as `stiffMatCoeff` and `rhs_k_u1`.
!
! Each coefficient vector has a logical vector with the suffix `_zero`.
! It flags the entries that are approximately zero, so a kernel can
! skip them. Call [[AbstractStfemAlgorithm1_:MakeZeros]] to update the
! flags.
!
! @note
! This type is the concrete parent of `UStfemAlgorithm1_` and
! `VStfemAlgorithm1_`. [[AbstractStfemAlgorithm1_:Initiate]] computes
! `kt`, `mt`, their inverses and `dt`, but no scaled coefficient. A
! child overrides `Initiate` and calls the method of the parent with
! `obj%AbstractStfemAlgorithm1_%Initiate(...)`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/AllocateData_test_1.F90)
! - [test 2](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[UStfemAlgorithm1_]], [[VStfemAlgorithm1_]]

TYPE :: AbstractStfemAlgorithm1_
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
                                             initialGuess_zero, &
                                             jumpDis_zero, &
                                             dis_zero, &
                                             vel_zero
  !! flags for the vector with the same name without `_zero`;
  !! an entry is `.TRUE.` if the vector entry is approximately zero
  REAL(DFP), ALLOCATABLE, DIMENSION(:) :: rhs_m_u1, &
                                          rhs_k_u1, &
                                          initialGuess, &
                                          jumpDis, &
                                          dis, &
                                          vel, &
                                          stvel_u0, &
                                          stdisp_u0
  !! coefficient vectors. `initialGuess`, `jumpDis`, `dis` and `vel`
  !! have `nnt + 2` entries. The others have `nnt` entries.
  !! `rhs_m_u1` and `rhs_k_u1` multiply `M u0` and `K u0` in the right
  !! hand side. `stvel_u0` and `stdisp_u0` are the `u0` parts of the
  !! nodal rate and value, see `stvel_sol` and `stdisp_sol`.
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: massMatCoeff, &
                                             stiffMatCoeff, &
                                             forceCoeff, &
                                             stvel_sol, &
                                             stdisp_sol, &
                                             kt, &
                                             mt, &
                                             kt_inv, &
                                             mt_inv
  !! matrices with `nnt` rows and `nnt` columns. `massMatCoeff`,
  !! `stiffMatCoeff` and `forceCoeff` multiply `M`, `K` and the force
  !! vector. `kt` and `mt` are the time matrices, `kt_inv` and `mt_inv`
  !! their inverses. `stvel_sol` and `stdisp_sol` give the nodal rate
  !! `stvel_u0 u0 + stvel_sol sol` and value
  !! `stdisp_u0 u0 + stdisp_sol sol`.
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: disQP, velQP, testQP
  !! values at the time quadrature points, one column per point.
  !! `disQP` and `velQP` have `nnt + 2` rows: column `q` gives `u(t_q)`
  !! and `v(t_q)` as coefficients of `[u0, v0, sol]`.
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
END TYPE AbstractStfemAlgorithm1_

!----------------------------------------------------------------------------
!                                                        IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Checks if the object is initiated
!
! This function returns the value of the component `isInit`. It is true
! after `Initiate`. It is false for a new object, and after
! `Deallocate` or `ImportFromToml`.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractStfemAlgorithm1_), INTENT(IN) :: obj
    !! the algorithm object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the object is initiated, `.FALSE.` otherwise
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AllocateData@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Allocates the data arrays of the object for `nnt` time nodes
!
! This routine allocates every coefficient vector and matrix of `obj`.
! The vectors `initialGuess`, `jumpDis`, `dis` and `vel` get `nnt + 2`
! entries. The other vectors get `nnt` entries. The matrices get `nnt`
! rows and `nnt` columns. Each zero flag gets the size of its vector.
!
! After the call the arrays are zero and the flags are false. The
! routine does not set `nrow`, `ncol`, `nips` or `isInit`. It does not
! allocate `disQP`, `velQP` and `testQP`, because their size also
! depends on the number of quadrature points; `Initiate` does it.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/AllocateData_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateData(obj, nnt)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of time nodes, used to size the arrays
  END SUBROUTINE obj_AllocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Computes the time matrices and the time step size
!
! This routine does the part of `Initiate` that is common to all
! children.
!
! 1. If `scalingOpt` is present, it stores it in upper case.
! 2. It sets `nrow` and `ncol` to the number of time nodes
!    `elemsd%nns` and calls [[AbstractStfemAlgorithm1_:AllocateData]].
!    It sets `nips = elemsd%nips` and allocates `disQP`, `velQP` and
!    `testQP`. The quadrature arrays are zero after this step.
! 3. It computes `kt = (T,T)_In`, `mt = (T,dT/dt)_In + b b^T` with
!    `b = T(tn+)`, and their inverses `kt_inv` and `mt_inv`.
! 4. It stores `dt = tn+1 - tn` and marks the object as initiated.
!
! It does not compute the scaled coefficients and does not call
! `MakeZeros`. A child overrides `Initiate`, calls this routine with
! `obj%AbstractStfemAlgorithm1_%Initiate(...)`, then fills the
! coefficients.
!
! The `coord` of `facetElemsd` must hold the global times: its first
! point is `tn` and its second point is `tn+1`, as
! `GetGlobalTimeFacetElemShapeData` sets them.
!
! In a debug build the routine checks that `scalingOpt` is "M", "K" or
! "I" and that `dt > 0`. Otherwise it raises an error, leaves the object
! not initiated and returns. A child must then return too.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_2.F90)
!   errors of a debug build
!
! See also: [[AbstractStfemAlgorithm1_:ImportFromToml]],
! [[UStfemAlgorithm1_:Initiate]], [[VStfemAlgorithm1_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, scalingOpt)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    !! `elemsd`: shape data of the time element in global time
    !! `facetElemsd`: shape data at tn (point 1) and tn+1 (point 2)
    CHARACTER(1), OPTIONAL, INTENT(IN) :: scalingOpt
    !! scaling option: "M", "K" or "I", in upper or lower case;
    !! default is the current `obj%scalingOpt`, which starts as "M"
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetTestQP@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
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
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/SetTestQP_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetTestQP(obj, elemsd)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object with `forceCoeff` set
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd
    !! shape data of the time element given to `Initiate`
  END SUBROUTINE obj_SetTestQP
END INTERFACE

!----------------------------------------------------------------------------
!                                                          MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Updates the zero flags from the coefficient vectors
!
! For each coefficient vector, this routine sets the matching zero flag.
! An entry of the flag is `.TRUE.` when the entry of the vector is
! approximately zero. For example, `dis_zero` comes from `dis`. The
! routine covers `rhs_m_u1`, `rhs_k_u1`, `initialGuess`, `jumpDis`,
! `dis` and `vel`.
!
! @note
! Call [[AbstractStfemAlgorithm1_:AllocateData]] first. The routine
! needs allocated vectors.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/MakeZeros_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Displays the content of the object
!
! This routine prints `msg` and the value of `isInit`. If the object is
! not initiated, it stops there.
!
! Otherwise it also prints `scalingOpt`, `dt`, `nrow`, `ncol` and
! `nips`. Then it prints the coefficient vectors with their zero flags
! and the matrices `massMatCoeff`, `stiffMatCoeff` and `forceCoeff`.
!
! A child that overrides `Display` calls this routine first with
! `obj%AbstractStfemAlgorithm1_%Display(...)` and then prints its own
! data.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractStfemAlgorithm1_), INTENT(IN) :: obj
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

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Deallocates the data and resets the object
!
! This routine resets `scalingOpt` to `"M"` and `isInit` to `.FALSE.`.
! It sets `nrow`, `ncol`, `nips` and `dt` to zero. It frees all vectors,
! matrices and zero flags. Calling it twice is safe. A child that
! overrides `Deallocate` calls this routine with
! `obj%AbstractStfemAlgorithm1_%Deallocate()`.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/Initiate_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:AllocateData]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Imports the algorithm settings from a toml table
!
! This routine first calls [[AbstractStfemAlgorithm1_:Deallocate]].
! Then it reads the key `scalingOpt` from `table`. It stores the first
! letter of the value, in upper case, in `obj%scalingOpt`. The key is
! optional. Its default is `"M"`, the same as for a new object and after
! `Deallocate`.
!
! The expected letters are `"I"`, `"K"` and `"M"`. `Initiate` checks the
! letter in a debug build. An empty value gives a blank, which is not a
! valid letter.
!
! The routine does not read the key `name`. It does not set `isInit`.
!
! Example of a toml table:
!
! ```toml
! [UStfemAlgorithm1]
! scalingOpt = "K"
! ```
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/ImportFromToml_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
    !! the algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the key `scalingOpt`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-25
! summary: Imports the algorithm settings from a named toml table
!
! This routine reads the toml data from `afile` or from `filename`. It
! finds the table called `tomlName`. Then it imports that table as in
! [[AbstractStfemAlgorithm1_:ImportFromToml1]].
!
! This specific procedure is private. Call the generic `ImportFromToml`.
!
! In a debug build, the routine raises an error if the table `tomlName`
! is not in the file, and it prints the table if `printToml` is true.
!
! Examples
!
! - [test 1](|classes|AbstractStfemAlgorithm1/examples/ImportFromToml_test_1.F90)
!
! See also: [[AbstractStfemAlgorithm1_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(AbstractStfemAlgorithm1_), INTENT(INOUT) :: obj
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

END MODULE AbstractStfemAlgorithm1_Class
