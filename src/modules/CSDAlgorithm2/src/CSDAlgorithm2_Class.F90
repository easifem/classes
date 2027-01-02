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

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Composite semi discrete algorithms for second order systems
!
! This module defines [[CSDAlgorithm2_]]. It holds the coefficients of
! composite time integration methods for `M A + C V + K U = F`. The
! Newmark-beta and Bathe methods are available. A kernel uses the
! coefficients to assemble and solve each substep.
!
! Changes:
! - 2026-11-13: Independent of SDAlgorithm2_. Coefficients of every
!   substep are stored in arrays indexed by the substep and the history.

MODULE CSDAlgorithm2_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

PUBLIC :: CSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                              CSDAlgorithm2_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Composite semi discrete algorithm
!
! A composite method advances `M A + C V + K U = F` from `tn` to
! `t(n+1)` in `K` substeps, where `K = totalSubstep`.
! Substep `k` solves one linear system for its unknown `sol_k`.
! The unknown belongs to the time `tn + substepTime(k) dt`.
!
! The history of substep `k` is the list
!
! `x = [Un, Vn, An, sol_1, ..., sol_K]`, with index `j = 1, ..., 3+K`.
!
! Substep `k` uses the entries with `j < 3+k`.
! For substep `k`, the kernel assembles
!
! `T   = tanmat(1,k) M + tanmat(2,k) C + tanmat(3,k) K`
!
! `RHS = sum_j (rhs(1,j,k) M + rhs(2,j,k) C + rhs(3,j,k) K) x_j`
! `      + rhs_f1(k) F(tn) + rhs_f2(k) F2`
!
! After the last substep, the state at `t(n+1)` is
!
! `U = sum_j dis(j) x_j`, `V = sum_j vel(j) x_j`, `A = sum_j acc(j) x_j`
!
! The initial guess of `sol_k` is `sum_j initialGuess(j,k) x_j`.
! The Dirichlet values of substep `k` belong to the time
! `GetSubstepTime(tn, k)`.
!
! A method routine (`NewmarkBetaMethod`, `BatheMethod`) or
! `ImportFromToml` sets the parameters, nothing else.
! `Initiate(dt)` allocates and computes the coefficients.
! The coefficients depend on `dt`, so call `Initiate` again whenever
! `dt` changes.
!
! In the u-form (the default, `form = "U"`), `sol_k` is a displacement.
! In the a-form (`form = "A"`), `sol_k` is an acceleration.
! The coefficient of the force is 1 in both forms.
! Hence `RHS` has the units of a force.
!
! Substep `k` writes the balance at the force time
! `tn + forceTime(k) dt`.
!
! - With `forceEvaluation = "I"` (interpolate, the default),
!   `F2 = F(t(n+1))`. The weights are `rhs_f1 = 1 - forceTime`
!   and `rhs_f2 = forceTime`.
! - With `forceEvaluation = "E"` (evaluate), `F2` is the force at
!   `GetForceTime(tn, k)`. Then `rhs_f1 = 0` and `rhs_f2 = 1`.
!
! The type offers these methods.
!
! - Newmark-beta has one substep. Its name is `NEWM`.
! - Bathe has two substeps. Its name is `BATH`.
!   The first substep is the trapezoidal rule over `splittingRatio dt`.
!   The second is the three point backward Euler rule over `dt`.
!   Its weights are `b0`, `b1` and `b2`.
!   The variants are gamma-Bathe, rho-infinity-Bathe and
!   beta1/beta2-Bathe.
!
! See also: [[obj_NewmarkBetaMethod]], [[obj_BatheMethod]],
! [[obj_Initiate]]

TYPE :: CSDAlgorithm2_
  CHARACTER(4) :: name = "BATH"
  !! name of the method: NEWM, BATH
  CHARACTER(1) :: form = "U"
  !! U: displacement is the unknown, A: acceleration is the unknown
  CHARACTER(1) :: forceEvaluation = "I"
  !! I: interpolate the force, E: evaluate the force at the force time
  LOGICAL(LGT) :: isInit = math%no
  !! true after Initiate, false after a parameter changes
  INTEGER(I4B) :: totalSubstep = math%zero_i
  !! number of substeps K, set by Initiate
  INTEGER(I4B) :: currentSubstep = math%one_i
  !! current substep, `1 <= currentSubstep <= totalSubstep`
  REAL(DFP) :: dt = math%zero
  !! time step size used in the last Initiate

  REAL(DFP) :: beta = 0.25_DFP
  !! Newmark beta parameter
  REAL(DFP) :: gamma = math%half
  !! Newmark gamma parameter
  REAL(DFP) :: splittingRatio = math%half
  !! Bathe: the first substep ends at `tn + splittingRatio dt`
  REAL(DFP) :: rhoInf = math%zero
  !! Bathe: spectral radius at infinite frequency (rho-infinity-Bathe)
  REAL(DFP) :: beta1 = math%zero
  !! Bathe: parameter of beta1/beta2-Bathe
  REAL(DFP) :: beta2 = math%zero
  !! Bathe: parameter of beta1/beta2-Bathe
  REAL(DFP) :: b0 = math%one / 3.0_DFP
  !! Bathe: weight of tn in the second substep
  REAL(DFP) :: b1 = math%one / 3.0_DFP
  !! Bathe: weight of `tn + splittingRatio dt` in the second substep
  REAL(DFP) :: b2 = math%one / 3.0_DFP
  !! Bathe: weight of t(n+1) in the second substep

  REAL(DFP), ALLOCATABLE :: tanmat(:, :)
  !! coefficients of M, C, K in the tangent matrix, size (3, K)
  LOGICAL(LGT), ALLOCATABLE :: tanmat_zero(:, :)
  !! true where tanmat is zero
  REAL(DFP), ALLOCATABLE :: rhs(:, :, :)
  !! `rhs(i, j, k)` multiplies the history `x_j` in the RHS of substep
  !! `k`. It is the coefficient of M (`i=1`), C (`i=2`) or K (`i=3`).
  !! Size is `(3, 3+K, K)`.
  LOGICAL(LGT), ALLOCATABLE :: rhs_zero(:, :, :)
  !! true where rhs is zero
  REAL(DFP), ALLOCATABLE :: rhs_f1(:)
  !! coefficient of F(tn) in the RHS of substep k, size K
  LOGICAL(LGT), ALLOCATABLE :: rhs_f1_zero(:)
  !! true where `rhs_f1` is zero
  REAL(DFP), ALLOCATABLE :: rhs_f2(:)
  !! coefficient of F2 in the RHS of substep k, size K
  LOGICAL(LGT), ALLOCATABLE :: rhs_f2_zero(:)
  !! true where `rhs_f2` is zero
  REAL(DFP), ALLOCATABLE :: forceTime(:)
  !! force time of substep `k` is `tn + forceTime(k) dt`, size `K`
  REAL(DFP), ALLOCATABLE :: substepTime(:)
  !! substep `k` ends at `tn + substepTime(k) dt`, size `K`
  REAL(DFP), ALLOCATABLE :: dis(:)
  !! coefficients of the history in U(n+1), size 3+K
  LOGICAL(LGT), ALLOCATABLE :: dis_zero(:)
  !! true where dis is zero
  REAL(DFP), ALLOCATABLE :: vel(:)
  !! coefficients of the history in V(n+1), size 3+K
  LOGICAL(LGT), ALLOCATABLE :: vel_zero(:)
  !! true where vel is zero
  REAL(DFP), ALLOCATABLE :: acc(:)
  !! coefficients of the history in A(n+1), size 3+K
  LOGICAL(LGT), ALLOCATABLE :: acc_zero(:)
  !! true where acc is zero
  REAL(DFP), ALLOCATABLE :: initialGuess(:, :)
  !! coefficients of the history in the initial guess of `sol_k`,
  !! size `(3+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: initialGuess_zero(:, :)
  !! true where `initialGuess` is zero

CONTAINS

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset parameters and deallocate coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Set the zero flags from the coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: NewmarkBetaMethod => obj_NewmarkBetaMethod
  !! Set the parameters of Newmark-beta method (one substep)
  PROCEDURE, PUBLIC, PASS(obj) :: BatheMethod => obj_BatheMethod
  !! Set the parameters of Bathe method (two substeps)
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Compute the coefficients for a time step size
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! True after `Initiate` computed the coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: SetForm => obj_SetForm
  !! Select the u-form or the a-form
  PROCEDURE, PUBLIC, PASS(obj) :: GetForm => obj_GetForm
  !! Get the form, U or A
  PROCEDURE, PUBLIC, PASS(obj) :: SetForceEvaluation => &
    obj_SetForceEvaluation
  !! Select how the force enters, interpolate or evaluate
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceEvaluation => &
    obj_GetForceEvaluation
  !! Get how the force enters, I or E
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceTime => obj_GetForceTime
  !! Get the time of the force of a substep
  PROCEDURE, PUBLIC, PASS(obj) :: GetSubstepTime => obj_GetSubstepTime
  !! Get the end time of a substep
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalSubstep => obj_GetTotalSubstep
  !! Get the number of substeps
  PROCEDURE, PUBLIC, PASS(obj) :: GetCurrentSubstep => obj_GetCurrentSubstep
  !! Get the current substep
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateCurrentSubstep => &
    obj_UpdateCurrentSubstep
  !! Go to the next substep, after the last one go back to the first
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import parameters from a toml table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import parameters from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import parameters from toml
END TYPE CSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                   NewmarkBetaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Set the parameters of Newmark-beta method
!
! Selects the Newmark-beta method and stores `beta`, `gamma` and `form`.
! This method is a composite method with one substep.
!
! The routine first resets the object to its defaults. Then it stores
! the parameters. It does not compute the coefficients. Call
! `Initiate(dt)` afterwards.
!
! The coefficients are the same as those of `SDAlgorithm2_`.
!
! @note
! In the u-form, `beta` must not be zero.
! @endnote
!
! Changes:
!   - 2026-12-17: The initial guess of the u-form is the predictor of the
!     displacement, as in `SDAlgorithm2_`. Before, it was zero.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_NewmarkBetaMethod(obj, beta, gamma, form)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Default is 0.25
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma
    !! Default is 0.5
    CHARACTER(*), OPTIONAL, INTENT(IN) :: form
    !! "U" (default) or "A"
  END SUBROUTINE obj_NewmarkBetaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                         BatheMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Set the parameters of Bathe method
!
! Selects the Bathe method and stores its parameters and `form`.
! This method is a composite method with two substeps.
!
! The routine first resets the object to its defaults. Then it stores
! the parameters and computes the weights `b0`, `b1` and `b2`. It does
! not compute the other coefficients. Call `Initiate(dt)` afterwards.
!
! The first substep is the trapezoidal rule from tn to
! tn + s dt, where s is `splittingRatio`. The second substep is the
! three point backward Euler rule from tn to t(n+1).
! It uses the weights in these two updates.
!
! $$ V_{n+1} = V_n + dt (b_0 A_n + b_1 A_{n+s} + b_2 A_{n+1}) $$
! $$ U_{n+1} = U_n + dt (b_0 V_n + b_1 V_{n+s} + b_2 V_{n+1}) $$
!
! The weights depend on the arguments you give.
!
! - If `rhoInf` is present, the method is rho-infinity-Bathe.
!   Let r be `rhoInf`.
!   Then b1 = (r + 1)/(2 s (r - 1) + 4).
!   Also b0 = 1/2 + (s - 1) b1 and b2 = 1/2 - s b1.
! - Else, if `beta1` or `beta2` is present, the method is
!   beta1/beta2-Bathe. The defaults are beta1 = 1/3 and
!   beta2 = 1 - beta1. Then b0 = (1 - beta1) s.
!   Also b1 = (1 - beta2)(1 - s) + beta1 s and b2 = (1 - s) beta2.
! - Otherwise the method is gamma-Bathe.
!   Then b0 = b1 = 1/(2 (2 - s)) and b2 = (1 - s)/(2 - s).
!
! In every variant, b0 + b1 + b2 = 1.
!
! @note
! `b2` must not be zero.
! @endnote
!
! Changes:
!   - 2026-11-13: Only sets parameters; added form. The beta1/beta2
!     variant is used when beta1 or beta2 is present (before, rhoInf
!     was used). gamma is renamed splittingRatio.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/BatheMethod_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/BatheMethod_test_2.F90)
!   accuracy and dissipation
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_BatheMethod(obj, splittingRatio, rhoInf, beta1, &
                                    beta2, form)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: splittingRatio
    !! end of the first substep divided by `dt`,
    !! `0 < splittingRatio < 2`, default is 0.5
    REAL(DFP), OPTIONAL, INTENT(IN) :: rhoInf
    !! spectral radius at infinite frequency, `0 <= rhoInf <= 1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! parameter of beta1/beta2-Bathe, default 1/3
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! parameter of beta1/beta2-Bathe, default 1 - beta1
    CHARACTER(*), OPTIONAL, INTENT(IN) :: form
    !! "U" (default) or "A"
  END SUBROUTINE obj_BatheMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Compute the coefficients for a time step size
!
! Computes all coefficients of the method for the time step size `dt`.
! The coefficients depend on the method, its parameters, the form and
! the force evaluation option.
!
! The routine also sets `currentSubstep` to 1 and marks the object as
! initiated.
!
! @note
! Call `Initiate` again whenever `dt` or any parameter changes.
! @endnote
!
! @note
! In the u-form, `beta` must not be zero.
! In the Bathe method, `b2` must not be zero.
! A debug build checks both and raises an error.
! @endnote
!
! You can call `Initiate` without a method routine. The object is then
! the default gamma-Bathe method, with `splittingRatio = 0.5` and
! `b0 = b1 = b2 = 1/3`.
!
! Changes:
!   - 2026-12-17: Works on a default object. Before, its weights were
!     zero, and the coefficients of the second substep were not finite.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/Initiate_test_2.F90)
!   default object
!
! See also: [[obj_IsInitiated]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dt)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, dt > 0
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Returns true if the coefficients are up to date
!
! Tells whether the coefficients are up to date.
!
! The answer is true after `Initiate`. It becomes false after
! `NewmarkBetaMethod`, `BatheMethod`, `SetForm`, `SetForceEvaluation`
! or `Deallocate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `Initiate` has run since the last change
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Select the u-form or the a-form
!
! Stores the form of the algorithm. The u-form takes the displacement
! as the unknown. The a-form takes the acceleration as the unknown.
!
! The routine reads the first letter of `form` and ignores the case.
! An empty `form` is a blank, which is not a valid form.
!
! @note
! The routine marks the object as not initiated.
! Call `Initiate(dt)` again afterwards.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/SetForm_test_1.F90)
!
! See also: [[obj_GetForm]]

INTERFACE
  MODULE SUBROUTINE obj_SetForm(obj, form)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: form
    !! "U" or "A"
  END SUBROUTINE obj_SetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Get the form
!
! Returns the form of the algorithm. The default is "U".
!
! Returns:
!   ans : CHARACTER(1) - "U" if the displacement is the unknown,
!   "A" if the acceleration is the unknown
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/SetForm_test_1.F90)
!
! See also: [[obj_SetForm]]

INTERFACE
  MODULE FUNCTION obj_GetForm(obj) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "U" or "A"
  END FUNCTION obj_GetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Select how the force of a substep enters the algorithm
!
! Selects how the kernel supplies the force of each substep.
! The default is "interpolate".
!
! - With "interpolate", the kernel passes F(tn) and F(t(n+1)) for every
!   substep. The algorithm interpolates between them.
! - With "evaluate", the kernel passes the force at the time given by
!   `GetForceTime(tn, k)` as `F2`.
!
! The routine reads the first letter of `option` and ignores the case.
! An empty `option` is a blank, which is not a valid option.
!
! @note
! The routine marks the object as not initiated.
! Call `Initiate(dt)` again afterwards.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/SetForceEvaluation_test_1.F90)
!
! See also: [[obj_GetForceTime]], [[obj_GetForceEvaluation]]

INTERFACE
  MODULE SUBROUTINE obj_SetForceEvaluation(obj, option)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: option
    !! "interpolate" or "evaluate"
  END SUBROUTINE obj_SetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Get how the force of a substep enters the algorithm
!
! Returns the option that selects how the kernel supplies the force.
! The default is "I".
!
! Returns:
!   ans : CHARACTER(1) - "I" for interpolate, "E" for evaluate
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/SetForceEvaluation_test_1.F90)
!
! See also: [[obj_SetForceEvaluation]]

INTERFACE
  MODULE FUNCTION obj_GetForceEvaluation(obj) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "I" or "E"
  END FUNCTION obj_GetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetForceTime@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Get the time of the force of a substep
!
! Returns the time of the force of a substep.
! The time is `t + forceTime(substep) * dt`, where `t` is the start of
! the step and `dt` is the time step size of the last `Initiate`.
!
! A kernel that uses the "evaluate" option evaluates its loads at this
! time.
!
! @note
! Call `Initiate` before this function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - force time of the substep
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/GetSubstepTime_test_1.F90)
!
! See also: [[obj_GetSubstepTime]]

INTERFACE
  MODULE FUNCTION obj_GetForceTime(obj, t, substep) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    INTEGER(I4B), INTENT(IN) :: substep
    !! substep number, `1 <= substep <= totalSubstep`
    REAL(DFP) :: ans
    !! force time of the substep
  END FUNCTION obj_GetForceTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetSubstepTime@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Get the end time of a substep
!
! Returns the end time of a substep.
! The time is `t + substepTime(substep) * dt`, where `t` is the start
! of the step.
!
! The unknown of the substep and its Dirichlet values belong to this
! time.
!
! @note
! Call `Initiate` before this function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - end time of the substep
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/GetSubstepTime_test_1.F90)
!
! See also: [[obj_GetForceTime]]

INTERFACE
  MODULE FUNCTION obj_GetSubstepTime(obj, t, substep) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    INTEGER(I4B), INTENT(IN) :: substep
    !! substep number, `1 <= substep <= totalSubstep`
    REAL(DFP) :: ans
    !! end time of the substep
  END FUNCTION obj_GetSubstepTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTotalSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Get the number of substeps
!
! Returns the number of substeps in one time step.
! `Initiate` sets it. It is 0 before `Initiate`.
!
! Returns:
!   ans : INTEGER(I4B) - number of substeps
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/UpdateCurrentSubstep_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/Deallocate_test_1.F90)
!   after `Deallocate`

INTERFACE
  MODULE FUNCTION obj_GetTotalSubstep(obj) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    INTEGER(I4B) :: ans
    !! number of substeps
  END FUNCTION obj_GetTotalSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetCurrentSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Get the current substep
!
! Returns the number of the current substep.
! It starts at 1 and changes with `UpdateCurrentSubstep`.
!
! Returns:
!   ans : INTEGER(I4B) - current substep
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/UpdateCurrentSubstep_test_1.F90)
!
! See also: [[obj_UpdateCurrentSubstep]]

INTERFACE
  MODULE FUNCTION obj_GetCurrentSubstep(obj) RESULT(ans)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    INTEGER(I4B) :: ans
    !! current substep
  END FUNCTION obj_GetCurrentSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                                UpdateCurrentSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Go to the next substep
!
! Moves the current substep to the next one. After the last substep,
! the current substep goes back to 1.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/UpdateCurrentSubstep_test_1.F90)
!
! See also: [[obj_GetCurrentSubstep]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateCurrentSubstep(obj)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_UpdateCurrentSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                                           MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Set the zero flags from the coefficients
!
! Sets the zero flags from the coefficients. Each flag is true if the
! matching coefficient is zero. The flags cover `tanmat`, `rhs`,
! `rhs_f1`, `rhs_f2`, `dis`, `vel`, `acc` and `initialGuess`. Other
! routines use them to skip work.
!
! Only zero and subnormal values are zero. The coefficients contain
! powers of `dt`, so a coefficient can be small but not zero, for
! example the stiffness entries of `tanmat` in the a-form. Such a
! coefficient keeps a false flag.
!
! If the coefficients are not allocated, it does nothing.
! `Initiate` calls this routine.
!
! Changes:
!
!   - 2027-01-02: Flags only zero and subnormal values. Before, it also
!     flagged every coefficient with `|c| <= 1e-10` (#1980).
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/MakeZeros_test_1.F90)
!   small coefficients for a small dt
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Reset parameters and deallocate coefficients
!
! Resets the object to its defaults. The method is "BATH", the form is
! "U" and the force evaluation option is "I". The object is no longer
! initiated, and the current substep is 1.
!
! It resets `dt` and all method parameters, and frees the coefficients.
! The number of substeps becomes 0. The weights become
! `b0 = b1 = b2 = 1/3`, which is gamma-Bathe with
! `splittingRatio = 0.5`.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/Deallocate_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/Initiate_test_2.F90)
!   `Initiate` after `Deallocate`

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Display the content
!
! Writes `msg` first. Then it writes the name, form, force evaluation
! option, initiation flag, substep counts, `dt` and the method
! parameters.
!
! If the coefficients exist, it also writes them for each substep.
! It then writes `dis`, `vel` and `acc`.
!
! Changes:
!
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/Deallocate_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/Display_test_1.F90)
!   `INTENT(IN)` object

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(CSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Import data from toml table
!
! Sets the algorithm from a toml table.
! The routine first resets the object to its defaults.
!
! The table has these keys.
!
! - `methodName` selects the method. The default is "Bathe". The routine
!   reads the first four letters and ignores the case.
! - `form` is "U" (default) or "A".
! - `forceEvaluation` is "interpolate" (default) or "evaluate".
! - `dt` is the time step size. It is optional.
! - A sub table named after `methodName` holds the method parameters.
!
! The sub table of a Bathe method can hold `splittingRatio` (or `gamma`),
! `rhoInf`, `beta1` and `beta2`. The names "Bathe", "GammaBathe",
! "GBathe", "BetaBathe", "BBathe", "RhoBathe" and "RBathe" select it.
! If a "Rho" name has no `rhoInf`, the routine uses `rhoInf = 0`.
! If a "Beta" name has no `beta1` and `beta2`, it uses `beta1 = 1/3`.
!
! The sub table of a Newmark method can hold `beta` and `gamma`.
! The names "Newmark" and "Trapezoidal" select it.
!
! A missing parameter takes the default of the method routine.
! If `dt` is present, the routine calls `Initiate(dt)`.
! Otherwise the kernel must call `Initiate` before use.
!
! @note
! An unknown `methodName` raises an error in debug mode. Release builds
! skip the check and keep the default parameters. The routine compares
! the first four letters of `methodName`. A shorter name, also an empty
! one, is padded with blanks and is unknown.
! @endnote
!
! ```toml
! [timeIntegration]
! methodName = "Bathe"
! form = "U"
! forceEvaluation = "interpolate"
! [timeIntegration.Bathe]
! splittingRatio = 0.5
! rhoInf = 0.0
! ```
!
! Changes:
!   - 2026-11-13: Added form, forceEvaluation and dt keys, the Newmark
!     method and the splittingRatio key. Removed the single step methods
!     through SDAlgorithm2_.
!   - 2026-12-18: A `methodName`, `form` or `forceEvaluation` shorter
!     than the part that is read is padded with blanks. Before, the
!     routine read past the end of the value.
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|CSDAlgorithm2/examples/ImportFromToml_test_3.F90)
!   short and empty values
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-07-03
! summary: Import data from a toml file
!
! Reads the table `tomlName` of a toml file and sets the algorithm from
! it. The keys of the table are the same as in [[obj_ImportFromToml1]].
!
! Give the toml content in one of two ways.
!
! - Pass an open file in `afile`.
! - Pass the name of the file in `filename`.
!
! In debug mode, the routine stops with an error if the table is not
! found. It also prints the table if `printToml` is true.
!
! Changes:
!
!   - 2026-12-17: `printToml = .FALSE.` prints nothing
!
! Examples
!
! - [test 1](|classes|CSDAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|CSDAlgorithm2/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(CSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

END MODULE CSDAlgorithm2_Class
