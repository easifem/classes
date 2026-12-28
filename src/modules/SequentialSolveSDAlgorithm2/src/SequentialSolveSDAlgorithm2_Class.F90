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
! date: 2026-12-26
! summary: Single step algorithms with several linear solves per time
!   step
!
! This module defines [[SequentialSolveSDAlgorithm2_]]. It holds the
! Bathe methods and the diagonally implicit and explicit Runge-Kutta
! and Runge-Kutta-Nystrom methods for `M A + C V + K U = F`.

MODULE SequentialSolveSDAlgorithm2_Class
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: SequentialSolveSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                SequentialSolveSDAlgorithm2_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Single step algorithms with several linear solves per time
!   step
!
! Each method of this type is a Runge-Kutta-Nystrom method of `s`
! stages for `M A + C V + K U = F`. The matrix `A`, the weights `b` and
! the times `c` of its tableau give the velocity. The matrix `Abar` and
! the weights `bbar` give the displacement. Stage `i` has the state
!
! `U_i = Un + dt r_i Vn + dt^2 sum_j abar_ij A_j`,
! `V_i = Vn + dt sum_j a_ij A_j`,
!
! with `r_i = sum_j a_ij`. Its acceleration `A_i` solves the balance at
! `tn + c_i dt`: `M A_i + C V_i + K U_i = F`. The state at `t(n+1)` is
!
! `U(n+1) = Un + dt (sum_j b_j) Vn + dt^2 sum_j bbar_j A_j`,
! `V(n+1) = Vn + dt sum_j b_j A_j`.
!
! Without `Abar` and `bbar` the method is the Runge-Kutta method of
! `(A, b, c)` applied to the first order form with the state `(U, V)`:
! `Abar = A A` and `bbar = A^T b`. Then `U_i = Un + dt sum_j a_ij V_j`
! and `U(n+1) = Un + dt sum_j b_j V_j`.
!
! `A` and `Abar` must be lower triangular, so each stage depends only on
! itself and the stages before it. Each stage is one substep with one
! linear solve, with two exceptions:
!
! - If the first stage is explicit at `tn`, its acceleration is `An`.
!   This needs `c_1 = 0` and a zero first row of `A` and `Abar`. The
!   stage needs no solve. The method then needs an `An` that satisfies
!   the balance at `tn`.
! - The method is stiffly accurate if the last row of `A` is `b` and
!   the last row of `Abar` is `bbar`. Otherwise a last substep computes
!   `A(n+1)` from the balance at `t(n+1)`. This substep solves with `M`
!   only.
!
! In two kinds of substeps the displacement does not depend on the
! unknown:
!
! - a stage with `abar_ii = 0`, for a Runge-Kutta method `a_ii = 0`,
! - the last substep of a method that is not stiffly accurate.
!
! These substeps work only in the a-form. There, a kernel cannot impose
! a Dirichlet displacement through their unknown. It needs the
! acceleration of the boundary.
!
! The methods are
!
! - the Bathe methods, name `BATH`, see `BatheMethod`,
! - the Runge-Kutta presets `SDIRK2`, `SDIRK3`, `TRBDF2` and `RK4`, see
!   `RungeKuttaMethod`,
! - a tableau of the user, name `BUTCHER`, see `ButcherTableauMethod`.
!
! The guess of the acceleration of every substep is `An`. The guess of
! the displacement is the displacement of the substep with its
! acceleration replaced by `An`.
!
! A method routine or `ImportFromToml` chooses the method. Then
! `Initiate(dt)` computes the coefficients.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/BatheMethod_test_1.F90)
! - [test 2](|classes|SequentialSolveSDAlgorithm2/examples/RungeKuttaMethod_test_1.F90)
!   order of accuracy of the presets
!
! See also: [[AbstractSingleStepSDAlgorithm2_]]

TYPE, EXTENDS(AbstractSingleStepSDAlgorithm2_) :: &
  SequentialSolveSDAlgorithm2_
  REAL(DFP) :: splittingRatio = math%half
  !! Bathe: end of the first substep divided by `dt`
  REAL(DFP) :: rhoInf = math%zero
  !! Bathe: spectral radius at infinite frequency of rho-infinity-Bathe
  REAL(DFP) :: beta1 = math%zero
  !! Bathe: parameter of beta1/beta2-Bathe
  REAL(DFP) :: beta2 = math%zero
  !! Bathe: parameter of beta1/beta2-Bathe
  REAL(DFP), ALLOCATABLE :: butcherA(:, :)
  !! matrix `A` of the Butcher tableau, `(s, s)`
  REAL(DFP), ALLOCATABLE :: butcherB(:)
  !! weights `b` of the Butcher tableau, `(s)`
  REAL(DFP), ALLOCATABLE :: butcherC(:)
  !! times `c` of the stages divided by `dt`, `(s)`
  REAL(DFP), ALLOCATABLE :: butcherAbar(:, :)
  !! matrix `Abar` of the displacement, `(s, s)`; not allocated for a
  !! Runge-Kutta method, which has `Abar = A A`
  REAL(DFP), ALLOCATABLE :: butcherBbar(:)
  !! weights `bbar` of the displacement, `(s)`; not allocated for a
  !! Runge-Kutta method, which has `bbar = A^T b`
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: BatheMethod => obj_BatheMethod
  !! Chooses a Bathe method
  PROCEDURE, PUBLIC, PASS(obj) :: RungeKuttaMethod => obj_RungeKuttaMethod
  !! Chooses a Runge-Kutta preset by name
  PROCEDURE, PUBLIC, PASS(obj) :: ButcherTableauMethod => &
    obj_ButcherTableauMethod
  !! Chooses the Runge-Kutta or Runge-Kutta-Nystrom method of a tableau
  PROCEDURE, PUBLIC, PASS(obj) :: SetDefinition => obj_SetDefinition
  !! Fills the a-form definition of the method
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Resets the object to the state of a new object
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the method and the settings from a toml table
END TYPE SequentialSolveSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                        BatheMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose a Bathe method
!
! Selects the Bathe method with the splitting ratio `s` and stores its
! parameters. The first substep is the trapezoidal rule from `tn` to
! `tn + s dt`. The second substep is the three point backward Euler rule
! from `tn` to `t(n+1)`, with the weights `b0`, `b1` and `b2`:
!
! $$ V_{n+1} = V_n + dt (b_0 A_n + b_1 A_{n+s} + b_2 A_{n+1}) $$
! $$ U_{n+1} = U_n + dt (b_0 V_n + b_1 V_{n+s} + b_2 V_{n+1}) $$
!
! The method is the Runge-Kutta method with `c = (0, s, 1)`,
! `b = (b0, b1, b2)` and the rows `(0, 0, 0)`, `(s/2, s/2, 0)` and
! `(b0, b1, b2)` of `A`. Its first stage is `An`, so it has two
! substeps.
!
! The weights depend on the arguments you give.
!
! - If `rhoInf` is present, the method is rho-infinity-Bathe. With
!   `r = rhoInf`, `b1 = (r + 1)/(2 s (r - 1) + 4)`,
!   `b0 = 1/2 + (s - 1) b1` and `b2 = 1/2 - s b1`.
! - Else, if `beta1` or `beta2` is present, the method is
!   beta1/beta2-Bathe. The defaults are `beta1 = 1/3` and
!   `beta2 = 1 - beta1`. Then `b0 = (1 - beta1) s`,
!   `b1 = (1 - beta2)(1 - s) + beta1 s` and `b2 = (1 - s) beta2`.
! - Otherwise the method is gamma-Bathe, with `b0 = b1 = 1/(2 (2 - s))`
!   and `b2 = (1 - s)/(2 - s)`.
!
! The parameters and the coefficients are those of `CSDAlgorithm2_`. The
! guess of the displacement of the u-form is the displacement for
! `A = An`; `CSDAlgorithm2_` uses zero.
!
! With `b2 = 0` the second substep is explicit. It then works only in
! the a-form.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards. In debug builds it
! checks `0 < splittingRatio < 2` and `0 <= rhoInf <= 1`.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/BatheMethod_test_1.F90)
!   same coefficients as `CSDAlgorithm2_`
! - [test 2](|classes|SequentialSolveSDAlgorithm2/examples/BatheMethod_test_2.F90)
!   guess of the u-form, tableau, checks of the parameters

INTERFACE
  MODULE SUBROUTINE obj_BatheMethod(obj, splittingRatio, rhoInf, beta1, &
                                    beta2, FORM)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: splittingRatio
    !! end of the first substep divided by `dt`,
    !! `0 < splittingRatio < 2`, default is 0.5
    REAL(DFP), OPTIONAL, INTENT(IN) :: rhoInf
    !! spectral radius at infinite frequency, `0 <= rhoInf <= 1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! parameter of beta1/beta2-Bathe, default is 1/3
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! parameter of beta1/beta2-Bathe, default is `1 - beta1`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_BatheMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                   RungeKuttaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose a Runge-Kutta preset by name
!
! Selects one of these Runge-Kutta methods. Case does not matter in
! `name`.
!
! - `"SDIRK2"`: the two stage L-stable method of Alexander (1977), order
!   2, with `g = 1 - 1/sqrt(2)`, `c = (g, 1)`, `b = (1 - g, g)` and the
!   rows `(g, 0)` and `(1 - g, g)` of `A`. Two substeps.
! - `"SDIRK3"`: the three stage L-stable method of Alexander (1977),
!   order 3, with `g = 0.43586652...`, the root of
!   `x^3 - 3 x^2 + 3/2 x - 1/6` in `(1/6, 1/2)`. Three substeps.
! - `"TRBDF2"`: the TR-BDF2 method of Bank et al. (1985), order 2, with
!   `g = 2 - sqrt(2)`. It is gamma-Bathe with `splittingRatio = g`. Two
!   substeps.
! - `"RK4"`: the classical explicit method of order 4. It is not stiffly
!   accurate, so its last substep computes `A(n+1)`. Four substeps,
!   each solves with `M`. It works only in the a-form.
!
! SDIRK2, SDIRK3 and TR-BDF2 are stiffly accurate and work in both
! forms.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards. In debug builds an
! unknown name raises an error; no method is then chosen.
!
! Reference: R. Alexander, Diagonally implicit Runge-Kutta methods for
! stiff O.D.E.'s, SIAM J. Numer. Anal. 14 (1977) 1006-1021.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/RungeKuttaMethod_test_1.F90)
!   order of accuracy
! - [test 2](|classes|SequentialSolveSDAlgorithm2/examples/RungeKuttaMethod_test_2.F90)
!   substeps, forms and names

INTERFACE
  MODULE SUBROUTINE obj_RungeKuttaMethod(obj, name, FORM)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: name
    !! `"SDIRK2"`, `"SDIRK3"`, `"TRBDF2"` or `"RK4"`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_RungeKuttaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                               ButcherTableauMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the Runge-Kutta or Runge-Kutta-Nystrom method of a
!   tableau
!
! Selects the method with the tableau `(a, b, c)` and stores it. Its
! name is `BUTCHER`. With `abar` and `bbar` it is the Runge-Kutta-Nystrom
! method with these coefficients of the displacement. Without them it is
! the Runge-Kutta method of `(a, b, c)`. See
! [[SequentialSolveSDAlgorithm2_]].
!
! `a` and `abar` must be lower triangular: explicit and diagonally
! implicit methods are possible. For example, Newmark-beta is the
! tableau
!
! `a = [[0, 0], [1 - gamma, gamma]]`, `b = [1 - gamma, gamma]`,
! `abar = [[0, 0], [1/2 - beta, beta]]`, `bbar = [1/2 - beta, beta]`.
!
! The method has one substep for each stage. It has one substep less if
! its first stage is explicit at `tn`. It has one more if it is not
! stiffly accurate.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards.
!
! @note
! In debug builds the routine raises an error in three cases:
!
! - the sizes do not match,
! - an entry above the diagonal of `a` or `abar` is not zero,
! - only one of `abar` and `bbar` is given.
!
! No method is then chosen.
! @endnote
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/ButcherTableauMethod_test_1.F90)
!   backward Euler, implicit midpoint, the tableau of Bathe, checks
! - [test 2](|classes|SequentialSolveSDAlgorithm2/examples/ButcherTableauMethod_test_2.F90)
!   Newmark-beta and central difference as Runge-Kutta-Nystrom
!   tableaus, checks

INTERFACE
  MODULE SUBROUTINE obj_ButcherTableauMethod(obj, a, b, c, abar, bbar, &
                                             FORM)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! matrix `A` of the tableau, `(s, s)`, lower triangular
    REAL(DFP), INTENT(IN) :: b(:)
    !! weights `b` of the tableau, `(s)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: c(:)
    !! times `c` of the stages divided by `dt`, `(s)`; default is the
    !! sums of the rows of `a`
    REAL(DFP), OPTIONAL, INTENT(IN) :: abar(:, :)
    !! matrix `Abar` of the displacement, `(s, s)`, lower triangular;
    !! give it with `bbar`; default is `a a`
    REAL(DFP), OPTIONAL, INTENT(IN) :: bbar(:)
    !! weights `bbar` of the displacement, `(s)`; give it with `abar`;
    !! default is `a^T b`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_ButcherTableauMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetDefinition@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Fill the a-form definition of the method
!
! `Initiate` calls this routine. It fills the definition of the
! substeps from the tableau, in the history
! `[Un, Vn, An, A_1, ..., A_K]`, see
! [[AbstractSingleStepSDAlgorithm2_:SetDefinition]] and
! [[SequentialSolveSDAlgorithm2_]].
!
! - The state of a substep is the state of its stage. The balance of a
!   substep has the weight 1 for its own state only.
! - The substep time and the force time are `c_i` of the stage. They
!   are 1 for the last substep of a method that is not stiffly
!   accurate.
! - The guess of the acceleration is `An`. The guess of the
!   displacement is the displacement of the substep with its own
!   acceleration replaced by `An`.
!
! Without a method, the routine allocates nothing, so `Initiate` raises
! an error in debug builds.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/RungeKuttaMethod_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetDefinition(obj, dt)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object, with its method chosen
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `dt > 0`
  END SUBROUTINE obj_SetDefinition
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Display the content
!
! Displays the content of [[AbstractSingleStepSDAlgorithm2_]], then the
! parameters of Bathe and the Butcher tableau.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/BatheMethod_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Reset the object to the state of a new object
!
! Resets the parameters of Bathe, deallocates the Butcher tableau and
! calls [[AbstractSingleStepSDAlgorithm2_:DEALLOCATE]] of the parent.
! Afterwards no method is chosen.
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/RungeKuttaMethod_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Import the method and the settings from a toml table
!
! The routine first resets the object. Then it reads `methodName`; case
! does not matter.
!
! - A name that starts with `Bathe` chooses a Bathe method. Its sub table,
!   named after `methodName`, can hold `splittingRatio` (or `gamma`),
!   `rhoInf`, `beta1` and `beta2`, as for `CSDAlgorithm2_`. The names
!   `GammaBathe`, `RhoBathe` (`rhoInf` default 0) and `BetaBathe`
!   (`beta1` default 1/3) choose the variant also without parameters.
! - `SDIRK2`, `SDIRK3`, `TRBDF2` and `RK4` choose a Runge-Kutta preset.
! - `ButcherTableau` reads the tableau from its sub table: `a` (an array
!   of rows), `b`, and the optional `c`, `abar` (an array of rows) and
!   `bbar`.
!
! Then the routine reads `form`, `forceEvaluation` and `dt` with
! [[AbstractSingleStepSDAlgorithm2ImportFromToml]].
!
! ```toml
! [timeIntegration]
! methodName = "ButcherTableau"
! form = "A"
! dt = 0.01
! [timeIntegration.ButcherTableau]
! a = [[0.5]]
! b = [1.0]
! c = [0.5]
! ```
!
! @note
! In debug builds, a missing `methodName`, an unknown one and a
! `ButcherTableau` without `a` or `b` raise an error. So does a
! `ButcherTableau` with only one of `abar` and `bbar`. After an unknown
! name the routine reads no other key.
! @endnote
!
! Examples
!
! - [test 1](|classes|SequentialSolveSDAlgorithm2/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

END MODULE SequentialSolveSDAlgorithm2_Class
