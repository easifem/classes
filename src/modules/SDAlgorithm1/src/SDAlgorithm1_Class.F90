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

MODULE SDAlgorithm1_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: SDAlgorithm1_

!----------------------------------------------------------------------------
!                                                             SDAlgorithm1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-24
! summary: Single step semi discrete algorithm for first order systems
!
! The object holds the parameters of a single step method. It also
! holds the coefficients that a kernel needs to assemble and solve one
! time step of
!
! $$ M \dot{u} + K u = F $$
!
! A method routine (`AlphaMethod`) or `ImportFromToml` sets the
! parameters and computes no coefficients. `Initiate(dt)` computes them,
! and they already contain the time step size `dt`. Call `Initiate` again
! whenever `dt` changes. The kernel takes the coefficients as they are:
!
! ```
! T   = tanmat(1) M + tanmat(2) K
! RHS = M (rhs_u1(1) Un + rhs_v1(1) Vn)
!     + K (rhs_u1(2) Un + rhs_v1(2) Vn)
!     + rhs_f2 F(n+1) + rhs_f1 F(n)
! ```
!
! Here `Un` and `Vn` are the solution and its time derivative at `tn`.
! The coefficient of the force is 1, so `RHS` has the units of force.
! After solving `T sol = RHS`, the state at `t(n+1)` is
!
! ```
! U = dis(1) Un + dis(2) Vn + dis(3) sol
! V = vel(1) Un + vel(2) Vn + vel(3) sol
! ```
!
! The initial guess of `sol` is `initialGuess(1) Un + initialGuess(2) Vn`.
!
! The alpha method is the generalized trapezoidal method. It writes the
! balance at the force time `t_f = tn + alpha dt`:
!
! $$ M \frac{U_{n+1} - U_n}{\Delta t}
!    + K \left( \alpha U_{n+1} + (1 - \alpha) U_n \right) = F(t_f) $$
!
! `alpha = 1/2` is the Crank-Nicolson method, and `alpha = 1` is the
! backward Euler method. The method is unconditionally stable for
! `alpha >= 1/2`.
!
! The kernel can get the force of the balance in one of two ways. The
! component `forceEvaluation` selects the way:
!
! - `"I"`, interpolate (default): `F(t_f) = (1 - alpha) F(n) +
!   alpha F(n+1)`, so `rhs_f1 = 1 - alpha` and `rhs_f2 = alpha`. The
!   kernel needs the forces at `tn` and `t(n+1)` and nothing else.
! - `"E"`, evaluate: the kernel evaluates the force at `t_f`, see
!   [[obj_GetForceTime]], and passes it as `F(n+1)`. Then `rhs_f1 = 0`
!   and `rhs_f2 = 1`.
!
! Both are equal when the force is linear in time inside the step.
!
! Changes:
!   - 2026-12-05: The coefficients contain `dt` and are computed by
!     `Initiate(dt)`; the method routine only stores parameters. Added
!     `alpha`, `dt`, `forceEvaluation` and `forceTime`. Removed the user
!     defined method.
!
! See also: [[SDAlgorithm2_]]

TYPE :: SDAlgorithm1_
  CHARACTER(4) :: name = "ALPH"
  !! name of the method: ALPH (alpha method)
  LOGICAL(LGT) :: isInit = math%no
  !! true after Initiate, false after a parameter changes

  REAL(DFP) :: alpha = math%half
  !! parameter of the alpha method, 0 < alpha <= 1
  REAL(DFP) :: dt = math%zero
  !! time step size used in the last Initiate
  CHARACTER(1) :: forceEvaluation = "I"
  !! I: interpolate the force, E: evaluate the force at the force time
  REAL(DFP) :: forceTime = math%one
  !! force time ratio, `t_f = tn + forceTime * dt`, set by Initiate

  REAL(DFP) :: tanmat(2) = math%zero
  !! coefficients of M and K in the tangent matrix
  LOGICAL(LGT) :: tanmat_zero(2) = math%yes
  !! true where `tanmat` is zero

  REAL(DFP) :: rhs_u1(2) = math%zero
  !! coefficients of M Un and K Un in the right hand side
  LOGICAL(LGT) :: rhs_u1_zero(2) = math%yes
  !! true where `rhs_u1` is zero

  REAL(DFP) :: rhs_v1(2) = math%zero
  !! coefficients of M Vn and K Vn in the right hand side
  LOGICAL(LGT) :: rhs_v1_zero(2) = math%yes
  !! true where `rhs_v1` is zero

  REAL(DFP) :: rhs_f1 = math%zero
  !! coefficient of the force at tn in the right hand side
  LOGICAL(LGT) :: rhs_f1_zero = math%yes
  !! true if `rhs_f1` is zero

  REAL(DFP) :: rhs_f2 = math%zero
  !! coefficient of the force at t(n+1) in the right hand side
  LOGICAL(LGT) :: rhs_f2_zero = math%yes
  !! true if `rhs_f2` is zero

  REAL(DFP) :: dis(3) = math%zero
  !! coefficients of Un, Vn and sol in the solution at t(n+1)
  LOGICAL(LGT) :: dis_zero(3) = math%yes
  !! true where `dis` is zero

  REAL(DFP) :: vel(3) = math%zero
  !! coefficients of Un, Vn and sol in the time derivative at t(n+1)
  LOGICAL(LGT) :: vel_zero(3) = math%yes
  !! true where `vel` is zero

  REAL(DFP) :: initialGuess(2) = math%zero
  !! coefficients of Un and Vn in the initial guess of sol
  LOGICAL(LGT) :: initialGuess_zero(2) = math%yes
  !! true where `initialGuess` is zero

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset parameters and coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Set the zero flags from the coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: AlphaMethod => obj_AlphaMethod
  !! Set the parameters of the alpha method
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Compute the coefficients for a time step size
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! True if the coefficients are computed
  PROCEDURE, PUBLIC, PASS(obj) :: SetForceEvaluation => &
    obj_SetForceEvaluation
  !! Select how the force is obtained, interpolate or evaluate
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceEvaluation => &
    obj_GetForceEvaluation
  !! Get how the force is obtained, I or E
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceTime => obj_GetForceTime
  !! Get the time at which the force is evaluated
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import parameters from a toml table
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import parameters from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import parameters from toml
END TYPE SDAlgorithm1_

!----------------------------------------------------------------------------
!                                                         AlphaMethod@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the parameters of the alpha method
!
! The routine resets the object and stores `alpha`. It keeps the force
! evaluation option, so you can call `SetForceEvaluation` before or after
! it. It does not compute the coefficients, so call `Initiate(dt)`
! afterwards.
!
! The alpha method is the generalized trapezoidal method, see
! [[SDAlgorithm1_]]. `alpha = 1/2` is the Crank-Nicolson method, and
! `alpha = 1` is the backward Euler method. The method is
! unconditionally stable for `alpha >= 1/2`.
!
! @note
! `alpha` must satisfy `0 < alpha <= 1`. The update of the time
! derivative divides by `alpha`, so the forward Euler method
! (`alpha = 0`) is not available. In debug mode `Initiate` raises an
! error for other values.
! @endnote
!
! Changes:
!   - 2026-12-05: Only stores `alpha`; `Initiate(dt)` computes the
!     coefficients.
!   - 2026-12-17: Keeps the force evaluation option.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/AlphaMethod_test_1.F90)
! - [test 2](|classes|SDAlgorithm1/examples/AlphaMethod_test_2.F90)
!   the force evaluation option is kept
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_AlphaMethod(obj, alpha)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! parameter of the alpha method, 0 < alpha <= 1; default 0.5
  END SUBROUTINE obj_AlphaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Compute the coefficients for a time step size
!
! The routine computes all coefficients from the stored parameters, see
! [[SDAlgorithm1_]]. The coefficients contain `dt`, so the kernel does
! not multiply them by `dt`. Call it again whenever `dt` or a parameter
! changes.
!
! For the alpha method with `h = dt` it gives
!
! - `tanmat = [1/h, alpha]` and `rhs_u1 = [1/h, alpha - 1]`;
! - `rhs_v1 = [0, 0]`;
! - `rhs_f1 = 1 - alpha` and `rhs_f2 = alpha` (interpolate), or
!   `rhs_f1 = 0` and `rhs_f2 = 1` (evaluate);
! - `dis = [0, 0, 1]`, because `sol` is the solution at `t(n+1)`;
! - `vel = [-1/(alpha h), -(1 - alpha)/alpha, 1/(alpha h)]`;
! - `initialGuess = [1, (1 - alpha) h]`.
!
! It also sets `forceTime = alpha`, stores `dt`, sets the zero flags and
! marks the object as initiated.
!
! @note
! `dt` must be positive. In debug mode the routine raises an error in
! three cases. These are a non-positive `dt`, an `alpha` outside
! `0 < alpha <= 1`, and an unknown method name.
! @endnote
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/Initiate_test_1.F90)
!   coefficients for several `alpha` values, and a time loop
!
! See also: [[obj_IsInitiated]], [[obj_GetForceTime]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dt)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, dt > 0
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Returns true if the coefficients are computed
!
! Returns:
!   ans : LOGICAL(LGT) - true after `Initiate`; false after
!   `AlphaMethod`, `SetForceEvaluation`, `ImportFromToml` without `dt`,
!   or `DEALLOCATE`
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/AlphaMethod_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(SDAlgorithm1_), INTENT(IN) :: obj
    !! algorithm object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Select how the force of the balance is obtained
!
! The routine stores the option, `"interpolate"` or `"evaluate"`. Only
! the first letter is used, and the case does not matter. It marks the
! object as not initiated, so call `Initiate(dt)` again.
!
! With interpolate, the kernel passes the forces at `tn` and `t(n+1)`.
! The weights are `rhs_f1 = 1 - forceTime` and `rhs_f2 = forceTime`.
!
! With evaluate, the kernel passes the force at `GetForceTime(tn)` as
! `F(n+1)`. The weights are `rhs_f1 = 0` and `rhs_f2 = 1`.
!
! In a debug build, any other option raises an error. This includes an
! empty string.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/SetForceEvaluation_test_1.F90)
! - [test 2](|classes|SDAlgorithm1/examples/ImportFromToml_test_4.F90)
!   empty string
!
! See also: [[obj_GetForceTime]], [[obj_GetForceEvaluation]]

INTERFACE
  MODULE SUBROUTINE obj_SetForceEvaluation(obj, option)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: option
    !! "interpolate" or "evaluate"
  END SUBROUTINE obj_SetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Get how the force of the balance is obtained
!
! Returns:
!   ans : CHARACTER(1) - "I" for interpolate, "E" for evaluate
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/SetForceEvaluation_test_1.F90)
!
! See also: [[obj_SetForceEvaluation]]

INTERFACE
  MODULE FUNCTION obj_GetForceEvaluation(obj) RESULT(ans)
    CLASS(SDAlgorithm1_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "I" or "E"
  END FUNCTION obj_GetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetForceTime@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Get the time at which the force of the balance is evaluated
!
! The routine returns `t + forceTime * dt`. Here `t` is the time `tn` at
! the start of the step, and `dt` is the time step size of the last
! `Initiate`. For the alpha method `forceTime = alpha`. A kernel that
! uses `forceEvaluation = "evaluate"` evaluates its loads at this time.
!
! @note
! The object must be initiated. In debug mode the routine raises an
! error otherwise.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - force time `tn + forceTime * dt`
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/GetForceTime_test_1.F90)
!
! See also: [[obj_SetForceEvaluation]]

INTERFACE
  MODULE FUNCTION obj_GetForceTime(obj, t) RESULT(ans)
    CLASS(SDAlgorithm1_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    REAL(DFP) :: ans
    !! force time `tn + forceTime * dt`
  END FUNCTION obj_GetForceTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                           MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the zero flags from the coefficients
!
! The routine sets each `*_zero` flag to true where the matching
! coefficient is zero, within a small tolerance. A kernel can skip the
! terms with a zero coefficient. `Initiate` calls it.
!
! Call it yourself only after you change a coefficient by hand.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/MakeZeros_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Display the content
!
! The routine prints `msg` first. Then it prints the parameters, the
! coefficients and their zero flags, one per line, each with its name.
! It prints to `unitno`, or to the screen if `unitno` is absent.
!
! Changes:
!
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(SDAlgorithm1_), INTENT(IN) :: obj
    !! algorithm object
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
! summary: Reset parameters and coefficients
!
! The routine sets all parameters and coefficients to their default
! values and marks the object as not initiated. The defaults are
! `name = "ALPH"`, `alpha = 0.5`, `forceEvaluation = "I"` and
! `forceTime = 1`. All other values become zero, and all zero flags
! become true.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Import parameters from a toml table
!
! The table gives these keys:
!
! - `methodName`: the name of the method, default `"alphaMethod"`. Only
!   the first four letters are used, and the case does not matter.
! - `forceEvaluation`: `"interpolate"` (default) or `"evaluate"`.
! - `dt`: optional time step size. If it is given, the routine calls
!   `Initiate(dt)`; otherwise the kernel must call it.
! - A sub table named after `methodName` with the parameters of the
!   method. For the alpha method this is `alpha` (default 0.5).
!
! ```toml
! [timeIntegration]
! methodName = "alphaMethod"
! forceEvaluation = "interpolate"
! dt = 0.1
! [timeIntegration.alphaMethod]
! alpha = 0.5
! ```
!
! An unknown `methodName` raises an error in debug mode. A name with
! fewer than four letters is also unknown.
!
! Changes:
!   - 2026-12-05: Added the `forceEvaluation` and `dt` keys. Removed the
!     user defined coefficient tables.
!   - 2026-12-17: A `methodName` with fewer than four letters is safe.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/ImportFromToml_test_1.F90)
!   with `dt` and an `alpha` value
! - [test 2](|classes|SDAlgorithm1/examples/ImportFromToml_test_2.F90)
!   with upper case names and a missing `alpha`
! - [test 4](|classes|SDAlgorithm1/examples/ImportFromToml_test_4.F90)
!   with short names
!
! See also: [[obj_AlphaMethod]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Import parameters from a toml file
!
! The routine reads the toml file, finds the table `tomlName`, and calls
! [[obj_ImportFromToml1]] with it.
!
! In a debug build, the routine also prints the table if `printToml` is
! true.
!
! Changes:
!
!   - 2026-12-17: `printToml = .FALSE.` prints nothing
!
! Examples
!
! - [test 1](|classes|SDAlgorithm1/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|SDAlgorithm1/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|SDAlgorithm1/examples/ImportFromToml_test_3.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml)
    CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table of the algorithm
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when afile is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SDAlgorithm1_Class
