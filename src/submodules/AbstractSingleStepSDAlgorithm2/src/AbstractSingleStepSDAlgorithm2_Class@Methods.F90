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

SUBMODULE(AbstractSingleStepSDAlgorithm2_Class) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "AbstractSingleStepSDAlgorithm2_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
CHARACTER(:), ALLOCATABLE :: msg
#endif

INTEGER(I4B) :: ii, kk

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = math%no

#ifdef DEBUG_VER
IF (.NOT. (dt .GT. math%zero)) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: dt must be positive')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

! the child allocates the coefficients and fills the a-form definition
CALL obj%SetDefinition(dt)

#ifdef DEBUG_VER
msg = CheckDefinition(obj)
IF (LEN(msg) .GT. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: '//msg)
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

! the unknown of substep k is its acceleration in the a-form history
DO kk = 1, obj%totalSubstep
  ii = obj%nhist + kk
  obj%stateAcc(:, kk) = math%zero
  obj%stateAcc(ii, kk) = math%one
END DO

IF (obj%FORM .EQ. "U") CALL ChangeToUForm(obj)

CALL SetTangentAndRHS(obj)

! the coefficient of the force is 1 in every substep
DO kk = 1, obj%totalSubstep
  IF (obj%forceEvaluation .EQ. "E") THEN
    obj%rhs_f1(kk) = math%zero
    obj%rhs_f2(kk) = math%one
  ELSE
    obj%rhs_f1(kk) = math%one - obj%forceTime(kk)
    obj%rhs_f2(kk) = obj%forceTime(kk)
  END IF
END DO

obj%dt = dt
obj%currentSubstep = math%one_i
obj%isInit = math%yes

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                               SetDefinition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetDefinition
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetDefinition()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the parent has no method: nothing is allocated, and Initiate raises
! the error

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetDefinition

!----------------------------------------------------------------------------
!                                                             CheckDefinition
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
! Returns an empty string if the definition of the child can be used.
! Otherwise it returns the reason. Substep k may use the entries
! j <= nhist+k of the history in its states and j < nhist+k in its
! guesses, and the states m <= k in its balance. The u-form needs a
! displacement that depends on the unknown of its substep.

FUNCTION CheckDefinition(obj) RESULT(ans)
  CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
  !! algorithm object, after SetDefinition
  CHARACTER(:), ALLOCATABLE :: ans
  !! empty, or the reason why the definition cannot be used

  CHARACTER(*), PARAMETER :: myName = "CheckDefinition()"
  INTEGER(I4B) :: ii, kk, nx
  LOGICAL(LGT) :: isok

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

  ans = ""

  isok = (obj%totalSubstep .GE. 1) .AND. ALLOCATED(obj%tanmat)
  IF (.NOT. isok) THEN
    ans = "no method is chosen: call a method routine or "// &
          "ImportFromToml first"
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF

  nx = obj%nhist + obj%totalSubstep

  substeps: DO kk = 1, obj%totalSubstep
    ii = obj%nhist + kk

    isok = .NOT. (ANY(ABS(obj%stateDis(ii + 1:nx, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%stateVel(ii + 1:nx, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%initialGuess(ii:nx, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%initialGuessU(ii:nx, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%massWeight(kk + 1:, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%dampWeight(kk + 1:, kk)) .GT. math%zero) &
                  .OR. ANY(ABS(obj%fintWeight(kk + 1:, kk)) .GT. math%zero))

    IF (.NOT. isok) THEN
      ans = "substep "//ToString(kk)//" uses the unknown of a "// &
            "later substep"
      EXIT substeps
    END IF

    isok = (obj%FORM .NE. "U") .OR. &
           (ABS(obj%stateDis(ii, kk)) .GT. math%zero)

    IF (.NOT. isok) THEN
      ans = "the displacement of substep "//ToString(kk)// &
            " does not depend on its unknown, so the u-form is not "// &
            "possible (for example beta = 0); use the a-form"
      EXIT substeps
    END IF
  END DO substeps

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
END FUNCTION CheckDefinition
#endif

!----------------------------------------------------------------------------
!                                                               ChangeToUForm
!----------------------------------------------------------------------------

! Change the history from x_a = [Un, Vn, An, A_1, ..., A_K] to
! x_u = [Un, Vn, An, U_1, ..., U_K], where U_k is the displacement of
! substep k. With U_k = sum_j stateDis(j,k) x_a(j) and d = stateDis(i,k),
! i = nhist+k, the acceleration is
!   A_k = (U_k - sum_{j<i} stateDis(j,k) x_a(j)) / d.
! So x_a = tmat x_u, where row i of tmat follows from the rows j < i.
! A coefficient vector c of x_a becomes c^T tmat for x_u. Entries that
! cancel to round-off are set to zero, see SnapToZero.

SUBROUTINE ChangeToUForm(obj)
  CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object, with the a-form definition

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ChangeToUForm()"
#endif

  INTEGER(I4B) :: ii, jj, kk, nh, nx
  REAL(DFP) :: tmat(obj%nhist + obj%totalSubstep, &
                    obj%nhist + obj%totalSubstep)
  REAL(DFP), DIMENSION(obj%nhist + obj%totalSubstep) :: arow, amag

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  nh = obj%nhist
  nx = nh + obj%totalSubstep

  tmat = math%zero
  DO ii = 1, nh
    tmat(ii, ii) = math%one
  END DO

  DO kk = 1, obj%totalSubstep
    ii = nh + kk
    arow = math%zero
    arow(ii) = math%one
    amag = arow
    DO jj = 1, ii - 1
      arow = arow - obj%stateDis(jj, kk) * tmat(jj, :)
      amag = amag + ABS(obj%stateDis(jj, kk)) * ABS(tmat(jj, :))
    END DO
    CALL SnapToZero(arow, amag)
    tmat(ii, :) = arow / obj%stateDis(ii, kk)
  END DO

  DO kk = 1, obj%totalSubstep
    obj%stateVel(:, kk) = ToUForm(obj%stateVel(:, kk))
    obj%stateAcc(:, kk) = ToUForm(obj%stateAcc(:, kk))
    obj%initialGuess(:, kk) = ToUForm(obj%initialGuessU(:, kk))
  END DO

  ! the displacement of substep k is the unknown U_k itself
  DO kk = 1, obj%totalSubstep
    obj%stateDis(:, kk) = math%zero
    obj%stateDis(nh + kk, kk) = math%one
  END DO

  obj%dis = ToUForm(obj%dis)
  obj%vel = ToUForm(obj%vel)
  obj%acc = ToUForm(obj%acc)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  ! c^T tmat, the coefficients of x_u from the coefficients c of x_a
  FUNCTION ToUForm(c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: c(:)
    !! coefficients of the a-form history
    REAL(DFP) :: ans(SIZE(c))
    !! coefficients of the u-form history

#ifdef DEBUG_VER
    CHARACTER(*), PARAMETER :: myName = "ToUForm()"
#endif

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[START] ')
#endif

    ans = MATMUL(c, tmat)
    CALL SnapToZero(ans, MATMUL(ABS(c), ABS(tmat)))

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  END FUNCTION ToUForm

END SUBROUTINE ChangeToUForm

!----------------------------------------------------------------------------
!                                                            SetTangentAndRHS
!----------------------------------------------------------------------------

! The balance of substep k is
!   sum_m massWeight(m,k) M A_m + dampWeight(m,k) C V_m
!     + fintWeight(m,k) K U_m = F,
! where m = 0 is the state at tn (x_1 = Un, x_2 = Vn, x_3 = An). With
! the states of the substeps, the coefficient of M is cM . x, and the
! same for C and K. The coefficient of the unknown x_i, i = nhist+k,
! goes to tanmat, the other coefficients go to rhs with the opposite
! sign. Coefficients that cancel to round-off are set to zero, see
! SnapToZero.

SUBROUTINE SetTangentAndRHS(obj)
  CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object, with the states in the history of its form

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetTangentAndRHS()"
#endif

  INTEGER(I4B) :: ii, kk, mm
  REAL(DFP), DIMENSION(obj%nhist + obj%totalSubstep) :: cm, cc, ck, &
                                                         mgm, mgc, mgk

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  DO kk = 1, obj%totalSubstep
    ii = obj%nhist + kk

    cm = math%zero
    cc = math%zero
    ck = math%zero

    cm(3) = obj%massWeight(0, kk)
    cc(2) = obj%dampWeight(0, kk)
    ck(1) = obj%fintWeight(0, kk)

    mgm = ABS(cm)
    mgc = ABS(cc)
    mgk = ABS(ck)

    DO mm = 1, kk
      cm = cm + obj%massWeight(mm, kk) * obj%stateAcc(:, mm)
      cc = cc + obj%dampWeight(mm, kk) * obj%stateVel(:, mm)
      ck = ck + obj%fintWeight(mm, kk) * obj%stateDis(:, mm)
      mgm = mgm + ABS(obj%massWeight(mm, kk)) * ABS(obj%stateAcc(:, mm))
      mgc = mgc + ABS(obj%dampWeight(mm, kk)) * ABS(obj%stateVel(:, mm))
      mgk = mgk + ABS(obj%fintWeight(mm, kk)) * ABS(obj%stateDis(:, mm))
    END DO

    CALL SnapToZero(cm, mgm)
    CALL SnapToZero(cc, mgc)
    CALL SnapToZero(ck, mgk)

    obj%tanmat(1, kk) = cm(ii)
    obj%tanmat(2, kk) = cc(ii)
    obj%tanmat(3, kk) = ck(ii)

    obj%rhs(:, :, kk) = math%zero
    obj%rhs(1, 1:ii - 1, kk) = -cm(1:ii - 1)
    obj%rhs(2, 1:ii - 1, kk) = -cc(1:ii - 1)
    obj%rhs(3, 1:ii - 1, kk) = -ck(1:ii - 1)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetTangentAndRHS

!----------------------------------------------------------------------------
!                                                                  SnapToZero
!----------------------------------------------------------------------------

! Set to zero the entries of val that cancel to round-off: |val(i)| is
! at most a few units of round-off of mag(i), the sum of the magnitudes
! of the terms of val(i). A coefficient that is zero in exact arithmetic
! then gets its zero flag in MakeZeros. A coefficient that is small
! because it contains a power of dt is not changed.

SUBROUTINE SnapToZero(val, mag)
  REAL(DFP), INTENT(INOUT) :: val(:)
  !! sums of terms
  REAL(DFP), INTENT(IN) :: mag(:)
  !! sums of the magnitudes of the terms

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SnapToZero()"
#endif

  REAL(DFP), PARAMETER :: tol = 16.0_DFP * EPSILON(1.0_DFP)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  WHERE (ABS(val) .LE. tol * mag) val = math%zero

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SnapToZero

!----------------------------------------------------------------------------
!                                                        AllocateCoefficients
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AllocateCoefficients
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AllocateCoefficients()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nx

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = totalSubstep .GE. 1
CALL AssertError1(isok, myName, "totalSubstep must be at least 1")
#endif

CALL DeallocateCoefficients(obj)

obj%totalSubstep = totalSubstep
nx = obj%nhist + totalSubstep

ALLOCATE (obj%tanmat(3, totalSubstep), &
          obj%tanmat_zero(3, totalSubstep), &
          obj%rhs(3, nx, totalSubstep), &
          obj%rhs_zero(3, nx, totalSubstep), &
          obj%rhs_f1(totalSubstep), obj%rhs_f1_zero(totalSubstep), &
          obj%rhs_f2(totalSubstep), obj%rhs_f2_zero(totalSubstep), &
          obj%forceTime(totalSubstep), obj%substepTime(totalSubstep), &
          obj%dis(nx), obj%dis_zero(nx), &
          obj%vel(nx), obj%vel_zero(nx), &
          obj%acc(nx), obj%acc_zero(nx), &
          obj%initialGuess(nx, totalSubstep), &
          obj%initialGuess_zero(nx, totalSubstep), &
          obj%initialGuessU(nx, totalSubstep), &
          obj%stateDis(nx, totalSubstep), &
          obj%stateDis_zero(nx, totalSubstep), &
          obj%stateVel(nx, totalSubstep), &
          obj%stateVel_zero(nx, totalSubstep), &
          obj%stateAcc(nx, totalSubstep), &
          obj%stateAcc_zero(nx, totalSubstep), &
          obj%massWeight(0:totalSubstep, totalSubstep), &
          obj%massWeight_zero(0:totalSubstep, totalSubstep), &
          obj%dampWeight(0:totalSubstep, totalSubstep), &
          obj%dampWeight_zero(0:totalSubstep, totalSubstep), &
          obj%fintWeight(0:totalSubstep, totalSubstep), &
          obj%fintWeight_zero(0:totalSubstep, totalSubstep))

obj%tanmat = math%zero
obj%rhs = math%zero
obj%rhs_f1 = math%zero
obj%rhs_f2 = math%zero
obj%forceTime = math%zero
obj%substepTime = math%zero
obj%dis = math%zero
obj%vel = math%zero
obj%acc = math%zero
obj%initialGuess = math%zero
obj%initialGuessU = math%zero
obj%stateDis = math%zero
obj%stateVel = math%zero
obj%stateAcc = math%zero
obj%massWeight = math%zero
obj%dampWeight = math%zero
obj%fintWeight = math%zero

obj%tanmat_zero = math%yes
obj%rhs_zero = math%yes
obj%rhs_f1_zero = math%yes
obj%rhs_f2_zero = math%yes
obj%dis_zero = math%yes
obj%vel_zero = math%yes
obj%acc_zero = math%yes
obj%initialGuess_zero = math%yes
obj%stateDis_zero = math%yes
obj%stateVel_zero = math%yes
obj%stateAcc_zero = math%yes
obj%massWeight_zero = math%yes
obj%dampWeight_zero = math%yes
obj%fintWeight_zero = math%yes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateCoefficients

!----------------------------------------------------------------------------
!                                                      DeallocateCoefficients
!----------------------------------------------------------------------------

! The coefficients are allocated together in obj_AllocateCoefficients

SUBROUTINE DeallocateCoefficients(obj)
  CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "DeallocateCoefficients()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (ALLOCATED(obj%tanmat)) THEN
    DEALLOCATE (obj%tanmat, obj%tanmat_zero, obj%rhs, obj%rhs_zero, &
                obj%rhs_f1, obj%rhs_f1_zero, obj%rhs_f2, obj%rhs_f2_zero, &
                obj%forceTime, obj%substepTime, obj%dis, obj%dis_zero, &
                obj%vel, obj%vel_zero, obj%acc, obj%acc_zero, &
                obj%initialGuess, obj%initialGuess_zero, &
                obj%initialGuessU, obj%stateDis, obj%stateDis_zero, &
                obj%stateVel, obj%stateVel_zero, obj%stateAcc, &
                obj%stateAcc_zero, obj%massWeight, obj%massWeight_zero, &
                obj%dampWeight, obj%dampWeight_zero, obj%fintWeight, &
                obj%fintWeight_zero)
  END IF

  obj%totalSubstep = math%zero_i

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE DeallocateCoefficients

!----------------------------------------------------------------------------
!                                                                 IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsInitiated()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isInit

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                                     SetForm
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetForm
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetForm()"
LOGICAL(LGT) :: isok
#endif

CHARACTER(1) :: aform

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the assignment cuts or pads the form to one character
aform = FORM
aform = UpperCase(aform)

#ifdef DEBUG_VER
isok = (aform .EQ. "U") .OR. (aform .EQ. "A")
CALL AssertError1(isok, myName, 'form must be "U" or "A"')
#endif

obj%FORM = aform
obj%isInit = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetForm

!----------------------------------------------------------------------------
!                                                                     GetForm
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetForm
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetForm()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%FORM

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetForm

!----------------------------------------------------------------------------
!                                                          SetForceEvaluation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetForceEvaluation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetForceEvaluation()"
LOGICAL(LGT) :: isok
#endif

CHARACTER(1) :: aopt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the assignment cuts or pads the option to one character
aopt = option
aopt = UpperCase(aopt)

#ifdef DEBUG_VER
isok = (aopt .EQ. "I") .OR. (aopt .EQ. "E")
CALL AssertError1(isok, myName, &
                  'forceEvaluation must be "interpolate" or "evaluate"')
#endif

obj%forceEvaluation = aopt
obj%isInit = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetForceEvaluation

!----------------------------------------------------------------------------
!                                                          GetForceEvaluation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetForceEvaluation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetForceEvaluation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%forceEvaluation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetForceEvaluation

!----------------------------------------------------------------------------
!                                                                GetForceTime
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetForceTime
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetForceTime()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInit .AND. (substep .GE. 1) .AND. &
       (substep .LE. obj%totalSubstep)
CALL AssertError1(isok, myName, &
                  "the object is not initiated or substep is out of range")
#endif

ans = t + obj%forceTime(substep) * obj%dt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetForceTime

!----------------------------------------------------------------------------
!                                                              GetSubstepTime
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSubstepTime
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSubstepTime()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInit .AND. (substep .GE. 1) .AND. &
       (substep .LE. obj%totalSubstep)
CALL AssertError1(isok, myName, &
                  "the object is not initiated or substep is out of range")
#endif

ans = t + obj%substepTime(substep) * obj%dt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSubstepTime

!----------------------------------------------------------------------------
!                                                             GetTotalSubstep
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalSubstep
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalSubstep()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%totalSubstep

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalSubstep

!----------------------------------------------------------------------------
!                                                           GetCurrentSubstep
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCurrentSubstep
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCurrentSubstep()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%currentSubstep

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCurrentSubstep

!----------------------------------------------------------------------------
!                                                        UpdateCurrentSubstep
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_UpdateCurrentSubstep
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_UpdateCurrentSubstep()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%currentSubstep .GE. obj%totalSubstep) THEN
  obj%currentSubstep = math%one_i
ELSE
  obj%currentSubstep = obj%currentSubstep + math%one_i
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_UpdateCurrentSubstep

!----------------------------------------------------------------------------
!                                                                   MakeZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MakeZeros
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MakeZeros()"
#endif

! only zero and subnormal values are zero
REAL(DFP), PARAMETER :: tol = TINY(1.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ALLOCATED(obj%tanmat)) THEN
  obj%tanmat_zero = ABS(obj%tanmat) .LT. tol
  obj%rhs_zero = ABS(obj%rhs) .LT. tol
  obj%rhs_f1_zero = ABS(obj%rhs_f1) .LT. tol
  obj%rhs_f2_zero = ABS(obj%rhs_f2) .LT. tol
  obj%dis_zero = ABS(obj%dis) .LT. tol
  obj%vel_zero = ABS(obj%vel) .LT. tol
  obj%acc_zero = ABS(obj%acc) .LT. tol
  obj%initialGuess_zero = ABS(obj%initialGuess) .LT. tol
  obj%stateDis_zero = ABS(obj%stateDis) .LT. tol
  obj%stateVel_zero = ABS(obj%stateVel) .LT. tol
  obj%stateAcc_zero = ABS(obj%stateAcc) .LT. tol
  obj%massWeight_zero = ABS(obj%massWeight) .LT. tol
  obj%dampWeight_zero = ABS(obj%dampWeight) .LT. tol
  obj%fintWeight_zero = ABS(obj%fintWeight) .LT. tol
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_MakeZeros

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%name = ""
obj%FORM = "U"
obj%forceEvaluation = "I"
obj%isInit = math%no
obj%currentSubstep = math%one_i
obj%dt = math%zero

CALL DeallocateCoefficients(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: ii
CHARACTER(:), ALLOCATABLE :: astr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)
CALL Display(TRIM(obj%name), "name: ", unitno=unitno)
CALL Display(obj%FORM, "form: ", unitno=unitno)
CALL Display(obj%forceEvaluation, "forceEvaluation: ", unitno=unitno)
CALL Display(obj%isInit, "isInit: ", unitno=unitno)
CALL Display(obj%nhist, "nhist: ", unitno=unitno)
CALL Display(obj%totalSubstep, "totalSubstep: ", unitno=unitno)
CALL Display(obj%currentSubstep, "currentSubstep: ", unitno=unitno)
CALL Display(obj%dt, "dt: ", unitno=unitno)

IF (ALLOCATED(obj%tanmat)) THEN
  DO ii = 1, obj%totalSubstep
    astr = "substep "//ToString(ii)//" "
    CALL Display(obj%tanmat(:, ii), astr//"tanmat: ", unitno=unitno)
    CALL Display(obj%rhs(1, :, ii), astr//"rhs of M: ", unitno=unitno)
    CALL Display(obj%rhs(2, :, ii), astr//"rhs of C: ", unitno=unitno)
    CALL Display(obj%rhs(3, :, ii), astr//"rhs of K: ", unitno=unitno)
    CALL Display([obj%rhs_f1(ii), obj%rhs_f2(ii)], &
                 astr//"[rhs_f1, rhs_f2]: ", unitno=unitno)
    CALL Display([obj%substepTime(ii), obj%forceTime(ii)], &
                 astr//"[substepTime, forceTime]: ", unitno=unitno)
    CALL Display(obj%initialGuess(:, ii), astr//"initialGuess: ", &
                 unitno=unitno)
    CALL Display(obj%stateDis(:, ii), astr//"stateDis: ", unitno=unitno)
    CALL Display(obj%stateVel(:, ii), astr//"stateVel: ", unitno=unitno)
    CALL Display(obj%stateAcc(:, ii), astr//"stateAcc: ", unitno=unitno)
    CALL Display(obj%massWeight(:, ii), astr//"massWeight: ", &
                 unitno=unitno)
    CALL Display(obj%dampWeight(:, ii), astr//"dampWeight: ", &
                 unitno=unitno)
    CALL Display(obj%fintWeight(:, ii), astr//"fintWeight: ", &
                 unitno=unitno)
  END DO
  CALL Display(obj%dis, "dis: ", unitno=unitno)
  CALL Display(obj%vel, "vel: ", unitno=unitno)
  CALL Display(obj%acc, "acc: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
