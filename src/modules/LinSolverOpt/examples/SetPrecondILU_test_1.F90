!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondILU method of LinSolverOpt class
!
! SetPrecondILU sets the ILU options that are given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set all ILU options
BLOCK
  INTEGER(I4B) :: lfil, mbloc
  REAL(DFP) :: droptol, permtol, alpha

  CALL obj%SetPrecondILU(p_ilu_lfil=8, p_ilu_mbloc=12, &
                         p_ilu_droptol=0.001_DFP, p_ilu_permtol=0.2_DFP, &
                         p_ilu_alpha=0.9_DFP, p_ilu_fill=3)
  CALL obj%GetParam(p_ilu_lfil=lfil, p_ilu_mbloc=mbloc, &
                    p_ilu_droptol=droptol, p_ilu_permtol=permtol, &
                    p_ilu_alpha=alpha)

  CALL OK(lfil .EQ. 8, "SetPrecondILU lfil")
  CALL OK(mbloc .EQ. 12, "SetPrecondILU mbloc")
  CALL OK(ABS(droptol - 0.001_DFP) .LT. tol, "SetPrecondILU droptol")
  CALL OK(ABS(permtol - 0.2_DFP) .LT. tol, "SetPrecondILU permtol")
  CALL OK(ABS(alpha - 0.9_DFP) .LT. tol, "SetPrecondILU alpha")
  CALL OK(obj%GetIluFill() .EQ. 3, "SetPrecondILU fill")
END BLOCK

! Test 2: absent options are unchanged
BLOCK
  INTEGER(I4B) :: lfil

  CALL obj%SetPrecondILU(p_ilu_fill=6)
  CALL obj%GetParam(p_ilu_lfil=lfil)
  CALL OK(obj%GetIluFill() .EQ. 6, "SetPrecondILU fill only")
  CALL OK(lfil .EQ. 8, "SetPrecondILU keeps lfil")
END BLOCK

! Test 3: other options are not touched
BLOCK
  CALL OK(obj%GetSsorOmega() .EQ. TypeLinSolverOpt%ssor_omega, &
          "SetPrecondILU keeps ssor_omega")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
