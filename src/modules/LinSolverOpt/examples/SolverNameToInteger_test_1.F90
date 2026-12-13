!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SolverNameToInteger method of LinSolverOpt class
!
! SolverNameToInteger converts a solver name to its integer code.
! The name is not case sensitive, and some solvers have two names.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: sn => TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: upper case names
BLOCK
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("CG") .EQ. sn%cg, "CG")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BICG") .EQ. sn%bicg, &
          "BICG")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("CGS") .EQ. sn%cgs, "CGS")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BICGSTAB") .EQ. &
          sn%bicgstab, "BICGSTAB")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BICGSTABL") .EQ. &
          sn%bicgstabl, "BICGSTABL")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("GMRES") .EQ. sn%gmres, &
          "GMRES")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("SOR") .EQ. sn%sor, "SOR")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("FGMRES") .EQ. sn%fgmres, &
          "FGMRES")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("MINRES") .EQ. sn%minres, &
          "MINRES")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("DQGMRES") .EQ. &
          sn%dqgmres, "DQGMRES")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("SUPERLU") .EQ. &
          sn%superlu, "SUPERLU")
END BLOCK

! Test 2: names are not case sensitive
BLOCK
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("gmres") .EQ. sn%gmres, &
          "gmres lower case")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BiCgStab") .EQ. &
          sn%bicgstab, "BiCgStab mixed case")
END BLOCK

! Test 3: alternative names give the same code
BLOCK
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BCG") .EQ. sn%bicg, "BCG")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("BCGSTAB") .EQ. &
          sn%bicgstab, "BCGSTAB")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("FOM") .EQ. sn%omn, "FOM")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("ORTHOMIN") .EQ. sn%omn, &
          "ORTHOMIN")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("GMR") .EQ. sn%gmres, "GMR")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("CGN") .EQ. sn%cgnr, "CGN")
  CALL OK(TypeLinSolverOpt%SolverNameToInteger("DBCG") .EQ. sn%dbicg, &
          "DBCG")
END BLOCK

END PROGRAM main
