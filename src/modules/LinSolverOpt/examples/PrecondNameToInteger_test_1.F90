!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing PrecondNameToInteger method of LinSolverOpt class
!
! PrecondNameToInteger converts a preconditioner name to its integer
! code. An unknown name gives the code of no preconditioner.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: pc => TypePrecondOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: every known name
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("NONE") .EQ. pc%NONE, &
          "NONE")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("JACOBI") .EQ. pc%jacobi, &
          "JACOBI")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILU") .EQ. pc%ilu, "ILU")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("SSOR") .EQ. pc%ssor, &
          "SSOR")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("HYBRID") .EQ. pc%hybrid, &
          "HYBRID")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("IS") .EQ. pc%is, "IS")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("SAINV") .EQ. pc%sainv, &
          "SAINV")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("SAAMG") .EQ. pc%saamg, &
          "SAAMG")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUC") .EQ. pc%iluc, &
          "ILUC")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ADDS") .EQ. pc%adds, &
          "ADDS")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUTP") .EQ. pc%ilutp, &
          "ILUTP")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUD") .EQ. pc%ilud, &
          "ILUD")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUDP") .EQ. pc%iludp, &
          "ILUDP")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILU0") .EQ. pc%ilu0, &
          "ILU0")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUK") .EQ. pc%iluk, &
          "ILUK")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ILUT") .EQ. pc%ilut, &
          "ILUT")
END BLOCK

! Test 2: names are not case sensitive
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("ilu") .EQ. pc%ilu, &
          "ilu lower case")
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("Ssor") .EQ. pc%ssor, &
          "Ssor mixed case")
END BLOCK

! Test 3: unknown name gives no preconditioner
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondNameToInteger("xyz") .EQ. pc%NONE, &
          "unknown name")
END BLOCK

END PROGRAM main
