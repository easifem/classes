!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SolverIntegerToName method of LinSolverOpt class
!
! SolverIntegerToName converts a solver code to its name in upper case.
! Converting the name back with SolverNameToInteger gives the code.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: sn => TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names of some codes
BLOCK
  CALL OK(TypeLinSolverOpt%SolverIntegerToName(sn%cg) .EQ. "CG", "cg")
  CALL OK(TypeLinSolverOpt%SolverIntegerToName(sn%gmres) .EQ. "GMRES", &
          "gmres")
  CALL OK(TypeLinSolverOpt%SolverIntegerToName(sn%omn) .EQ. "ORTHOMIN", &
          "omn")
  CALL OK(TypeLinSolverOpt%SolverIntegerToName(sn%superlu) .EQ. &
          "SUPERLU", "superlu")
END BLOCK

! Test 2: name to code and back gives the same code
BLOCK
  INTEGER(I4B) :: codes(29), ii
  LOGICAL(LGT) :: isok

  codes = [sn%cg, sn%bicg, sn%cgs, sn%bicgstab, sn%bicgstabl, sn%gpbicg, &
           sn%tfqmr, sn%omn, sn%gmres, sn%jacobi, sn%gs, sn%sor, &
           sn%bicgsafe, sn%cr, sn%bicr, sn%crs, sn%bicrstab, sn%gpbicr, &
           sn%bicrsafe, sn%fgmres, sn%idrs, sn%idr1, sn%minres, sn%cocg, &
           sn%cocr, sn%cgnr, sn%dbicg, sn%dqgmres, sn%superlu]

  isok = .TRUE.
  DO ii = 1, SIZE(codes)
    isok = isok .AND. (TypeLinSolverOpt%SolverNameToInteger( &
                       TypeLinSolverOpt%SolverIntegerToName(codes(ii))) &
                       .EQ. codes(ii))
  END DO
  CALL OK(isok, "SolverIntegerToName round trip for all solvers")
END BLOCK

END PROGRAM main
