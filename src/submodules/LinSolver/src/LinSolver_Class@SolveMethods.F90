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

SUBMODULE(LinSolver_Class) SolveMethods
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: LinSolve
USE Display_Method, ONLY: Blanklines
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: EqualLine
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: stdout
USE MatrixField_Class, ONLY: MatrixField_
USE Sparsekit_IterativeSolverMethods, ONLY: BiCG
USE Sparsekit_IterativeSolverMethods, ONLY: BiCGPivot
USE Sparsekit_IterativeSolverMethods, ONLY: BiCGStab
USE Sparsekit_IterativeSolverMethods, ONLY: CG
USE Sparsekit_IterativeSolverMethods, ONLY: CGNR
USE Sparsekit_IterativeSolverMethods, ONLY: DQGMRES
USE Sparsekit_IterativeSolverMethods, ONLY: FGMRES
USE Sparsekit_IterativeSolverMethods, ONLY: FOM
USE Sparsekit_IterativeSolverMethods, ONLY: GMRES
USE Sparsekit_IterativeSolverMethods, ONLY: SolverState_
USE Sparsekit_IterativeSolverMethods, ONLY: TFQMR
USE SuperLU_Types, ONLY: yes_no_t
IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName = "LinSolver_Class@SolveMethods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                           PerformMatVec
!----------------------------------------------------------------------------

SUBROUTINE PERFORM_TASK(amat, y, x, ierr)
  ! intent of dummy variables
  CLASS(AbstractMatrixField_), INTENT(INOUT) :: amat
  REAL(DFP), INTENT(INOUT) :: y(:)
  REAL(DFP), INTENT(IN) :: x(:)
  INTEGER(I4B), INTENT(IN) :: ierr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "PERFORM_TASK()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  SELECT CASE (ierr)

  CASE (1)
    CALL amat%Matvec(y=y, x=x, isTranspose=math%no)

  CASE (2)
    CALL amat%Matvec(y=y, x=x, isTranspose=math%yes)

  CASE (3, 5)
    ! LEFT/RIGHT PRECONDITIONER SOLVER
    ! The preconditioners are inside the Amat
    CALL amat%ILUSOLVE(sol=y, rhs=x, isTranspose=math%no)

  CASE (4, 6)
    ! LEFT/RIGHT PRECONDITIONER SOLVER
    ! The preconditioners are inside the Amat
    CALL amat%ILUSOLVE(sol=y, rhs=x, isTranspose=math%yes)

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL AssertError1(math%no, myName, &
                      "no case found for ierr")
#endif

  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE PERFORM_TASK

!----------------------------------------------------------------------------
!                                                                  CHECKERR
!----------------------------------------------------------------------------

SUBROUTINE CHECKERROR(IPAR, FPAR, myName)
  INTEGER(I4B), INTENT(IN) :: IPAR(:)
  REAL(DFP), INTENT(IN) :: FPAR(:)
  CHARACTER(*), INTENT(IN) :: myName

  ! internal variable
  INTEGER(I4B) :: ierr, unitNo

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ierr = IPAR(1)

  SELECT CASE (ierr)

  CASE (-1)

    IF (e%isLogActive()) THEN
      unitNo = e%getLogFileUnit()
    ELSE
      unitNo = stdout
    END IF

    CALL EqualLine(unitNo=unitNo)
    CALL Display(IPAR(7), "Number of Matrix-Vector Multiplication: ", &
                 unitNo=unitNo)
    CALL Display(FPAR(3), "Initial residual/error norm: ", unitNo=unitNo)
    CALL Display(FPAR(4), "Target residual/error norm: ", unitNo=unitNo)
    CALL Display(FPAR(6), "Current residual/error norm: ", unitNo=unitNo)
    CALL Display(FPAR(5), "Current residual norm: ", unitNo=unitNo)
    CALL Display(FPAR(7), "Convergence rate: ", unitNo=unitNo)
    CALL EqualLine(unitNo=unitNo)

    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "Termination because iteration "// &
                      "number exceeds the limit")

  CASE (-2)
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "Return due to insufficient work space")

  CASE (-3)
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "[INTERNAL ERROR] :: Return due to anticipated &
                      & break-down / divide by zero")

  CASE (-4)
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "The tolerances are not valid. `rtol` must be "// &
                      "in [0, 1), and `atol` must not be negative. "// &
                      "They must not both be zero.")

  CASE (-9)
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "The solver found an abnormal number.")

  CASE (-10)
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "The residual stopped decreasing before it met "// &
                      "the tolerance, or the solver stopped for "// &
                      "another reason. The tolerance may be too small "// &
                      "for the rounding errors.")

  CASE DEFAULT
    CALL e%RaiseError(modName//'::'//myName//" - "// &
                      "Unknown error, ierr = "//ToString(ierr))

  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE CHECKERROR

!----------------------------------------------------------------------------
!                                                        DisplayConvergence
!----------------------------------------------------------------------------

SUBROUTINE DisplayConvergence(iter, FPAR, verbosity)
  INTEGER(I4B), INTENT(IN) :: iter
  REAL(DFP), INTENT(IN) :: FPAR(:)
  INTEGER(I4B), INTENT(IN) :: verbosity

  ! internal variable
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "DisplayConvergence()"
#endif
  INTEGER(I4B) :: unitno

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (e%isLogActive()) THEN
    unitno = e%getLogFileUnit()
  ELSE
    unitno = stdout
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//" - "// &
                    'Convergence is achieved')
#endif

  IF (verbosity .NE. 0) THEN
    CALL Blanklines(nol=2, unitno=unitno)
    CALL EqualLine(unitno=unitno)

    CALL Display(iter, "Number of Matrix-Vector Multiplication: ", &
                 unitno=unitno)
    CALL Display(fpar(3), "Initial residual/error norm: ", &
                 unitno=unitno)
    CALL Display(fpar(4), "Target residual/error norm: ", &
                 unitno=unitno)
    CALL Display(fpar(6), "Current residual/error norm: ", &
                 unitno=unitno)
    CALL Display(fpar(5), "Current residual norm: ", &
                 unitno=unitno)
    CALL Display(fpar(7), "Convergence rate: ", &
                 unitno=unitno)
    CALL EqualLine(unitNo=unitNo)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE DisplayConvergence

!----------------------------------------------------------------------------
!                                                        BuildPreconditioner
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Build the preconditioner of the matrix from the options
!
! It does nothing if the preconditioner is valid, if the options ask for
! no preconditioner, or if their name is not one of `ilut`, `ilutp`,
! `ilud`, `iludp` and `iluk`. In the last case the caller builds it.

SUBROUTINE BuildPreconditioner(obj, amat)
  CLASS(LinSolver_), INTENT(INOUT) :: obj
  !! The linear solver
  CLASS(AbstractMatrixField_), INTENT(INOUT) :: amat
  !! The matrix of the linear solver

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "BuildPreconditioner()"
#endif
  INTEGER(I4B) :: solverName, option, name, lfil, mbloc
  REAL(DFP) :: droptol, permtol, alpha
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL obj%GetParam(solverName=solverName, preconditionOption=option, &
                    p_name=name, p_ilu_lfil=lfil, p_ilu_mbloc=mbloc, &
                    p_ilu_droptol=droptol, p_ilu_permtol=permtol, &
                    p_ilu_alpha=alpha)

  isok = obj%isPrecondOutdated .AND. option .NE. TypePrecondOpt%NONE &
         .AND. solverName .NE. TypeSolverNameOpt%SUPERLU

  IF (isok) THEN
    SELECT CASE (name)
    CASE (TypePrecondOpt%ilut, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
          TypePrecondOpt%iludp, TypePrecondOpt%iluk)

      SELECT TYPE (amat)
      CLASS IS (MatrixField_)
        CALL amat%SetPrecondition(name=name, lfil=lfil, droptol=droptol, &
                                  permtol=permtol, mbloc=mbloc, alpha=alpha)
        obj%isPrecondOutdated = math%no

#ifdef DEBUG_VER
      CLASS DEFAULT
        CALL AssertError1(math%no, myName, &
                          'No case found for the type of amat')
#endif
      END SELECT

    CASE DEFAULT
      ! the caller builds the preconditioner
    END SELECT
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE BuildPreconditioner

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve
CHARACTER(*), PARAMETER :: myName = "obj_Solve()"
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

REAL(DFP), POINTER :: rhsvar(:), solvar(:)
INTEGER(I4B) :: info, printStat
INTEGER(I4B) :: solverName
LOGICAL(LGT) :: isfail
CLASS(AbstractMatrixField_), POINTER :: amat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%GetParam(solverName=solverName, amat=amat)

#ifdef DEBUG_VER
CALL obj%GetParam(isInitiated=isok)
CALL AssertError1(isok, myname, 'Linear solver is not initiated!')
#endif

#ifdef DEBUG_VER
isok = ASSOCIATED(amat)
CALL AssertError1(isok, myname, 'Amat is not associated')
#endif

CALL BuildPreconditioner(obj=obj, amat=amat)

SELECT CASE (solverName)

CASE (TypeSolverNameOpt%GMRES)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_GMRES(obj=obj, sol=solvar, rhs=rhsvar)
  NULLIFY (rhsvar, solvar)

CASE (TypeSolverNameOpt%CG)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_CG(obj=obj, sol=solvar, rhs=rhsvar)
  NULLIFY (rhsvar, solvar)

CASE (TypeSolverNameOpt%CGNR)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_CGNR(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%BCG)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_BCG(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%DBCG)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_DBCG(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%BCGSTAB)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_BCGSTAB(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%TFQMR)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_TFQMR(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%FOM)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_FOM(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%FGMRES)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_FGMRES(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%DQGMRES)

  rhsvar => rhs%GetPointer()
  solvar => sol%GetPointer()
  CALL LS_SOLVE_DQGMRES(obj=obj, sol=solvar, rhs=rhsvar)
  rhsvar => NULL()
  solvar => NULL()

CASE (TypeSolverNameOpt%SUPERLU)

  SELECT TYPE (amat)

  CLASS IS (MatrixField_)

    rhsvar => rhs%GetPointer()
    solvar => sol%GetPointer()

    printStat = yes_no_t%no
    IF (obj%verbosity .GT. 0) printStat = yes_no_t%yes

    ! the factors are kept in amat%mat (easifem/base#358)
    CALL LinSolve(A=amat%mat, B=rhsvar, X=solvar, isTranspose=math%no, &
                  isFactored=obj%isFact, PrintStat=printStat, info=info)

    NULLIFY (rhsvar, solvar)

    obj%isFact = info .EQ. 0
    CALL obj%SetParam(ierr=info, iter=math%one_i)

#ifdef DEBUG_VER
  CLASS DEFAULT
    CALL AssertError1(math%no, myName, 'No case found for obj%Amat type')
#endif

  END SELECT

CASE DEFAULT

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, 'No case found for linear solver')
#endif

END SELECT

! a failure is an error, unless the caller asks for ierr
CALL obj%GetParam(ierr=info)
isfail = info .NE. 0

IF (PRESENT(ierr)) THEN
  ierr = info

#ifdef DEBUG_VER
  IF (isfail) THEN
    CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                        'the solver failed, ierr = '//ToString(info))
  END IF
#endif

ELSE IF (isfail .AND. solverName .EQ. TypeSolverNameOpt%SUPERLU) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    'SuperLU failed, info = '//ToString(info))

ELSE IF (isfail) THEN
  CALL CHECKERROR(IPAR=obj%IPAR, FPAR=obj%FPAR, myName=myName)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Solve

!----------------------------------------------------------------------------
!                                                               LS_SOLVE_CG
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_CG
#define _LIS_NAME_ CG
#define _MY_NAME_ "LS_SOLVE_CG"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                               LS_SOLVE_CGNR
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_CGNR
#define _LIS_NAME_ CGNR
#define _MY_NAME_ "LS_SOLVE_CGNR"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                               LS_SOLVE_BCG
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_BCG
#define _LIS_NAME_ BiCG
#define _MY_NAME_ "LS_SOLVE_BCG"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                               LS_SOLVE_DBCG
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_DBCG
#define _LIS_NAME_ BiCGPivot
#define _MY_NAME_ "LS_SOLVE_DBCG"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                          LS_SOLVE_BCGSTAB
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_BCGSTAB
#define _LIS_NAME_ BiCGStab
#define _MY_NAME_ "LS_SOLVE_BCGSTAB"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                          LS_SOLVE_TFQMR
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_TFQMR
#define _LIS_NAME_ TFQMR
#define _MY_NAME_ "LS_SOLVE_TFQMR"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                              LS_SOLVE_FOM
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_FOM
#define _LIS_NAME_ FOM
#define _MY_NAME_ "LS_SOLVE_FOM"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                              LS_SOLVE_GMRES
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_GMRES
#define _LIS_NAME_ GMRES
#define _MY_NAME_ "LS_SOLVE_GMRES"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                           LS_SOLVE_FGMRES
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_FGMRES
#define _LIS_NAME_ FGMRES
#define _MY_NAME_ "LS_SOLVE_FGMRES"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!                                                           LS_SOLVE_DQGMRES
!----------------------------------------------------------------------------

#define _SUBROUTINE_NAME_ LS_SOLVE_DQGMRES
#define _LIS_NAME_ DQGMRES
#define _MY_NAME_ "LS_SOLVE_DQGMRES"
#include "./include/LIS_SOLVE.F90"
#undef _SUBROUTINE_NAME_
#undef _LIS_NAME_
#undef _MY_NAME_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SolveMethods
