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

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: LU solve methods of MatrixField_

SUBMODULE(MatrixField_Class) LUSolveMethods
USE CSRMatrix_Method, ONLY: LUSOLVE
USE CSRMatrix_Method, ONLY: LUTSOLVE
USE InputUtility, ONLY: Input
USE SafeSizeUtility, ONLY: SafeSize
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixField_Class@LUSolveMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    LUSOLVE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ILUSOLVE1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ILUSOLVE1()"
INTEGER(I4B) :: s(2)
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: isTranspose0, isPermuted
INTEGER(I4B) :: ii, tsize
REAL(DFP), ALLOCATABLE :: work(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, "MatrixField_ object is not initiated")
#endif

#ifdef DEBUG_VER
isok = obj%engine%chars() .EQ. "NATIVE_SERIAL"
CALL AssertError1(isok, myName, &
                  "This routine is only available for NATIVE_SERIAL")
#endif

#ifdef DEBUG_VER
isok = obj%IsPreconditionSet()
CALL AssertError1(isok, myName, "The preconditioner pmat is not set")
#endif

#ifdef DEBUG_VER
s = obj%SHAPE()
CALL AssertError2(SIZE(sol), SIZE(rhs), myName, "a=SIZE(sol), b=SIZE(rhs),")
CALL AssertError2(SIZE(sol), s(1), myName, &
                  "a=SIZE(sol), b=total rows of the matrix,")
#endif

isTranspose0 = Input(default=math%no, option=isTranspose)

! ILUTP and ILUDP factor A P, where column j of A P is column IPERM(j)
! of A. The other methods do not allocate IPERM.
isPermuted = SafeSize(obj%pmat%IPERM) .GT. 0

IF (.NOT. isPermuted) THEN
  IF (isTranspose0) THEN
    CALL LUTSOLVE(sol=sol, rhs=rhs, alu=obj%pmat%A, jlu=obj%pmat%JA, &
                  ju=obj%pmat%JU)
  ELSE
    CALL LUSOLVE(sol=sol, rhs=rhs, alu=obj%pmat%A, jlu=obj%pmat%JA, &
                 ju=obj%pmat%JU)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

tsize = SIZE(rhs)
ALLOCATE (work(tsize))

IF (isTranspose0) THEN
  ! (L U P^T)^T sol = rhs, so (L U)^T sol = P^T rhs
  DO ii = 1, tsize
    work(ii) = rhs(obj%pmat%IPERM(ii))
  END DO

  CALL LUTSOLVE(sol=sol, rhs=work, alu=obj%pmat%A, jlu=obj%pmat%JA, &
                ju=obj%pmat%JU)
ELSE
  ! (L U P^T) sol = rhs, so sol = P work with (L U) work = rhs
  CALL LUSOLVE(sol=work, rhs=rhs, alu=obj%pmat%A, jlu=obj%pmat%JA, &
               ju=obj%pmat%JU)

  DO ii = 1, tsize
    sol(obj%pmat%IPERM(ii)) = work(ii)
  END DO
END IF

DEALLOCATE (work)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ILUSOLVE1

!----------------------------------------------------------------------------
!                                                                   LUSOLVE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ILUSOLVE2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ILUSOLVE2()"
#endif

REAL(DFP), POINTER :: solval(:), rhsval(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

solval => sol%GetPointer()
rhsval => rhs%GetPointer()
CALL obj%ILUSOLVE(sol=solval, rhs=rhsval, isTranspose=isTranspose)
NULLIFY (solval, rhsval)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ILUSOLVE2

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE LUSolveMethods
