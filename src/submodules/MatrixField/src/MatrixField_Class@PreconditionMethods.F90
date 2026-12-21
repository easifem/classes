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
! summary: Preconditioner methods of MatrixField_

SUBMODULE(MatrixField_Class) PreconditionMethods
USE BaseType, ONLY: TypePrecondOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_Deallocate => DEALLOCATE
USE CSRMatrix_Method, ONLY: CSRMatrix_Initiate => Initiate
USE CSRMatrix_Method, ONLY: getILUD
USE CSRMatrix_Method, ONLY: getILUDP
USE CSRMatrix_Method, ONLY: getILUK
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: getILUTP
USE InputUtility, ONLY: Input
USE SafeSizeUtility, ONLY: SafeSize
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixField_Class@PreconditionMethods.F90"
#endif

! The default options are those of LinSolverOpt_
INTEGER(I4B), PARAMETER :: default_lfil = 5
INTEGER(I4B), PARAMETER :: default_mbloc = 10
REAL(DFP), PARAMETER :: default_droptol = 0.005_DFP
REAL(DFP), PARAMETER :: default_permtol = 0.1_DFP
REAL(DFP), PARAMETER :: default_alpha = 1.0_DFP

CONTAINS

!----------------------------------------------------------------------------
!                                                           SetPrecondition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPrecondition
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPrecondition()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: s(2), nnz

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

s = obj%SHAPE()

#ifdef DEBUG_VER
CALL AssertError2(s(1), s(2), myName, "a=total rows, b=total columns,")
#endif

CALL Pmat_Deallocate(obj%pmat)
obj%isPmatInitiated = math%no

obj%pmat%pmatName = name
obj%pmat%nrow = s(1)
obj%pmat%ncol = s(2)
obj%pmat%lfil = Input(default=default_lfil, option=lfil)
obj%pmat%mbloc = Input(default=default_mbloc, option=mbloc)
obj%pmat%droptol = Input(default=default_droptol, option=droptol)
obj%pmat%permtol = Input(default=default_permtol, option=permtol)
obj%pmat%alpha = Input(default=default_alpha, option=alpha)

SELECT CASE (name)
CASE (TypePrecondOpt%ilut)
  CALL getILUT(obj=obj%mat, ALU=obj%pmat%A, JLU=obj%pmat%JA, &
               JU=obj%pmat%JU, lfil=obj%pmat%lfil, &
               droptol=obj%pmat%droptol)

CASE (TypePrecondOpt%ilutp)
  CALL getILUTP(obj=obj%mat, ALU=obj%pmat%A, JLU=obj%pmat%JA, &
                JU=obj%pmat%JU, lfil=obj%pmat%lfil, &
                droptol=obj%pmat%droptol, permtol=obj%pmat%permtol, &
                mbloc=obj%pmat%mbloc, IPERM=obj%pmat%IPERM)

CASE (TypePrecondOpt%ilud)
  CALL getILUD(obj=obj%mat, ALU=obj%pmat%A, JLU=obj%pmat%JA, &
               JU=obj%pmat%JU, alpha=obj%pmat%alpha, &
               droptol=obj%pmat%droptol)

CASE (TypePrecondOpt%iludp)
  CALL getILUDP(obj=obj%mat, ALU=obj%pmat%A, JLU=obj%pmat%JA, &
                JU=obj%pmat%JU, alpha=obj%pmat%alpha, &
                droptol=obj%pmat%droptol, permtol=obj%pmat%permtol, &
                mbloc=obj%pmat%mbloc, IPERM=obj%pmat%IPERM)

CASE (TypePrecondOpt%iluk)
  CALL getILUK(obj=obj%mat, ALU=obj%pmat%A, JLU=obj%pmat%JA, &
               JU=obj%pmat%JU, lfil=obj%pmat%lfil, LEVS=obj%pmat%LEVS)

CASE DEFAULT

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "name should be ilut, ilutp, ilud, iludp or iluk")
  RETURN
#endif
END SELECT

! the base routines allocate more than the factors need
nnz = obj%pmat%JA(s(1) + 1) - 1
obj%pmat%nnz = nnz
obj%pmat%A = obj%pmat%A(1:nnz)
obj%pmat%JA = obj%pmat%JA(1:nnz)
IF (ALLOCATED(obj%pmat%LEVS)) obj%pmat%LEVS = obj%pmat%LEVS(1:nnz)

obj%pmat%isInitiated = math%yes
obj%isPmatInitiated = math%yes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetPrecondition

!----------------------------------------------------------------------------
!                                                           GetPrecondition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPrecondition
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPrecondition()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nrow, nnz, irow, ii, kk
INTEGER(I4B), ALLOCATABLE :: IA(:), JA(:)
REAL(DFP), ALLOCATABLE :: A(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsPreconditionSet()
CALL AssertError1(isok, myName, "The preconditioner pmat is not set")
#endif

SELECT TYPE (pmat)
TYPE IS (MatrixField_)
  nrow = obj%pmat%nrow

  ! The MSR arrays have one unused entry, at nrow + 1
  nnz = obj%pmat%nnz - 1
  ALLOCATE (A(nnz), JA(nnz), IA(nrow + 1))

  kk = 0
  DO irow = 1, nrow
    IA(irow) = kk + 1

    ! entries of L
    DO ii = obj%pmat%JA(irow), obj%pmat%JU(irow) - 1
      kk = kk + 1
      A(kk) = obj%pmat%A(ii)
      JA(kk) = obj%pmat%JA(ii)
    END DO

    ! the MSR format stores the inverse of the diagonal of U
    kk = kk + 1
    A(kk) = math%one / obj%pmat%A(irow)
    JA(kk) = irow

    ! entries of U above the diagonal
    DO ii = obj%pmat%JU(irow), obj%pmat%JA(irow + 1) - 1
      kk = kk + 1
      A(kk) = obj%pmat%A(ii)
      JA(kk) = obj%pmat%JA(ii)
    END DO
  END DO
  IA(nrow + 1) = kk + 1

  ! pmat gets the FEDOF of obj, then its own matrix
  CALL pmat%Initiate(obj2=obj)
  CALL Pmat_Deallocate(pmat%pmat)
  pmat%isPmatInitiated = math%no
  CALL CSRMatrix_Deallocate(pmat%submat)
  pmat%isSubmatInit = math%no
  pmat%tdbcPtrs = 0
  pmat%tsubIndices = 0

  CALL CSRMatrix_Initiate(obj=pmat%mat, A=A, IA=IA, JA=JA, &
                          matrixProp="UNSYM")
  pmat%mat%csr%idof = obj%mat%csr%idof
  pmat%mat%csr%jdof = obj%mat%csr%jdof

  DEALLOCATE (A, IA, JA)

CLASS DEFAULT

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, "pmat should be of type MatrixField_")
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPrecondition

!----------------------------------------------------------------------------
!                                                        ReversePermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReversePermutation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReversePermutation()"
LOGICAL(LGT) :: isok
#endif
REAL(DFP), POINTER :: solval(:), rhsval(:)
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isPermuted

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsPreconditionSet()
CALL AssertError1(isok, myName, "The preconditioner pmat is not set")
#endif

solval => sol%GetPointer()
rhsval => rhs%GetPointer()
tsize = obj%pmat%nrow

#ifdef DEBUG_VER
CALL AssertError2(SIZE(solval), tsize, myName, &
                  "a=size of sol, b=total rows of the matrix,")
CALL AssertError2(SIZE(rhsval), tsize, myName, &
                  "a=size of rhs, b=total rows of the matrix,")
#endif

isPermuted = SafeSize(obj%pmat%IPERM) .GT. 0

IF (isPermuted) THEN
  DO ii = 1, tsize
    solval(obj%pmat%IPERM(ii)) = rhsval(ii)
  END DO
ELSE
  DO ii = 1, tsize
    solval(ii) = rhsval(ii)
  END DO
END IF

NULLIFY (solval, rhsval)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReversePermutation

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE PreconditionMethods
