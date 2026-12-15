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

SUBMODULE(VTKDataArrayEncoder) Rank1Methods
USE befor64, ONLY: B64_ENCODE, PACK_DATA
USE penf, ONLY: str
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!---------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Real32
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYReal32, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Real32

!----------------------------------------------------------------------------
!
!---------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Real64
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYReal64, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Real64

!----------------------------------------------------------------------------
!
!---------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int8
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYInt8, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Int8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int16
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYInt16, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Int16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int32
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYInt32, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Int32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int64
INTEGER(I4B) :: ii, nn
INTEGER(INT32) :: a1(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  DO ii = 1, nn
    ans = ans//str(n=x(ii))//' '
  END DO

CASE ("BINARY")
  a1(1) = INT(nn * BYInt64, INT32)
  CALL PACK_DATA(a1=a1, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)
#include "./include/ENCODE_CASE_DEFAULT.F90"
END SELECT
END PROCEDURE encode_rank1_Int64

END SUBMODULE Rank1Methods

