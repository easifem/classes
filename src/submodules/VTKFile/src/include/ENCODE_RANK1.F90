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

! The body of the rank-1 EncodeVTKDataArray routines. All other ranks
! call these routines.
!
! aval holds the text of one value. Its length is the width of penf str
! for the kind of x, so the buffer is always long enough.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = ''
nn = SIZE(x)

SELECT CASE (TRIM(UpperCase(fmt)))
CASE ("ASCII")
  ALLOCATE (CHARACTER(INT(nn, INT64) * (LEN(aval) + 1)) :: buffer)
  pos = 0
  DO ii = 1, nn
    aval = ADJUSTL(str(n=x(ii)))
    n = LEN_TRIM(aval)
    buffer(pos + 1:pos + n + 1) = aval(1:n)//' '
    pos = pos + n + 1
  END DO
  ans = buffer(1:pos)

CASE ("BINARY")
  header(1) = INT(nn * (STORAGE_SIZE(x) / 8), INT32)
  CALL PACK_DATA(a1=header, a2=x, packed=xp)
  CALL B64_ENCODE(n=xp, code=ans)

#include "./ENCODE_CASE_DEFAULT.F90"
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
