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
USE befor64, ONLY: B64_ENCODE
USE befor64, ONLY: PACK_DATA
USE penf, ONLY: DI1P
USE penf, ONLY: DI2P
USE penf, ONLY: DI4P
USE penf, ONLY: DI8P
USE penf, ONLY: DR4P
USE penf, ONLY: DR8P
USE penf, ONLY: str
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Real32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Real32()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DR4P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Real32

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Real64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Real64()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DR8P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Real64

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Int8()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DI1P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Int8

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Int16()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DI2P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Int16

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Int32()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DI4P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Int32

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_rank1_Int64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_rank1_Int64()"
#endif
INTEGER(I4B) :: ii, nn, n
INTEGER(INT64) :: pos
INTEGER(INT32) :: header(1)
INTEGER(INT8), ALLOCATABLE :: xp(:)
CHARACTER(DI8P) :: aval
CHARACTER(:), ALLOCATABLE :: buffer

#include "./include/ENCODE_RANK1.F90"
END PROCEDURE encode_rank1_Int64

END SUBMODULE Rank1Methods
