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

SUBMODULE(VTKDataArrayEncoder) XYZRank3Methods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Real32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Real32()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Real32

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Real64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Real64()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Real64

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Int64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Int64()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Int64

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Int32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Int32()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Int32

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Int16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Int16()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Int16

!----------------------------------------------------------------------------
!                                                        EncodeVTKDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE encode_xyz_rank3_Int8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "encode_xyz_rank3_Int8()"
#endif
INTEGER(I4B) :: ii, jj, kk

#include "./include/ENCODE_XYZ_RANK3.F90"
END PROCEDURE encode_xyz_rank3_Int8

END SUBMODULE XYZRank3Methods
