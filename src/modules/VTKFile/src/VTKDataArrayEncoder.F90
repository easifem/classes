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

MODULE VTKDataArrayEncoder
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64

IMPLICIT NONE
PRIVATE

PUBLIC :: EncodeVTKDataArray

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "VTKDataArrayEncoder"
#endif

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`. A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Real32(x, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`. A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Real64(x, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Int8(x, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 16-bit integers for a VTK DataArray
!
! Converts the 16-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Int16(x, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 32-bit integers for a VTK DataArray
!
! Converts the 32-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Int32(x, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-1 array of 64-bit integers for a VTK DataArray
!
! Converts the 64-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The format `fmt` selects ASCII text or base64 binary code.
!
! - `fmt` equal to `"ASCII"`: the values as text, in the order
!   of `x`, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/EncodeVTKDataArray_test_1.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank1_Int64(x, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:)
    !! values to encode, any size
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank1_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank1_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The code writes the values column by column: `x(1,1)`, `x(2,1)`,
! ..., `x(m,1)`, `x(1,2)`, and so on.
! A column can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Real32(x, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The code writes the values column by column: `x(1,1)`, `x(2,1)`,
! ..., `x(m,1)`, `x(1,2)`, and so on.
! A column can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Real64(x, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The code writes the values column by column: `x(1,1)`, `x(2,1)`,
! ..., `x(m,1)`, `x(1,2)`, and so on.
! A column can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Int8(x, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 16-bit integers for a VTK DataArray
!
! Converts the 16-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The code writes the values column by column: `x(1,1)`, `x(2,1)`,
! ..., `x(m,1)`, `x(1,2)`, and so on.
! A column can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Int16(x, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 32-bit integers for a VTK DataArray
!
! Converts the 32-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1)`, `x(2,1)`, ..., `x(m,1)`, `x(1,2)`, and so on.
! Each column `x(:,j)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Int32(x, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-2 array of 64-bit integers for a VTK DataArray
!
! Converts the 64-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1)`, `x(2,1)`, ..., `x(m,1)`, `x(1,2)`, and so on.
! Each column `x(:,j)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 2](|classes|VTKFile/examples/EncodeVTKDataArray_test_2.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank2_Int64(x, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:)
    !! values to encode, `x(1:m, 1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank2_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank2_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Real32(x, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Real64(x, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Int8(x, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 16-bit integers for a VTK DataArray
!
! Converts the 16-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Int16(x, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 32-bit integers for a VTK DataArray
!
! Converts the 32-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Int32(x, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-3 array of 64-bit integers for a VTK DataArray
!
! Converts the 64-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1)`, `x(2,1,1)`, ..., `x(m,1,1)`, `x(1,2,1)`,
! and so on.
! Each column `x(:,j,k)` can hold the components of one point or one cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank3_Int64(x, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank3_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank3_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Real32(x, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text. A blank follows
!   every value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Real64(x, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer array `x` into the text that goes between the
! DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Int8(x, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 16-bit integers for a VTK DataArray
!
! Converts the 16-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Int16(x, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 32-bit integers for a VTK DataArray
!
! Converts the 32-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Int32(x, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                           EncodeVTKDataArray@Rank4Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes a rank-4 array of 64-bit integers for a VTK DataArray
!
! Converts the 64-bit integer array `x` into the text that goes between
! the DataArray tags of a VTK XML file.
! The first index of `x` runs fastest. The code writes the values in
! this order: `x(1,1,1,1)`, `x(2,1,1,1)`, ..., `x(m,1,1,1)`,
! `x(1,2,1,1)`, and so on.
! Each column `x(:,j,k,l)` can hold the components of one point or one
! cell.
!
! - `fmt` equal to `"ASCII"`: the values as text, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of `x`. The header holds the number of
!   data bytes, which is `SIZE(x)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!   - 2026-12-15: returns an empty ASCII text when `x` has size zero
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/EncodeVTKDataArray_test_3.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 8](|classes|VTKFile/examples/EncodeVTKDataArray_test_8.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_rank4_Int64(x, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! values to encode, `x(1:m, 1:n, 1:p, 1:q)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_rank4_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_rank4_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on. A blank follows every
!   value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Real32(x, y, z, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    REAL(REAL32), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    REAL(REAL32), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on. A blank follows every
!   value.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Real64(x, y, z, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    REAL(REAL64), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    REAL(REAL64), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Int8(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    INTEGER(INT8), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    INTEGER(INT8), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 16-bit integers for a VTK DataArray
!
! Converts the 16-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Int16(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    INTEGER(INT16), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    INTEGER(INT16), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 32-bit integers for a VTK DataArray
!
! Converts the 32-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Int32(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    INTEGER(INT32), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    INTEGER(INT32), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank1Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes x, y, z arrays of 64-bit integers for a VTK DataArray
!
! Converts the 64-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `i` has the coordinates `x(i)`, `y(i)` and `z(i)`.
! The routine interleaves the three arrays point by point.
!
! - `fmt` equal to `"ASCII"`: the values as text, point by point:
!   `x(1)`, `y(1)`, `z(1)`, `x(2)`, and so on, separated by blanks.
! - `fmt` equal to `"BINARY"`: base64 code of a 4-byte header
!   followed by the raw bytes of the interleaved values. The header
!   holds the number of data bytes, which is
!   `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 4](|classes|VTKFile/examples/EncodeVTKDataArray_test_4.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank1_Int64(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:)
    !! first coordinate of each point, `x(1:n)`
    INTEGER(INT64), INTENT(IN) :: y(1:)
    !! second coordinate of each point, `y(1:n)`
    INTEGER(INT64), INTENT(IN) :: z(1:)
    !! third coordinate of each point, `z(1:n)`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank1_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank1_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Real32(x, y, z, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    REAL(REAL32), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Real64(x, y, z, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    REAL(REAL64), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Int8(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 16-bit integers for VTK
!
! Converts the 16-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Int16(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 32-bit integers for VTK
!
! Converts the 32-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Int32(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank2Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-2 x, y, z arrays of 64-bit integers for VTK
!
! Converts the 64-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j)` has the coordinates `x(i, j)`, `y(i, j)` and `z(i, j)`.
! The routine visits the points with `i` running fastest, then `j`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank2_Int64(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj)`
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank2_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank2_Int64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 32-bit reals for a VTK DataArray
!
! Converts the 32-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Real32(x, y, z, fmt) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    REAL(REAL32), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Real32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Real32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 64-bit reals for a VTK DataArray
!
! Converts the 64-bit real arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   A blank follows every value.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: writes a blank after every ASCII value
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Real64(x, y, z, fmt) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    REAL(REAL64), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Real64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Real64
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 8-bit integers for a VTK DataArray
!
! Converts the 8-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 1.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Int8(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Int8
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Int8
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 16-bit integers for VTK
!
! Converts the 16-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 2.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Int16(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Int16
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Int16
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 32-bit integers for VTK
!
! Converts the 32-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 4.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Int32(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Int32
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Int32
END INTERFACE EncodeVTKDataArray

!----------------------------------------------------------------------------
!                                        EncodeVTKDataArray@XYZRank3Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encodes rank-3 x, y, z arrays of 64-bit integers for VTK
!
! Converts the 64-bit integer arrays `x`, `y` and `z` into one text.
! The text goes between the DataArray tags of a VTK XML file.
! Point `(i, j, k)` has the coordinates `x(i, j, k)`, `y(i, j, k)`
! and `z(i, j, k)`.
! The routine visits the points with `i` running fastest, then `j`,
! then `k`.
!
! - `fmt` equal to `"ASCII"`: the values as text.
!   The order is point by point.
!   First come `x`, `y` and `z` of point one, then those of point two.
!   Blanks separate all values.
! - `fmt` equal to `"BINARY"`: base64 code of the bytes.
!   The bytes are a 4-byte header and the raw values in the same order.
!   The header holds the number of data bytes.
!   This number is `SIZE(x) + SIZE(y) + SIZE(z)` times 8.
!
! The case of `fmt` does not matter. For any other value, a debug build
! raises an error. A release build returns an empty string.
!
! @note
! `x`, `y` and `z` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-15: reads `fmt` by the same rule as the other ranks
!   - 2026-12-15: writes ASCII values without padding
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the encoded text
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/EncodeVTKDataArray_test_5.F90)
! - [test 6](|classes|VTKFile/examples/EncodeVTKDataArray_test_6.F90)
! - [test 7](|classes|VTKFile/examples/EncodeVTKDataArray_test_7.F90)
! - [test 9](|classes|VTKFile/examples/EncodeVTKDataArray_test_9.F90)
!
! See also: [[EncodeVTKDataArray]]

INTERFACE
  MODULE FUNCTION encode_xyz_rank3_Int64(x, y, z, fmt) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:)
    !! first coordinate of each point, `x(1:ii, 1:jj, 1:kk)`
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:, 1:)
    !! second coordinate of each point, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:, 1:)
    !! third coordinate of each point, same shape as `x`
    CHARACTER(LEN=*), INTENT(IN) :: fmt
    !! encoding format, `"ASCII"` or `"BINARY"`, in upper or lower case
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! encoded text
  END FUNCTION encode_xyz_rank3_Int64
END INTERFACE

INTERFACE EncodeVTKDataArray
  MODULE PROCEDURE encode_xyz_rank3_Int64
END INTERFACE EncodeVTKDataArray

END MODULE VTKDataArrayEncoder

