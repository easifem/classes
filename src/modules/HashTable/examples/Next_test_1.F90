!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: HashTableIter_ next on empty, filled and deallocated tables
!
! The tests check that next:
!
! - returns false on a table that never had an item (no buckets),
! - returns each item once on a table with two items,
! - returns false after the table is deallocated.

PROGRAM main
USE Hashkey_Class, ONLY: Hashkey_
USE HashkeyChar_Class, ONLY: Hashkey
USE HashTable_Class, ONLY: HashTable_
USE HashTableIter_Class, ONLY: HashTableIter
USE HashTableIter_Class, ONLY: HashTableIter_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(HashTable_), TARGET :: tbl

! Test 1: table with no buckets
BLOCK
  TYPE(HashTableIter_) :: iter
  CLASS(Hashkey_), ALLOCATABLE :: key
  CLASS(*), ALLOCATABLE :: val
  iter = HashTableIter(tbl)
  CALL OK(.NOT. iter%next(key, val), "next: empty table")
END BLOCK

! Test 2: table with two items
BLOCK
  TYPE(HashTableIter_) :: iter
  CLASS(Hashkey_), ALLOCATABLE :: key
  CLASS(*), ALLOCATABLE :: val
  INTEGER :: nitem
  CALL tbl%set(Hashkey("a"), 1)
  CALL tbl%set(Hashkey("b"), 2)
  iter = HashTableIter(tbl)
  nitem = 0
  DO WHILE (iter%next(key, val))
    nitem = nitem + 1
  END DO
  CALL OK(nitem .EQ. 2, "next: two items")
END BLOCK

! Test 3: table after Deallocate
BLOCK
  TYPE(HashTableIter_) :: iter
  CLASS(Hashkey_), ALLOCATABLE :: key
  CLASS(*), ALLOCATABLE :: val
  CALL tbl%DEALLOCATE()
  iter = HashTableIter(tbl)
  CALL OK(.NOT. iter%next(key, val), "next: after Deallocate")
END BLOCK

END PROGRAM main
