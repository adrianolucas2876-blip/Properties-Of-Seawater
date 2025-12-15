program freezing_point
implicit none

! Deklarasi Variabel
integer :: i, m
real :: P(100), S(100), FP(100)

! Input Jumlah Data
print*, 'Masukkan jumlah data (maks 100):'
read*, m

! Input Variabel secara manual
do i=1, m
    print*, 'Data ke-', i
    print*, ' Masukkan Preassure(decibar): '
    read*, P(i)
    print*, ' Masukkan Salinity: '
    read*, S(i)
enddo

! Perhitungan untuk mencari Freezing Point
do i=1, m
    FP(i) = (-0.0575 + 1.710523E-3 * SQRT(ABS(S(i))) - 2.154996E-4 * S(i)) * S(i) - 7.53E-4 * P(i)
enddo

! Output Matriks dan cetak hasil
print*, '=============================================='
print*, ' Pressure      Salinity        Freezing Point '
print*, '----------------------------------------------'

do i = 1, m
    write(*,'(F12.3,5X,F12.3,5X,F12.3)') P(i), S(i), FP(i)
enddo

print*, '=============================================='

end program freezing_point 