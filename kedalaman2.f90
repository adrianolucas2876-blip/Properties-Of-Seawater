program Kedalaman
implicit none

! Deklarasi Variabel
integer :: i, m
real :: P(100), L(100), D(100)
real :: x, g

! Input Jumlah Data
print*, 'Masukkan jumlah data (maks 100):'
read*, m

! Input Variabel Secara Manual
do i=1, m
    print*, 'Data ke-', i
    print*, ' Masukkan Preassure(decibar): '
    read*, P(i)
    print*, ' Masukkan Latitude: '
    read*, L(i)
enddo

! Perhitungan untuk mencari Kedalaman
do i = 1, m
    x = sin(L(i) / 57.29578)
    x = x * x

    g = 9.780318 * (1.0 + (5.2788E-3 + 2.36E-5 * X) * X) + 1.092E-6 * P(i)

    D(i) = (((-1.82E-15 * P(i) + 2.279E-10) * P(i) - 2.2512E-5) * P(i) + 9.72659) * P(i)
    D(i) = D(i) / g
enddo

! Output Matriks dan cetak hasil
print*, '=========================================='
print*, ' Pressure      Latitude        kedalaman '
print*, '------------------------------------------'

do i = 1, m
    write(*,'(F12.3,5X,F12.3,5X,F12.3)') P(i), L(i), D(i)
enddo

print*, '=========================================='

end program kedalaman