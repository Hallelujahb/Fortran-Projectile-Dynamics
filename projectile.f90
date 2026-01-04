
integer :: i, j, n

real:: theta, pi, t, dt, x, y, v0, g

dt = 0.1
pi = acos(-1.0)

theta = pi/3
v0 = 20.0
t = 0.0
g = 9.8


open(12,file='proj_trj.xyz',status ='unknown')

do i =1, 500
	
	
	t = t + dt
	y = v0*sin(theta)*t - 0.5*(g*t**2)
	x = 5 + v0*cos(theta)*t
	print*, x, 'as 1', i
	
	
	if(y.gt.0)then	
	write(12,*) 1
	write(12,*) 'trajectory'
	write(12,*) 'B',x, y, 0.0
	print*, x, 'as 2'
	

	endif

	if (y < 0) exit 

enddo



open(13,file='proj_grd.xyz',status ='unknown')

n = int(x) + 10

write(13,*) n*41
write(13,*) 'points'

do i = -20, 20

	do j = 1,n 

	
	write(13,*) 'A', j, 0, i
	
	
	enddo

enddo






end

