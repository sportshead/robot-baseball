set terminal svg size 1920,1080 fname "Verdana"
set output 'out.svg'

set datafile separator ","
set title "baseball"
set xlabel "p"
set ylabel "q"

plot 'out.csv' using 1:2 with linespoints title "simulation", \
     'out.csv' using 1:3 with linespoints title "calc"
