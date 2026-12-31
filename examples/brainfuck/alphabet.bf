Shows the alphabet and does useless work before each letter to take time

++++++++[>++++++++<-]>+             cell 1 is the letter and starts from A
>+++++[>+++++<-]>+                  cell 3 is the number of the remaining letters
[
    >++++++++++[                    cell 4 repeats the following 10 times
        >-[                         cell 5 repeats the following 255 times
            >-[->+<]                move 255 from cell 6 to cell 7
            >[-<+>]                 move it back to cell 6
            <[-]                    clear cell 6
        <-]
    <-]
    <<<.+>>                         show the letter and change it to the next one
-]
++++++++++.                         line break
