# fp-2024

For <b>Task 2</b> I changed my BNF: 
- added more functionality (for example added help function), 
- removed create-my-album as it has the same functionality as create-album, 
- and fixed the format of functions.
 
</br>
</br>

For <b>Task 3</b> the only change in Lib2.h2 was making some functions visible to Lib3.hs (exporting).

Now program implements save and load functions. In file state.txt program saves state in this format:
```
BEGIN
create-album antras kazkas 2023;
add-song antras 34 dainaa 1:1;
create-album pirmas dainininkas 2024;
add-song pirmas 2 dainele 3:3;
add-song pirmas 1 daina 2:2;
add-sub-album pirmas mazesnis kazkieno 2012;
add-song mazesnis 22 daina 2:2;
END
```
- to use save type `save`
```
>>> save
State saved.
>>> 
```

- to use load type `load`
```
>>> load
State loaded.
>>> 
```

</br>
Now program implements batch commands:

Enter `:paste` and then type your commands between `BEGIN` and `END` separating with semicolons and every command in new line. After writing `END` press enter once more and then `<Ctrl-D>`.

```
>>> :paste
-- Entering multi-line mode. Press <Ctrl-D> to finish.
| BEGIN
| create-album pirmas dainininkas 2024;
| create-album antras kazkas 2023;
| add-song pirmas 1 daina 2:2;
| add-song pirmas 2 dainele 3:3;
| add-sub-album pirmas mazesnis kazkieno 2012;
| add-song antras 34 dainaa 1:1;
| list-albums;
| END
| 
Album created.
Album created.
Song added.
Song added.
Sub-album added.
Song added.
antras by kazkas (2023)
pirmas by dainininkas (2024)


>>>
```

```
>>> list-albums
No albums found.

>>> :paste 
-- Entering multi-line mode. Press <Ctrl-D> to finish.
| BEGIN
| create-album a a 1;
| create-album b b 2;
| add-song a 1 dain 3:3;
| END
| 
Album created.
Album created.
Song added.

>>> list-albums
b by b (2)
a by a (1)
```