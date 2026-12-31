package task1 is

    task type Buffer is
        entry Put (Item : Integer);
        entry Get (Item : Integer);
    end Buffer;

end task1;
