package com.example.aspects;

import java.util.List;
import java.util.ArrayList;

public aspect CollectionAspect {
    private List<String> CollectionAspect.log = new ArrayList<String>();

    pointcut collectionMutation(): call(* java.util.List.add(..)) || call(* java.util.List.remove(..));

    after() returning: collectionMutation() {
        this.log.add("mutation occurred");
    }

    public List<String> getLog() {
        return this.log;
    }
}
