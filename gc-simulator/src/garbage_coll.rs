use std::collections::HashMap;
use std::fs::File;
use std::io::{self, BufRead};
use std::path::Path;
use regex::Regex;

use crate::types::{Memory, RefCountMem};
use crate::utils::*;

pub fn reference_counting(string_vec: Vec<String>) ->  RefCountMem {
    let mut stack: Vec<Vec<u32>>=Vec::new();
    let mut heap: Vec<(Option<Vec<u32>>,u32)>=vec![(None,0); 10];
    let reg_h=Regex::new(r"^Ref Heap (\d+)\s*(.*)$").unwrap();
    let reg_s=Regex::new(r"^Ref Stack\s*(.*)$").unwrap();

    fn free(index: usize,heap: &mut Vec<(Option<Vec<u32>>,u32)>){
        if let (Some(val),_)=std::mem::replace(&mut heap[index],(None,0)){
            for v in val{
                if let Some(cur)=heap.get_mut(v as usize){
                    if cur.1>0{
                        cur.1-=1;
                        if cur.1==0{
                            free(v as usize,heap);
                        }
                    }
                }
            }
        }
    }

    for line in string_vec{
        if let Some(cap)=reg_s.captures(&line){
            let refs: Vec<u32> = cap[1]
                .split_whitespace().map(|s| int_of_string(s.to_string())).collect();
            for &count in &refs{
                let cur=&mut heap[count as usize];
                if cur.1==0{
                    cur.0.get_or_insert_with(Vec::new);
                }
                cur.1+=1;
            }
            stack.push(refs);
        } else if let Some(cap)=reg_h.captures(&line){
            let tar: usize = int_of_string(cap[1].to_string()) as usize;
            if heap[tar].1 != 0{
                if let Some(old_all)=heap[tar].0.take(){
                    for c in old_all{
                        if let Some(cur)=heap.get_mut(c as usize){
                            if cur.1 > 0{
                                cur.1-=1;
                                if cur.1==0{
                                    free(c as usize,&mut heap);
                                }
                            }
                        }
                    }
                }
                let all: Vec<u32>=if cap[2].trim().is_empty(){
                    Vec::new()
                } else{
                    cap[2].split_whitespace().map(|s| int_of_string(s.to_string())).collect()
                };
                heap[tar].0=Some(all.clone());
                for &c in &all{
                    let cur=&mut heap[c as usize];
                    if cur.1==0{
                        cur.0.get_or_insert_with(Vec::new);
                    }
                    cur.1+=1;
                }
            }
        } else if line.trim()=="Pop"{
            if let Some(popped)=stack.pop(){
                for count in popped{
                    if let Some(cur)=heap.get_mut(count as usize){
                        if cur.1 > 0{
                            cur.1-=1;
                            if cur.1==0{
                                free(count as usize,&mut heap);
                            }
                        }
                    }
                }
            }
        }
    }
    RefCountMem{stack,heap}
}

pub fn reachable(stack: &Vec<Vec<u32>>, heap: &Vec<Option<(String, Vec<u32>)>>) -> Vec<u32> {
    let mut seen=std::collections::HashSet::new();
    fn dfs(i: u32,heap: &Vec<Option<(String,Vec<u32>)>>,seen: &mut std::collections::HashSet<u32>){if !seen.insert(i){ return;}
        if let Some((_,all))=&heap[i as usize]{
            for &c in all{
                dfs(c,heap,seen);
            }
        }
    }
    for frame in stack{
        for &root in frame{
            dfs(root,heap,&mut seen);
        }
    }
    seen.into_iter().collect()
}

pub fn mark_and_sweep(mem: &mut Memory) -> () {
    let set: std::collections::HashSet<u32> =
        reachable(&mem.stack,&mem.heap).into_iter().collect();
    for count in 0..mem.heap.len(){
        if !set.contains(&(count as u32)){
            mem.heap[count]=None;
        }
    }
}

pub fn stop_and_copy(mem: &mut Memory, alive: u32) -> () {
    let (live,dead_start)=if alive==0{
        (0..(mem.heap.len()/2),(mem.heap.len()/2) as u32)
    } else{
        ((mem.heap.len()/2)..mem.heap.len(),0)
    };
    let count: std::collections::HashSet<u32>=reachable(&mem.stack,&mem.heap).into_iter().collect();
    let mut mapping: std::collections::HashMap<u32,u32>=HashMap::new();
    let mut next=dead_start;
    for i in live.clone(){
        let i_u=i as u32;
        if count.contains(&i_u){
            mapping.insert(i_u,next);
            next+=1;
        }
    }
    for (&old,&new_loc) in &mapping{
        if let Some((name,all))=&mem.heap[old as usize]{
            let new_all=all.iter().map(|c|mapping.get(c).cloned().unwrap_or(*c)).collect();
            mem.heap[new_loc as usize]=Some((name.clone(),new_all));
        }
    }
    for frame in &mut mem.stack{
        for i in frame{
            if let Some(&new_loc)=mapping.get(i){
                *i=new_loc;
            }
        }
    }
    let dead=if alive==0{
        (mem.heap.len()/2)..mem.heap.len()
    } else{
        0..(mem.heap.len()/2)
    };
    for i in dead{
        let i_u=i as u32;
        if !mapping.values().any(|&v|v==i_u){
            mem.heap[i]=None;
        }
    }
}
