# snapshot tests

    
    ──── RLum.list-class ─────────────────────────────────────────────────────────────
      originator:     eval()
      info elements:  0
      total objects:  3
      ├─ RLum.Analysis × 1
      │  └─ #1
      │       originator:     eval()
      │       protocol:       unknown
      │       info elements:  0
      │       total records:  0
      │       └─ <empty object, cannot be used for further analysis>
      ├─ RLum.Results × 1
      │  └─ #2
      │       originator:     eval() 
      │       info elements:  0 
      │       └─ data:    (empty)
      └─ RLum.Data.Curve × 1
         └─ #3
              recordType:     OSL 
              curveType:      measured 
              info elements:  0 
              └─ data:    5 values 
                 ├─ x range: 1 : 5 
                 └─ y range: 6 : 10
                    ▁▂▄▆█ 

---

    
    ──── RLum.list-class ─────────────────────────────────────────────────────────────
      originator:     eval()
      info elements:  0
      total objects:  0
      └─ <empty object, cannot be used for further analysis>

---

    
    ──── RLum.list-class ─────────────────────────────────────────────────────────────
      originator:     (not set)
      info elements:  0
      total objects:  0
      └─ <empty object, cannot be used for further analysis>

---

    
    ──── RLum.list-class ─────────────────────────────────────────────────────────────
      originator:     show()
      info elements:  0
      total objects:  3
      └─ RLum.Analysis × 3
         ├─ #1-#2 (same record structure × 2, prototype shown)
              originator:     eval()
              protocol:       unknown
              info elements:  0
              total records:  0
              └─ <empty object, cannot be used for further analysis>
         └─ #3 (differs from #1: records (1 vs 0 records))
              originator:     eval()
              protocol:       unknown
              info elements:  0
              total records:  1
              └─ RLum.Data.Curve × 1
                   #1 OSL

