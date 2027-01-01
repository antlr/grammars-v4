struct Node { int val; struct Node *next; };
struct Node *push(struct Node *head, int v) {
    struct Node *n = (struct Node*)0;
    n->val = v;
    n->next = head;
    return n;
}
