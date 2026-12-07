# Index Librorum (TODO)

## Features

1. Sign up
2. Log in
3. Add category/subcategory
4. Rename category/subcategory
5. Delete category/subcategory
6. Move category/subcategory
7. Add book
8. Update book
9. Delete book(s)
10. Move books
11. Merge categories
12. Split categories
13. Import books
14. Export category(ies)
15. Search within a category
16. Search across all categories

## Architecture

### Logical Architecture

```mermaid
flowchart LR
  Web["Web Server<br/>(F#)"]
  API["API Server<br/>(PostgREST)"]
  DB["Database Server<br/>(PostgreSQL)"]

  Web --> API --> DB
```

### Infrastructure Architecture

```mermaid
flowchart LR
    DNS["DNS Server<br/>(Route 53)"]
    PubALB["External Load Balancer<br/>(Public ALB)"]
    Web["Web Server<br/>(NixOS on EC2)"]
    PrivALB["Internal Load Balancer<br/>(Private ALB)"]
    API["API Server<br/>(NixOS on EC2)"]
    DB["Database Server<br/>(RDS)"]

    DNS --> PubALB --> Web --> PrivALB --> API --> DB
```

DNS Server (Route 53) -> External Load Balancer (Public ALB) -> Web Server (NixOS on EC2) -> Internal Load Balancer (Private ALB) -> API Server (NixOS on EC2) -> Database Server (RDS)

## Deployment

- Local: devenv
- AWS: Terraform + GitHub Actions
