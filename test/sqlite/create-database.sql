drop table if exists fruit;
create table fruit (
    fruitid integer primary key autoincrement,
    fruit varchar(50),
    description text,
    quantity integer,
    picture blob,
    some_float float
);

drop table if exists other;
create table other (
    otherid integer primary key autoincrement,
    my_time time,
    my_date date,
    my_decimal decimal(6,2),
    my_datetime datetime,
    si smallint,
    bi bigint,
    vc varchar(20),
    c char(20),
    u uuid
);

drop table if exists other_auto;
create table other_auto (
    id integer primary key autoincrement,
    some_text text
);

drop table if exists other_int;
create table other_int (
    id int primary key,
    some_text text
);

drop table if exists other_string;
create table other_string (
    id varchar(25) primary key,
    some_text text
);

drop table if exists other_uuid;
create table other_uuid (
    id uuid primary key,
    some_text text
);
